// Arbitrary numbers, lengths and alignments: every version of the kernels must give the bits of the scalar one (a NaN may have
// other bits) and stay inside its arrays
#include "bart_core.h"

#include "bart_kernels.h"
#include "fuzz_input.h"

#include <algorithm>
#include <cstring>

namespace {
bool same(double a, double b) { return std::memcmp(&a, &b, sizeof a) == 0 || (std::isnan(a) && std::isnan(b)); }
bool same(const std::vector<double>& a, const std::vector<double>& b) {
  for (std::size_t i = 0; i < a.size(); i++) {
    if (!same(a[i], b[i])) {
      return false;
    }
  }
  return true;
}
}  // namespace

extern "C" int LLVMFuzzerTestOneInput(const std::uint8_t* data, std::size_t size) {
  FuzzedDataProvider in(data, size);
  static const std::vector<bart::Kernels> versions = [] {
    std::vector<bart::Kernels> v;
    for (const std::string& name : bart::kernel_names()) {
      bart::use_kernels(name);
      v.push_back(bart::kernels());
    }
    return v;
  }();
  const int n = in.ConsumeIntegralInRange<int>(0, 40), offset = in.ConsumeIntegralInRange<int>(0, 3);
  const int num_in = in.ConsumeIntegralInRange<int>(1, 20), num_out = in.ConsumeIntegralInRange<int>(1, 20);
  const auto numbers = [&](int size) {
    std::vector<double> v(size);
    for (double& x : v) {
      x = any_number(in);
    }
    return v;
  };
  // exactly as long as the kernels may read, so that AddressSanitizer sees a step outside
  const std::vector<double> y = numbers(n + offset), start = numbers(n + offset), in_value = numbers(std::max(num_in, bart::LeafFit::MIN_VALUES)),
                            out_value = numbers(std::max(num_out, bart::LeafFit::MIN_VALUES));
  std::vector<std::uint16_t> in_leaf(n + offset), out_leaf(n + offset);
  std::vector<int> at(n);
  for (int i = 0; i < n + offset; i++) {
    in_leaf[i] = in.ConsumeIntegralInRange<std::uint16_t>(0, static_cast<std::uint16_t>(num_in - 1));
    out_leaf[i] = in.ConsumeIntegralInRange<std::uint16_t>(0, static_cast<std::uint16_t>(num_out - 1));
  }
  for (int& i : at) {
    i = in.ConsumeIntegralInRange<int>(0, n - 1);
  }
  const bart::LeafFit fit_in = {in.ConsumeBool() ? in_leaf.data() + offset : nullptr, in_value.data(), num_in};
  const bart::LeafFit fit_out = {out_leaf.data() + offset, out_value.data(), num_out};
  const std::vector<double> block = numbers(bart::BLOCK);
  std::vector<std::int64_t> mask(bart::BLOCK);
  for (std::int64_t& m : mask) {
    m = in.ConsumeBool() ? -1 : 0;
  }
  const double split = any_number(in);
  const bool missing_right = in.ConsumeBool();

  // a tree of 1 to 12 splits, each of one of the leaves so far
  const int num_splits = in.ConsumeIntegralInRange<int>(1, 12);
  std::vector<bart::RankedSplit> splits;
  const std::vector<double> leaf_values = numbers(std::max(num_splits + 1, 4));
  {
    std::vector<int> nodes = {0};  // the leaves so far
    struct Node { int split = -1, left = 0; };
    std::vector<Node> tree(1);
    for (int s = 0; s < num_splits; s++) {
      const int at_node = in.ConsumeIntegralInRange<int>(0, static_cast<int>(nodes.size()) - 1), node = nodes[at_node];
      tree[node] = {s, static_cast<int>(tree.size())};
      nodes[at_node] = static_cast<int>(tree.size());
      nodes.push_back(static_cast<int>(tree.size()) + 1);
      tree.resize(tree.size() + 2);
    }
    std::vector<std::uint16_t> label(tree.size());
    int leaf = 0;
    for (std::size_t i = 0; i < tree.size(); i++) {
      label[i] = static_cast<std::uint16_t>(tree[i].split < 0 ? leaf++ : num_splits + 1 + tree[i].split);
    }
    for (std::size_t i = 0; i < tree.size(); i++) {
      if (tree[i].split >= 0) {
        splits.push_back({in.ConsumeIntegralInRange<int>(0, 2), in.ConsumeIntegral<std::int16_t>(), label[i], label[tree[i].left], label[tree[i].left + 1]});
      }
    }
  }
  std::vector<std::int16_t> codes(3 * bart::BLOCK);
  for (std::int16_t& c : codes) {
    c = in.ConsumeIntegral<std::int16_t>();
  }

  // the n records of a node: any of those with a code, and often the last one, which has no room after it
  const int num_codes = n + in.ConsumeIntegralInRange<int>(0, 20);
  std::vector<std::uint16_t> split_codes(num_codes);
  for (std::uint16_t& c : split_codes) {
    c = in.ConsumeBool() ? in.ConsumeIntegral<std::uint16_t>() : static_cast<std::uint16_t>(65535 - in.ConsumeIntegralInRange<int>(0, 2));  // 65535: missing
  }
  const std::vector<double> responses = numbers(num_codes);
  std::vector<int> records(n);
  for (int& i : records) {
    i = in.ConsumeBool() ? in.ConsumeIntegralInRange<int>(0, num_codes - 1) : num_codes - 1;
  }
  const std::uint16_t shift = in.ConsumeBool() ? 1 : 0, last_left = in.ConsumeBool() ? in.ConsumeIntegral<std::uint16_t>() : std::uint16_t{65534};
  std::vector<int> first_rows;

  std::vector<double> first;
  std::vector<std::int64_t> first_masks;
  for (const bart::Kernels& k : versions) {
    std::vector<double> total = start, r = y, sums = block;
    k.next_residuals(n, r.data() + offset, fit_in, fit_out);
    std::vector<double> result = {k.sum(y.data() + offset, n), k.sum_at(y.data() + offset, at.data(), n), k.sum_of_squares(y.data() + offset, n)};
    result.insert(result.end(), total.begin(), total.end());
    result.insert(result.end(), r.begin(), r.end());
    k.add_fit(n, total.data() + offset, fit_out);
    result.insert(result.end(), total.begin(), total.end());
    std::vector<std::int64_t> sides(2 * bart::BLOCK);
    k.split_block(block.data(), split, missing_right, mask.data(), sides.data(), sides.data() + bart::BLOCK);
    k.add_block(sums.data(), out_value[0], mask.data());
    result.insert(result.end(), sums.begin(), sums.end());
    std::vector<double> tree_sums = block;
    std::uint16_t label[bart::BLOCK];
    k.label_records(splits.data(), num_splits, codes.data(), label);
    k.add_fit(bart::BLOCK, tree_sums.data(), {label, leaf_values.data(), num_splits + 1});
    result.insert(result.end(), tree_sums.begin(), tree_sums.end());
    double both_sums[2];
    const int num_left_of_all = k.split_sums(num_codes, responses.data(), split_codes.data(), shift, last_left, both_sums);
    const int room = n + bart::Kernels::MAX_OVERRUN;
    std::vector<int> rows_left(room), rows_right(room);
    std::vector<double> values_left(room), values_right(room);
    const int l = k.split_rows(n, records.data(), split_codes.data(), shift, last_left, rows_left.data(), rows_right.data());
    require(l >= 0 && l <= n, "a side has at most all records");
    require(k.split_values(n, records.data(), responses.data(), split_codes.data(), shift, last_left, values_left.data(), values_right.data()) == l,
            "as many numbers of records as responses go left");
    std::vector<int> rows = {num_left_of_all, l};
    rows.insert(rows.end(), rows_left.begin(), rows_left.begin() + l);
    rows.insert(rows.end(), rows_right.begin(), rows_right.begin() + (n - l));
    result.insert(result.end(), both_sums, both_sums + 2);
    result.insert(result.end(), values_left.begin(), values_left.begin() + l);
    result.insert(result.end(), values_right.begin(), values_right.begin() + (n - l));
    if (first.empty()) {
      first = result;
      first_masks = sides;
      first_rows = rows;
    }
    require(first_rows == rows, "the versions give the same records to either side");
    require(same(first, result), "the versions agree");
    require(first_masks == sides, "the versions split alike");
  }
  return 0;
}
