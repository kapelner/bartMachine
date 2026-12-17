// Arbitrary numbers, lengths and alignments: every version of the kernels must give the bits of the scalar one (a NaN may have
// other bits) and stay inside its arrays
#include "bart_core.h"

#include "bart_kernels.h"
#include "fuzz_input.h"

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
  const int num_in = in.ConsumeIntegralInRange<int>(4, 9), num_out = in.ConsumeIntegralInRange<int>(4, 9);
  const auto numbers = [&](int size) {
    std::vector<double> v(size);
    for (double& x : v) {
      x = any_number(in);
    }
    return v;
  };
  // exactly as long as the kernels may read, so that AddressSanitizer sees a step outside
  const std::vector<double> y = numbers(n + offset), start = numbers(n + offset), in_value = numbers(num_in), out_value = numbers(num_out);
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

  std::vector<double> first;
  std::vector<std::int64_t> first_masks;
  for (const bart::Kernels& k : versions) {
    std::vector<double> total = start, r(n + offset, 0.0), sums = block;
    k.next_residuals(n, y.data() + offset, total.data() + offset, r.data() + offset, fit_in, fit_out);
    std::vector<double> result = {k.sum(y.data() + offset, n), k.sum_at(y.data() + offset, at.data(), n), k.sum_of_squares(y.data() + offset, n)};
    result.insert(result.end(), total.begin(), total.end());
    result.insert(result.end(), r.begin(), r.end());
    k.add_fit(n, total.data() + offset, fit_out);
    result.insert(result.end(), total.begin(), total.end());
    std::vector<std::int64_t> sides(2 * bart::BLOCK);
    k.split_block(block.data(), split, missing_right, mask.data(), sides.data(), sides.data() + bart::BLOCK);
    k.add_block(sums.data(), out_value[0], mask.data());
    result.insert(result.end(), sums.begin(), sums.end());
    if (first.empty()) {
      first = result;
      first_masks = sides;
    }
    require(same(first, result), "the versions agree");
    require(first_masks == sides, "the versions split alike");
  }
  return 0;
}
