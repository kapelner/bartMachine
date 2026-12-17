#include "bart_core.h"

#include "bart_kernels.h"
#include "bart_rng.h"

#include "catch_amalgamated.hpp"

#include <cstring>
#include <functional>
#include <limits>

// Every version of the kernels that this processor can run must give the bits of the scalar one

namespace {
bool same(const double* a, const double* b, std::size_t n) { return std::memcmp(a, b, n * sizeof(double)) == 0; }
}  // namespace

TEST_CASE("all versions of the kernels agree to the last bit, at every length and alignment") {
  const std::string in_use = bart::kernels().name;
  const std::vector<std::string> names = bart::kernel_names();
  CHECK(names.front() == "scalar");
  CHECK(in_use == names.back());
  CHECK_FALSE(bart::use_kernels("no such version"));
  REQUIRE(bart::use_kernels("scalar"));
  const bart::Kernels scalar = bart::kernels();
  bart::Rng rng(1);
  const auto random = [&](std::size_t n, bool special) {
    std::vector<double> x(n);
    for (double& v : x) {
      v = rng.gaussian() * std::exp(5 * rng.gaussian());
      if (special && rng.uniform() < 0.1) {
        const double values[] = {bart::NaN, bart::INF, -bart::INF, 0.0, -0.0};
        v = values[static_cast<int>(rng.uniform() * 5)];
      }
    }
    return x;
  };
  for (const std::string& name : names) {
    REQUIRE(bart::use_kernels(name));
    const bart::Kernels k = bart::kernels();
    INFO("version " << name);
    for (int n = 0; n <= 70; n++) {
      for (int offset = 0; offset < 4; offset++) {
        INFO("n " << n << ", offset " << offset);
        const std::vector<double> x = random(n + offset + 8, false), y = random(n + offset + 8, false);
        std::vector<int> at(n + 8);
        for (int& i : at) {
          i = static_cast<int>(rng.uniform() * (n + 1));
        }
        const double* px = x.data() + offset;
        double a = scalar.sum(px, n), b = k.sum(px, n);
        CHECK(same(&a, &b, 1));
        a = scalar.sum_at(px, at.data(), n), b = k.sum_at(px, at.data(), n);
        CHECK(same(&a, &b, 1));
        a = scalar.sum_of_squares(px, n), b = k.sum_of_squares(px, n);
        CHECK(same(&a, &b, 1));
        for (int num_in : {4, 7, 9}) {
          for (int num_out : {4, 5, 8, 300}) {
            const std::vector<double> in_value = random(num_in, false), out_value = random(num_out, false);
            std::vector<std::uint16_t> in_leaf(n + offset), out_leaf(n + offset);
            for (int i = 0; i < n + offset; i++) {
              in_leaf[i] = static_cast<std::uint16_t>(rng.uniform() * num_in);
              out_leaf[i] = static_cast<std::uint16_t>(rng.uniform() * num_out);
            }
            for (bool with_in : {true, false}) {
              const bart::LeafFit in = {with_in ? in_leaf.data() + offset : nullptr, in_value.data(), num_in};
              const bart::LeafFit out = {out_leaf.data() + offset, out_value.data(), num_out};
              std::vector<double> total1 = y, total2 = y, r1(x.size(), 7.0), r2(x.size(), 7.0);
              scalar.next_residuals(n, px, total1.data() + offset, r1.data() + offset, in, out);
              k.next_residuals(n, px, total2.data() + offset, r2.data() + offset, in, out);
              CHECK(same(total1.data(), total2.data(), y.size()));
              CHECK(same(r1.data(), r2.data(), r1.size()));
              scalar.add_fit(n, total1.data() + offset, out);
              k.add_fit(n, total2.data() + offset, out);
              CHECK(same(total1.data(), total2.data(), y.size()));
            }
          }
        }
      }
    }
    for (int round = 0; round < 500; round++) {
      const std::vector<double> x = random(bart::BLOCK + 4, true);
      const int offset = round % 4;
      std::vector<std::int64_t> mask(bart::BLOCK), l1(bart::BLOCK), r1(bart::BLOCK), l2(bart::BLOCK), r2(bart::BLOCK);
      for (std::int64_t& m : mask) {
        m = rng.uniform() < 0.5 ? -1 : 0;
      }
      const double v = rng.uniform() < 0.5 ? x[offset + 3] : rng.gaussian();
      for (bool missing_right : {false, true}) {
        scalar.split_block(x.data() + offset, v, missing_right, mask.data(), l1.data(), r1.data());
        k.split_block(x.data() + offset, v, missing_right, mask.data(), l2.data(), r2.data());
        CHECK(l1 == l2);
        CHECK(r1 == r2);
        for (int i = 0; i < bart::BLOCK; i++) {
          REQUIRE((l1[i] | r1[i]) == mask[i]);
          REQUIRE((l1[i] & r1[i]) == 0);
        }
      }
      std::vector<double> s1 = random(bart::BLOCK, false), s2 = s1;
      const double value = rng.gaussian();
      scalar.add_block(s1.data(), value, mask.data());
      k.add_block(s2.data(), value, mask.data());
      CHECK(same(s1.data(), s2.data(), s1.size()));
    }
  }
  bart::use_kernels(in_use);
}

TEST_CASE("all versions send the records of a block down a ranked tree to the leaves that a walk finds") {
  const std::string in_use = bart::kernels().name;
  bart::Rng rng(2);
  const auto below = [&](int n) { return static_cast<int>(rng.uniform() * n); };
  const int smallest = std::numeric_limits<std::int16_t>::min(), largest = std::numeric_limits<std::int16_t>::max();
  for (int round = 0; round < 2000; round++) {
    const int num_splits = 1 + below(round % 10 == 0 ? 40 : 7), num_leaves = num_splits + 1, columns = 3;
    // grows a tree by splitting a random leaf, then numbers the leaves 0, 1, ... and the splits after them
    struct Node { int column = 0, rank = 0, left = -1, label = 0; };
    std::vector<Node> nodes(1);
    while (static_cast<int>(nodes.size()) < 2 * num_splits + 1) {
      const int i = below(static_cast<int>(nodes.size()));
      if (nodes[i].left < 0) {
        nodes[i] = {below(columns), round % 2 ? below(5) - 2 : smallest + below(65536), static_cast<int>(nodes.size()), 0};
        nodes.resize(nodes.size() + 2);
      }
    }
    int leaf = 0, split = num_leaves;
    for (Node& node : nodes) {
      node.label = node.left < 0 ? leaf++ : split++;
    }
    std::vector<bart::RankedSplit> splits;
    const std::function<void(int)> add = [&](int i) {
      const Node& node = nodes[i];
      if (node.left >= 0) {
        splits.push_back({node.column, static_cast<std::int16_t>(node.rank), static_cast<std::uint16_t>(node.label),
                          static_cast<std::uint16_t>(nodes[node.left].label), static_cast<std::uint16_t>(nodes[node.left + 1].label)});
        add(node.left);
        add(node.left + 1);
      }
    };
    add(0);
    std::vector<double> value(num_leaves + 4);
    for (double& v : value) {
      v = rng.gaussian();
    }
    std::vector<std::int16_t> codes(columns * bart::BLOCK);
    for (std::int16_t& c : codes) {
      c = static_cast<std::int16_t>(rng.uniform() < 0.1 ? smallest : rng.uniform() < 0.1 ? largest : round % 2 ? below(7) - 3 : smallest + below(65536));
    }
    std::vector<double> start(bart::BLOCK), expected;
    for (double& v : start) {
      v = rng.gaussian();
    }
    expected = start;
    for (int r = 0; r < bart::BLOCK; r++) {
      int i = 0;
      while (nodes[i].left >= 0) {
        i = nodes[i].left + (codes[nodes[i].column * bart::BLOCK + r] > nodes[i].rank);
      }
      expected[r] += value[nodes[i].label];
    }
    for (const std::string& name : bart::kernel_names()) {
      REQUIRE(bart::use_kernels(name));
      std::vector<double> sums = start;
      bart::kernels().add_ranked_tree(splits.data(), num_splits, value.data(), num_leaves, codes.data(), sums.data());
      INFO("version " << name << ", round " << round);
      REQUIRE(sums == expected);
    }
  }
  bart::use_kernels(in_use);
}
