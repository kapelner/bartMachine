#include "bart_core.h"

#include "bart_elementary.h"
#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_rng.h"

#include "catch_amalgamated.hpp"

#include <algorithm>
#include <cstring>
#include <functional>
#include <limits>

// Every version of the kernels that this processor can run must give the bits of the scalar one

namespace {
bool same(const double* a, const double* b, std::size_t n) { return n == 0 || std::memcmp(a, b, n * sizeof(double)) == 0; }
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
        a = scalar.dot(px, y.data(), n), b = k.dot(px, y.data(), n);
        CHECK(same(&a, &b, 1));
        std::vector<double> z1 = y, z2 = y;
        scalar.subtract_multiple(z1.data(), 1.7, px, n), k.subtract_multiple(z2.data(), 1.7, px, n);
        CHECK(same(z1.data(), z2.data(), y.size()));
        std::vector<double> z3 = y, z4 = y;
        for (int i = 0; i < n; i++) {
          z3[i] = i % 11 == 10 ? 9.0 - i : i % 13 == 12 ? y[i] / 1e17 : 2 * y[i];
        }
        z4 = z3;
        k.normal_cdfs(z3.data(), z3.data(), n);
        for (int i = 0; i < n; i++) {
          z4[i] = bart::normal_cdf(z4[i]);
        }
        CHECK(same(z3.data(), z4.data(), n));
        // 4 vectors at once, 2 numbers apart: as one by one
        const double factors[4] = {1.7, -0.3, 0.01, 11};
        const std::vector<double> wide = random(n + 8, false);
        double one_by_one[4], at_once[4];
        for (int l = 0; l < 4; l++) {
          one_by_one[l] = scalar.dot(wide.data() + 2 * l, y.data(), n);
          scalar.subtract_multiple(z1.data(), factors[l], wide.data() + 2 * l, n);
        }
        k.dot_4(wide.data(), 2, y.data(), n, at_once);
        CHECK(same(one_by_one, at_once, 4));
        k.subtract_multiples_4(z2.data(), factors, wide.data(), 2, n);
        CHECK(same(z1.data(), z2.data(), y.size()));
        std::vector<std::uint16_t> codes(n + offset);
        for (std::uint16_t& c : codes) {
          c = static_cast<std::uint16_t>(rng.uniform() < 0.2 ? 65535 : rng.uniform() * 65536);
        }
        for (const int shift : {0, 1}) {
          for (const int last_left : {0, 1, 300, 32767, 32768, 65534}) {
            double s1[2], s2[2];
            const auto limit = static_cast<std::uint16_t>(last_left), by = static_cast<std::uint16_t>(shift);
            CHECK(scalar.split_sums(n, px, codes.data() + offset, by, limit, s1) == k.split_sums(n, px, codes.data() + offset, by, limit, s2));
            CHECK(same(s1, s2, 2));
          }
        }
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
              std::vector<double> total1 = y, total2 = y, r1 = x, r2 = x;
              scalar.next_residuals(n, r1.data() + offset, in, out);
              k.next_residuals(n, r2.data() + offset, in, out);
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
      std::uint16_t label[bart::BLOCK];
      bart::kernels().label_records(splits.data(), num_splits, codes.data(), label);
      bart::kernels().add_fit(bart::BLOCK, sums.data(), {label, value.data(), num_leaves});
      INFO("version " << name << ", round " << round);
      REQUIRE(sums == expected);
      const std::int16_t rank = nodes[0].left >= 0 ? static_cast<std::int16_t>(nodes[0].rank) : static_cast<std::int16_t>(round - 50);
      const std::uint64_t bits = bart::kernels().at_most(codes.data(), rank);
      for (int r = 0; r < bart::BLOCK; r++) {
        REQUIRE(((bits >> r) & 1) == (codes[r] <= rank ? 1U : 0U));
      }
    }
  }
  bart::use_kernels(in_use);
}

TEST_CASE("the normal distribution function has the same bits in all versions") {
  const std::string in_use = bart::kernels().name;
  bart::Rng rng(8);
  std::vector<double> x = {0.67448975, -0.67448975, std::nextafter(0.67448975, 1), 5.656854249492380195, -5.656854249492380195, 5.7, 0.0, -0.0, 1.0 / 16, 1, -1, 2.5};
  while (x.size() < 40000) {
    x.push_back(14 * rng.uniform() - 7);
    x.push_back(std::round(16 * (12 * rng.uniform() - 6)) / 16);  // where the function changes its arithmetic
  }
  std::vector<double> expected, out(x.size());
  for (double v : x) {
    expected.push_back(bart::normal_cdf(v));
  }
  for (const std::string& name : bart::kernel_names()) {
    REQUIRE(bart::use_kernels(name));
    bart::kernels().normal_cdfs(x.data(), out.data(), static_cast<int>(x.size()));
    CHECK(out == expected);
  }
  bart::use_kernels(in_use);
}

TEST_CASE("the other functions of numbers have the same bits in all versions, and in place") {
  const std::string in_use = bart::kernels().name;
  bart::Rng rng(9);
  const double TINY = std::numeric_limits<double>::min(), MOST = std::numeric_limits<double>::max();
  const std::vector<double> special = {0.0, -0.0, bart::INF, -bart::INF, bart::NaN, TINY, TINY / 8, MOST, -MOST, 1, -1, 37, -37, 37.5, -37.5, 5.656854249492380195, 5.7, -5.7, -38.4, 0.67448975,
                                       -708, 709, -709, 709.9, -745, -746.5, 1.4142135623730951, 1.4142135623730949, 0.70710678118654752, 2, 0.5, 1e-300, 1e-320};
  std::vector<std::vector<double>> inputs(3);
  for (std::size_t k = 0; k < 40011; k++) {  // not a multiple of 4 or 8
    const bool odd_one = k % 97 == 0;
    const double s = special[k / 97 % special.size()];
    inputs[0].push_back(odd_one ? s : 80 * rng.uniform() - 40);
    inputs[1].push_back(odd_one ? s : 1500 * rng.uniform() - 750);
    inputs[2].push_back(odd_one ? s : bart::portable_exp(1400 * rng.uniform() - 700));
  }
  const auto same = [](const std::vector<double>& a, const std::vector<double>& b) { return std::memcmp(a.data(), b.data(), a.size() * sizeof(double)) == 0; };
  for (std::size_t f = 0; f < 3; f++) {
    const std::vector<double>& x = inputs[f];
    std::vector<double> expected;
    for (double v : x) {
      const double y = f == 0 ? bart::normal_cdf_unclamped(v) : f == 1 ? bart::portable_exp(v) : bart::portable_log(v);
      expected.push_back(std::isnan(y) ? 12345 : y);
    }
    for (const std::string& name : bart::kernel_names()) {
      REQUIRE(bart::use_kernels(name));
      const auto kernel = f == 0 ? bart::kernels().normal_cdfs_unclamped : f == 1 ? bart::kernels().exps : bart::kernels().logs;
      for (int offset : {0, 1, 3}) {
        std::vector<double> out = x;
        kernel(out.data() + offset, out.data() + offset, static_cast<int>(x.size()) - offset);
        for (std::size_t i = 0; i < out.size(); i++) {
          out[i] = i < static_cast<std::size_t>(offset) ? expected[i] : std::isnan(out[i]) ? 12345 : out[i];
        }
        CAPTURE(name, f, offset);
        CHECK(same(out, expected));
      }
    }
  }
  bart::use_kernels(in_use);
}

TEST_CASE("the highest of simulated utilities and the sums of vectors are the same in all versions") {
  const std::string in_use = bart::kernels().name;
  bart::Rng rng(10);
  for (int d : {1, 2, 3, 7, 16, 19}) {
    for (int n : {1, 3, 4, 50, 501}) {
      std::vector<double> g(d), e(static_cast<std::size_t>(d) * n), total(n);
      for (double& v : g) {
        v = std::round(4 * rng.gaussian()) / 4;
      }
      for (double& v : e) {
        v = std::round(4 * rng.gaussian()) / 4;  // with ties, also with 0
      }
      std::vector<const double*> columns;
      for (int k = 0; k < d; k++) {
        columns.push_back(e.data() + static_cast<std::size_t>(k) * n);
      }
      std::vector<int> counts(d + 1, 0);
      std::vector<double> sums(n, 0.1);
      for (int i = 0; i < n; i++) {
        int best = d;
        double highest = 0;
        for (int k = 0; k < d; k++) {
          sums[i] += columns[k][i];
          if (g[k] + columns[k][i] > highest) {
            highest = g[k] + columns[k][i];
            best = k;
          }
        }
        counts[best]++;
      }
      for (const std::string& name : bart::kernel_names()) {
        REQUIRE(bart::use_kernels(name));
        std::vector<int> c(d + 1, -1);
        bart::kernels().count_highest(g.data(), e.data(), d, n, c.data());
        std::fill(total.begin(), total.end(), 0.1);
        bart::kernels().add_vectors(total.data(), columns.data(), d, n);
        CAPTURE(name, d, n);
        CHECK(c == counts);
        CHECK(total == sums);
      }
    }
  }
  bart::use_kernels(in_use);
}

TEST_CASE("the numbers between two bounds, and how many are below them") {
  const std::string in_use = bart::kernels().name;
  bart::Rng rng(29);
  for (int n = 0; n <= 70; n++) {
    for (int repeat = 0; repeat < 20; repeat++) {
      std::vector<double> x(n);
      for (double& v : x) {
        v = std::round(2 * rng.gaussian()) / 2;  // with ties, also with the bounds
        v = rng.uniform() < 0.1 ? (v < 0 ? -bart::INF : bart::INF) : v;
      }
      const double low = repeat % 5 == 0 ? -bart::INF : -0.5, high = repeat % 7 == 0 ? bart::INF : repeat % 3 == 0 ? low : 1;
      std::vector<double> expected;
      int less = 0;
      for (const double v : x) {
        less += v < low;
        if (v >= low && v <= high) {
          expected.push_back(v);
        }
      }
      std::vector<double> with_nan = x;
      if (n > 0) {
        with_nan[repeat % n] = bart::NaN;
      }
      for (const std::string& name : bart::kernel_names()) {
        REQUIRE(bart::use_kernels(name));
        CAPTURE(name, n, repeat);
        std::vector<double> kept(n + 1, -7.0);  // the last number is not theirs
        int below = -1;
        const int num_kept = bart::kernels().keep_between(x.data(), n, low, high, kept.data(), &below);
        REQUIRE(num_kept == static_cast<int>(expected.size()));
        CHECK(below == less);
        CHECK(std::equal(expected.begin(), expected.end(), kept.begin()));
        CHECK(kept[n] == -7.0);
        if (n > 0) {
          CHECK(bart::kernels().keep_between(with_nan.data(), n, low, high, kept.data(), &below) == -1);
        }
      }
    }
  }
  bart::use_kernels(in_use);
}

TEST_CASE("all versions split the records of a node alike, and write no further than they may") {
  const std::string in_use = bart::kernels().name;
  bart::Rng rng(2);
  for (int n = 0; n <= 70; n++) {
    for (const int shift : {0, 1}) {
      std::vector<std::uint16_t> codes(3 * n + 1);  // no room after the last code, so that the address sanitizer sees a load beyond it
      std::vector<double> r(codes.size());
      for (std::size_t i = 0; i < codes.size(); i++) {
        codes[i] = static_cast<std::uint16_t>(rng.uniform() < 0.1 ? 65535 : rng.uniform() * 65536);
        r[i] = rng.uniform() < 0.1 ? -0.0 : rng.gaussian();
      }
      std::vector<int> records(n);
      for (int i = 0; i < n; i++) {
        records[i] = 3 * i + static_cast<int>(rng.uniform() * 4);
      }
      for (const int last_left : {0, 1, 32767, 32768, 50000, 65534, 65535}) {
        int expected = 0;
        std::vector<int> rows_left, rows_right;
        std::vector<double> r_left, r_right;
        for (const int i : records) {
          const bool goes_left = static_cast<std::uint16_t>(codes[i] + shift) <= last_left;
          expected += goes_left;
          (goes_left ? rows_left : rows_right).push_back(i);
          (goes_left ? r_left : r_right).push_back(r[i]);
        }
        for (const std::string& name : bart::kernel_names()) {
          REQUIRE(bart::use_kernels(name));
          INFO("version " << name << ", n " << n << ", shift " << shift << ", last_left " << last_left);
          const std::size_t room = static_cast<std::size_t>(n) + bart::Kernels::MAX_OVERRUN;
          std::vector<int> a(room), b(room);
          std::vector<double> c(room), d(room);
          const auto last = static_cast<std::uint16_t>(last_left), by = static_cast<std::uint16_t>(shift);
          CHECK(bart::kernels().split_rows(n, records.data(), codes.data(), by, last, a.data(), b.data()) == expected);
          CHECK(bart::kernels().split_values(n, records.data(), r.data(), codes.data(), by, last, c.data(), d.data()) == expected);
          CHECK(std::equal(rows_left.begin(), rows_left.end(), a.begin()));
          CHECK(std::equal(rows_right.begin(), rows_right.end(), b.begin()));
          CHECK(same(r_left.data(), c.data(), r_left.size()));
          CHECK(same(r_right.data(), d.data(), r_right.size()));
        }
      }
    }
  }
  REQUIRE(bart::use_kernels(in_use));
}

TEST_CASE("all versions look up the values of any number of leaves alike, and read no value beyond the last") {
  const std::string in_use = bart::kernels().name;
  bart::Rng rng(3);
  for (int leaves = 1; leaves <= 20; leaves++) {
    for (int n = 0; n <= 40; n++) {
      const int room = std::max(leaves, bart::LeafFit::MIN_VALUES);
      std::vector<double> in_value(room), out_value(room), r(n);
      std::vector<std::uint16_t> in_leaf(n), out_leaf(n);
      for (int i = 0; i < room; i++) {
        in_value[i] = rng.gaussian(), out_value[i] = rng.gaussian();
      }
      for (int i = 0; i < n; i++) {
        r[i] = rng.gaussian();
        in_leaf[i] = static_cast<std::uint16_t>(rng.uniform() * leaves), out_leaf[i] = static_cast<std::uint16_t>(rng.uniform() * leaves);
      }
      const bart::LeafFit in{in_leaf.data(), in_value.data(), room}, out{out_leaf.data(), out_value.data(), room}, none{nullptr, nullptr, 0};
      std::vector<double> moved = r, first = r, added = r;
      for (int i = 0; i < n; i++) {
        moved[i] = (r[i] - in_value[in_leaf[i]]) + out_value[out_leaf[i]];
        first[i] = added[i] = r[i] + out_value[out_leaf[i]];
      }
      for (const std::string& name : bart::kernel_names()) {
        REQUIRE(bart::use_kernels(name));
        INFO("version " << name << ", leaves " << leaves << ", n " << n);
        std::vector<double> a = r, b = r, c = r;
        bart::kernels().next_residuals(n, a.data(), in, out);
        bart::kernels().next_residuals(n, b.data(), none, out);
        bart::kernels().add_fit(n, c.data(), out);
        CHECK(same(a.data(), moved.data(), n));
        CHECK(same(b.data(), first.data(), n));
        CHECK(same(c.data(), added.data(), n));
      }
    }
  }
  REQUIRE(bart::use_kernels(in_use));
}
