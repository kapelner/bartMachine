#include "bart_core.h"

#include "bart_data.h"
#include "bart_rng.h"

#include "catch_amalgamated.hpp"

#include <algorithm>
#include <iterator>
#include <set>

TEST_CASE("the ranks of the predictors") {
  const double NA = bart::NaN;
  const bart::Predictors x({3, 1, NA, 3, 0.0, -0.0, 5, 2, NA, NA, NA, NA, 7, 8, 9, 6}, 4, 4);
  x.with_codes(0, [](const auto* c) {
    CHECK(c[0] == 1);
    CHECK(c[1] == 0);
    CHECK(c[2] == static_cast<typename std::decay<decltype(c[2])>::type>(-1));
    CHECK(c[3] == 1);
  });
  CHECK(x.distinct_value(0, 1) == 3);
  CHECK(x.last_rank_at_most(0, 2.9) == 0);
  CHECK(x.last_rank_at_most(0, 3) == 1);
  CHECK(x.last_rank_at_most(0, 0) == -1);
  CHECK(x.distinct_value(1, 2) == 5);
  CHECK(x.range(1) == 5);  // 0 and -0 are one value
  CHECK(x.range(2) == 0);
  CHECK_FALSE(x.no_ties(0));
  CHECK(x.no_ties(3));
  CHECK(x.any_without_ties());
  CHECK_THROWS(bart::Predictors({1, 2, 3}, 2, 2));
  CHECK_THROWS(bart::Predictors({}, 0, 1));
}

TEST_CASE("more than 65533 distinct values need wide codes") {
  std::vector<double> x(70000);
  for (std::size_t i = 0; i < x.size(); i++) {
    x[i] = static_cast<double>((i * 7919) % x.size());
  }
  const bart::Predictors wide(x, 70000, 1);
  CHECK(wide.with_codes(0, [](const auto* c) { return sizeof(c[0]); }) == 4);
  CHECK(wide.with_codes(0, [&](const auto* c) { return static_cast<double>(c[69999]); }) == x[69999]);
  const bart::Predictors narrow(std::vector<double>(x.begin(), x.begin() + 60000), 60000, 1);
  CHECK(narrow.with_codes(0, [](const auto* c) { return sizeof(c[0]); }) == 2);
}

TEST_CASE("the tabulated split values are the distinct values but the largest, however they are looked up") {
  bart::Rng rng(2);
  for (int round = 0; round < 300; round++) {
    const int n = 1 + static_cast<int>(rng.uniform() * 60), kinds = 1 + static_cast<int>(rng.uniform() * 70);
    std::vector<double> v(n);
    for (double& x : v) {
      x = rng.uniform() < 0.1 ? bart::NaN : std::floor(rng.uniform() * kinds);
    }
    const bart::Predictors x(v, n, 1);
    std::vector<int> records;
    std::set<double> values;
    for (int i = 0; i < n; i++) {
      if (rng.uniform() < 0.7) {
        records.push_back(i);
        if (!std::isnan(v[i])) {
          values.insert(v[i]);
        }
      }
    }
    bart::SplitTabulator t(x);
    const auto count = t.count(records, 0);
    const auto tabulated = t.tabulate(records, 0);
    REQUIRE(count.num_distinct == static_cast<int>(values.size()));
    REQUIRE((count.num_distinct == tabulated.num_distinct && count.max_pos == tabulated.max_pos));
    std::vector<int> candidates;
    for (int i = 0; i < count.num_candidates(); i++) {
      candidates.push_back(t.candidate(i));
    }
    std::set<double> seen;
    for (int i = 0; i < count.num_candidates(); i++) {
      REQUIRE(t.find_candidate(records, 0, count, i) == candidates[i]);
      seen.insert(x.distinct_value(0, candidates[i]));
    }
    if (!values.empty()) {
      values.erase(std::prev(values.end()));
    }
    REQUIRE(seen == values);
  }
}

TEST_CASE("predictors derived from others are those built from their values") {
  bart::Rng rng(31);
  for (const int n : {40, 70000}) {  // ranks of 2 and of 4 bytes
    const int p = 4;
    std::vector<double> x(static_cast<std::size_t>(n) * p);
    for (int i = 0; i < n; i++) {
      x[i] = rng.gaussian();
      x[n + i] = std::floor(5 * rng.uniform());
      x[2 * n + i] = rng.uniform() < 0.2 ? bart::NaN : std::round(20 * rng.gaussian()) / 10;
      x[3 * n + i] = rng.uniform() < 0.5 ? -0.0 : 0.0;
    }
    const bart::Predictors all(x, n, p);
    const auto same = [](const bart::Predictors& a, const bart::Predictors& b) {
      bool ok = a.n() == b.n() && a.p() == b.p() && a.any_without_ties() == b.any_without_ties() && a.max_distinct() == b.max_distinct();
      for (int j = 0; ok && j < a.p(); j++) {
        ok = a.num_distinct(j) == b.num_distinct(j) && a.no_ties(j) == b.no_ties(j) && a.min(j) == b.min(j) && a.range(j) == b.range(j);
        for (int r = 0; ok && r < a.num_distinct(j); r++) {
          ok = a.distinct_value(j, r) == b.distinct_value(j, r);
        }
        for (int i = 0; ok && i < a.n(); i++) {
          const auto code = [&](const bart::Predictors& q) {
            return q.with_codes(j, [i](const auto* c) { return c[i] == static_cast<typename std::decay<decltype(c[0])>::type>(bart::Predictors::MISSING_CODE) ? -1 : static_cast<int>(c[i]); });
          };
          const double u = a.column(j)[i], v = b.column(j)[i];
          ok = code(a) == code(b) && (u == v || (std::isnan(u) && std::isnan(v)));
          ok = ok && (std::isnan(u) ? code(a) == -1 : a.distinct_value(j, code(a)) == u);
        }
      }
      return ok;
    };
    std::vector<int> rows;
    for (int i = n - 1; i >= 0; i -= 3) {
      rows.push_back(i);
    }
    const std::vector<int> columns = {2, 0, 3};
    std::vector<double> part;
    for (int j : columns) {
      for (int i : rows) {
        part.push_back(x[static_cast<std::size_t>(j) * n + i]);
      }
    }
    CHECK(same(bart::Predictors(all, rows, columns), bart::Predictors(part, static_cast<int>(rows.size()), 3)));
    CHECK(same(all, bart::Predictors(x, n, p, 3)));
    std::vector<int> order(n);
    for (int i = 0; i < n; i++) {
      order[i] = (i * 11LL + 3) % n;
    }
    std::vector<double> other = x;
    for (int j : {0, 2}) {
      for (int i = 0; i < n; i++) {
        other[static_cast<std::size_t>(j) * n + i] = x[static_cast<std::size_t>(j) * n + order[i]];
      }
    }
    CHECK(same(bart::Predictors::reordered(all, {0, 2}, order), bart::Predictors(other, n, p)));
  }
}

TEST_CASE("many values are ranked as few are") {
  bart::Rng rng(4);
  const int n = 5000;
  std::vector<double> x(4 * n);
  for (int i = 0; i < n; i++) {
    x[i] = rng.gaussian() * std::exp(20 * rng.gaussian());                  // all sizes and signs
    x[n + i] = std::floor(10 * rng.uniform()) - 5;                           // ties
    x[2 * n + i] = i % 7 == 0 ? bart::NaN : i % 5 == 0 ? -0.0 : i % 3 == 0 ? 0.0 : 1e-310 * (i % 11);  // missing, both zeros, subnormal
    x[3 * n + i] = i % 2 == 0 ? bart::INF : i % 4 == 1 ? -bart::INF : i;
  }
  const bart::Predictors all(x, n, 4);
  for (int j = 0; j < 4; j++) {
    for (int r = 1; r < all.num_distinct(j); r++) {
      REQUIRE(all.distinct_value(j, r - 1) < all.distinct_value(j, r));
    }
    all.with_codes(j, [&](const auto* codes) {
      using Code = typename std::decay<decltype(codes[0])>::type;
      for (int i = 0; i < n; i++) {
        const double v = x[static_cast<std::size_t>(j) * n + i];
        REQUIRE((std::isnan(v) ? codes[i] == static_cast<Code>(bart::Predictors::MISSING_CODE) : all.distinct_value(j, codes[i]) == v));
      }
    });
  }
}
