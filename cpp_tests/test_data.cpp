#include "bart_core.h"

#include "bart_data.h"
#include "bart_rng.h"

#include "catch_amalgamated.hpp"

#include <algorithm>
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
  CHECK(x.rank_of(1, 5) == 2);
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
