#include "bart_core.h"

#include "bart_options.h"
#include "bart_preprocess.h"

#include "catch_amalgamated.hpp"

#include <algorithm>

namespace {
const int NA = bart::DataColumn::MISSING_INTEGER;

struct Data {
  std::vector<int> f = {1, 2, NA, 1}, i = {5, NA, 7, 8};
  std::vector<double> a = {1.5, bart::NaN, 2.5, 3.5};
  std::vector<bart::DataColumn> columns() const {
    bart::DataColumn cf, ci, ca;
    cf.name = "f";
    cf.integers = f.data();
    cf.is_factor = true;
    cf.levels = {"x", "y"};
    ci.name = "i";
    ci.integers = i.data();
    ca.name = "a";
    ca.numbers = a.data();
    return {cf, ci, ca};
  }
};

bool same(const std::vector<double>& a, const std::vector<double>& b) {
  return a.size() == b.size() &&
         std::equal(a.begin(), a.end(), b.begin(), [](double x, double y) { return x == y || (std::isnan(x) && std::isnan(y)); });
}
}  // namespace

TEST_CASE("the model matrix") {
  const Data d;
  const double N = bart::NaN;
  const bart::ModelMatrix m = bart::model_matrix(d.columns(), 4, false, nullptr);
  CHECK(m.names == std::vector<std::string>{"i", "a", "f_x", "f_y"});
  CHECK(same(m.x, {5, N, 7, 8, 1.5, N, 2.5, 3.5, 1, 0, N, 1, 0, 1, N, 0}));
  CHECK(m.data_column == std::vector<int>{1, 2, 0, 0});
  CHECK(m.factor_lengths == std::vector<int>{2});
  const bart::ModelMatrix with = bart::model_matrix(d.columns(), 4, true, nullptr);
  CHECK(with.names == std::vector<std::string>{"i", "a", "f_x", "f_y", "M_i", "M_a", "M_f_x", "M_f_y"});
  CHECK(std::vector<double>(with.x.begin() + 16, with.x.begin() + 20) == std::vector<double>{0, 1, 0, 0});
  CHECK(with.data_column == std::vector<int>{1, 2, 0, 0, 1, 2, 0, 0});
  // the dummies of a factor, and those of its missing values, share the weight of one predictor, wherever they are
  CHECK(bart::default_weights(with) == std::vector<double>{1, 1, 0.5, 0.5, 1, 1, 0.5, 0.5});
}

TEST_CASE("new data get the columns of the training data") {
  const Data d;
  const std::vector<std::string> features = {"f_z", "a", "f_x", "M_a", "gone"};
  const bart::ModelMatrix m = bart::model_matrix(d.columns(), 4, true, &features);
  CHECK(m.names == features);
  CHECK(same(m.x, {0, 0, 0, 0, 1.5, bart::NaN, 2.5, 3.5, 1, 0, bart::NaN, 1, 0, 1, 0, 0, 0, 0, 0, 0}));
  CHECK(m.ignored == std::vector<std::string>{"i", "f_y", "M_i", "M_f_x", "M_f_y"});
  CHECK(m.data_column == std::vector<int>{-1, 2, 0, 2, -1});
}

TEST_CASE("options") {
  const Data d;
  const bart::ModelMatrix m = bart::model_matrix(d.columns(), 4, false, nullptr);
  bart::Options o;
  const bart::ModelSpec s = bart::model_spec(o, m, false, 3);
  CHECK(s.num_chains == 3);
  CHECK(s.settings.prob_grow == Catch::Approx(2.5 / 9));
  CHECK(s.settings.chisq_quantile == Catch::Approx(0.584374374155184));
  CHECK(s.settings.cov_split_prior == std::vector<double>{1, 1, 0.5, 0.5});
  // since 2.3.0 the sparse prior is on by default, and k is drawn for classification only
  CHECK(o.sparse == -1);
  CHECK(s.settings.sparse);
  o.sparse = 0;
  CHECK(!bart::model_spec(o, m, false, 1).settings.sparse);
  o.sparse = 1;
  CHECK(bart::model_spec(o, m, false, 1).settings.sparse);
  o.sparse = -1;
  CHECK(!s.settings.sample_k);
  CHECK(bart::model_spec(o, m, true, 1).settings.sample_k);
  o.sample_k = 0;
  CHECK(!bart::model_spec(o, m, true, 1).settings.sample_k);
  o.sample_k = 1;
  CHECK(bart::model_spec(o, m, false, 1).settings.sample_k);
  o.sample_k = -1;
  // the default number of draws depends on whether k is sampled in a binary classification; a given one is used as it is
  CHECK(o.num_samples == 0);
  CHECK(bart::model_spec(o, m, true, 1).num_samples == 1500);
  CHECK(bart::model_spec(o, m, false, 1).num_samples == 1000);
  CHECK(bart::model_spec(bart::multiclass_options(o), m, true, 1).num_samples == 1000);
  o.num_samples = 700;
  CHECK(bart::model_spec(o, m, true, 1).num_samples == 700);
  o.num_samples = 0;
  // constraints are on columns of the data: a factor brings all its dummies
  o.interaction_constraints = {{0, 2}, {1}};
  CHECK(bart::model_spec(o, m, false, 1).settings.interaction_groups == std::vector<std::vector<int>>{{2, 3, 1}, {0}});
  o.interaction_constraints = {{3}};
  CHECK_THROWS(bart::model_spec(o, m, false, 1));
  const auto bad = [&](const std::function<void(bart::Options&)>& change) {
    bart::Options changed;
    change(changed);
    CHECK_THROWS_AS(bart::model_spec(changed, m, false, 1), std::invalid_argument);
  };
  bad([](bart::Options& x) { x.num_trees = 0; });
  bad([](bart::Options& x) { x.alpha = 1.5; });
  bad([](bart::Options& x) { x.alpha = bart::NaN; });
  bad([](bart::Options& x) { x.q = 1; });
  bad([](bart::Options& x) { x.nu = 0.001; });
  bad([](bart::Options& x) { x.k = 0; });
  bad([](bart::Options& x) { x.step_weights = {1, 1}; });
  bad([](bart::Options& x) { x.predictor_weights = {1, 1}; });
  bad([](bart::Options& x) { x.thin = 0; });
  bad([](bart::Options& x) { x.sample_k = 2; });
  bad([](bart::Options& x) { x.sparse = 2; });
}

TEST_CASE("columns are matched by name, and those that share a name by their order") {
  using Names = std::vector<std::string>;
  CHECK(bart::match_columns({"a", "b", "c"}, {"c", "x", "a", "b"}) == std::vector<int>{2, 3, 0});
  CHECK(bart::match_columns({"a", "b", "a", "a"}, {"a", "a", "b"}) == std::vector<int>{0, 2, 1, -1});
  CHECK(bart::match_columns({"a", "b"}, {"b", "a", "a", "b"}) == std::vector<int>{1, 0});
  CHECK(bart::match_columns({"a", ""}, {}) == std::vector<int>{-1, -1});
  CHECK(bart::match_columns({}, {"a"}).empty());
  // as many names as a wide table has, in the other order
  Names training, given;
  std::vector<int> expected;
  for (int j = 0; j < 20000; j++) {
    training.push_back("x" + std::to_string(j));
    given.push_back("x" + std::to_string(19999 - j));
    expected.push_back(19999 - j);
  }
  CHECK(bart::match_columns(training, given) == expected);
}
