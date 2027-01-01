#include "engine.hpp"

#include <algorithm>
#include <limits>

std::vector<int> Predictors::complete_rows() const {
  std::vector<int> out;
  for (int i = 0; i < num_rows; i++) {
    if (incomplete[static_cast<std::size_t>(i)] == 0) {
      out.push_back(i);
    }
  }
  return out;
}

Predictors Predictors::at(const std::vector<int>& rows) const {
  Predictors out;
  out.names = names;
  out.is_factor = is_factor;
  out.num_rows = static_cast<int>(rows.size());
  out.incomplete.assign(rows.size(), 0);
  out.numbers.resize(numbers.size());
  out.factors.resize(factors.size());
  for (std::size_t j = 0; j < names.size(); j++) {
    out.factors[j].levels = factors[j].levels;
    for (const int i : rows) {
      if (is_factor[j] != 0) {
        out.factors[j].codes.push_back(factors[j].codes[static_cast<std::size_t>(i)]);
      } else {
        out.numbers[j].push_back(numbers[j][static_cast<std::size_t>(i)]);
      }
    }
  }
  return out;
}

Table::Table(const Predictors& x, bool for_model) : table_(bart_table_new(x.num_rows)) {
  if (table_ == nullptr) {
    throw std::bad_alloc();
  }
  all_missing_.reserve(x.names.size());
  for (std::size_t j = 0; j < x.names.size(); j++) {
    const char* const name = x.names[j].c_str();
    if (x.is_factor[j] == 0) {
      check(bart_table_add_numbers(table_.get(), name, x.numbers[j].data()));
    } else if (x.factors[j].levels.empty() && !for_model) {  // nothing says what its levels are
      all_missing_.emplace_back(static_cast<std::size_t>(x.num_rows), NONE);
      check(bart_table_add_numbers(table_.get(), name, all_missing_.back().data()));
    } else {
      std::vector<const char*> levels;
      for (const std::string& level : x.factors[j].levels) {
        levels.push_back(level.c_str());
      }
      check(bart_table_add_factor(table_.get(), name, x.factors[j].codes.data(), levels.empty() ? nullptr : levels.data(), static_cast<int32_t>(levels.size())));
    }
  }
}

static int32_t whole(const std::string& name, double value) {
  if (!(value >= std::numeric_limits<int32_t>::min() && value <= std::numeric_limits<int32_t>::max())) {
    throw Fail(198, "bartmachine: " + name + " is beyond the range of a whole number");
  }
  return static_cast<int32_t>(value);
}

EngineOptions::EngineOptions(const Json& given, const std::vector<std::string>& names, bool classification, const bart_options* defaults) {
  bart_options_default(&options_, sizeof options_);
  if (defaults != nullptr) {
    options_ = *defaults;
  }
  bart_options& o = options_;
  o.classification = classification ? 1 : 0;
  const std::map<std::string, int32_t*> integers = {
      {"num_trees", &o.num_trees}, {"num_burn_in", &o.num_burn_in}, {"num_samples", &o.num_samples}, {"num_chains", &o.num_chains}, {"thin", &o.thin},
      {"num_cuts", &o.num_cuts}, {"dispersed_starts", &o.dispersed_starts}, {"change_any_node", &o.change_any_node}, {"sample_k", &o.sample_k},
      {"sparse", &o.sparse}, {"num_warm_start", &o.num_warm_start}, {"factor_orders", &o.factor_orders}, {"use_missing_data", &o.use_missing_data},
      {"missing_indicators", &o.missing_indicators}, {"keep_leaf_y_avg", &o.keep_leaf_y_avg}, {"nonparametric_errors", &o.nonparametric_errors}, {"seed", &o.seed}};
  const std::map<std::string, double*> reals = {{"alpha", &o.alpha}, {"beta", &o.beta}, {"k", &o.k}, {"q", &o.q}, {"nu", &o.nu}, {"sig_sq_est", &o.sig_sq_est}, {"quantile", &o.quantile}};
  for (const Json::Member& m : given.members()) {
    const std::string& name = m.first;
    const Json& value = m.second;
    if (value.is_null()) {
      continue;
    }
    if (integers.count(name) > 0) {
      *integers.at(name) = whole(name, value.number());
      if (name == "seed") {
        o.has_seed = 1;
      }
    } else if (reals.count(name) > 0) {
      *reals.at(name) = value.number();
    } else if (name == "s_sq_y") {
      if (value.text() != "mse" && value.text() != "mse_df" && value.text() != "var") {
        throw Fail(198, "bartmachine: s_sq_y must be \"mse\", \"mse_df\" or \"var\"");
      }
      o.s_sq_y = value.text() == "var" ? BART_VARIANCE : value.text() == "mse_df" ? BART_OLS_DF : BART_OLS;
    } else if (name == "response_transform") {
      if (value.text() != "none" && value.text() != "log") {
        throw Fail(198, "bartmachine: response_transform must be \"none\" or \"log\"");
      }
      o.response_transform = value.text() == "log" ? BART_TRANSFORM_LOG : BART_TRANSFORM_NONE;
    } else if (name == "error_prior") {
      const std::map<std::string, double*> parts = {{"nu", &o.error_prior_nu}, {"q", &o.error_prior_q}, {"mean_scale", &o.error_prior_mean_scale},
                                                    {"max_clusters", &o.error_prior_max_clusters}, {"power", &o.error_prior_power},
                                                    {"concentration", &o.error_prior_concentration}};
      for (const Json::Member& part : value.members()) {
        if (parts.count(part.first) == 0) {
          throw Fail(198, "bartmachine: error_prior has some of the parts nu, q, mean_scale, max_clusters, power, concentration; it has " + part.first);
        }
        *parts.at(part.first) = part.second.number();
      }
    } else if (name == "mh_prob_steps") {
      const std::vector<double> steps = value.numbers();
      if (steps.size() != 3) {
        throw Fail(198, "bartmachine: mh_prob_steps must be three weights");
      }
      std::copy(steps.begin(), steps.end(), o.mh_prob_steps);
    } else if (name == "cov_prior_vec") {
      weights_ = value.numbers();
      if (weights_.size() != names.size()) {
        throw Fail(198, "bartmachine: cov_prior_vec must have a weight per column of the data (" + std::to_string(names.size()) + "), and has " +
                            std::to_string(weights_.size()));
      }
      o.cov_prior_vec = weights_.data();
    } else if (name == "interaction_constraints") {
      group_starts_.push_back(0);
      for (const Json& group : value.items()) {
        for (const Json& column : group.items()) {
          auto found = std::find(names.begin(), names.end(), column.text());
          if (found == names.end() && column.text().size() < 10 && column.text().find_first_not_of("0123456789") == std::string::npos) {  // no name of a variable: a number, from 1
            const std::size_t number = std::stoul(column.text());
            found = number >= 1 && number <= names.size() ? names.begin() + static_cast<std::ptrdiff_t>(number - 1) : found;
          }
          if (found == names.end()) {
            throw Fail(198, "bartmachine: there is no column \"" + column.text() + "\"");
          }
          group_columns_.push_back(static_cast<int32_t>(found - names.begin()));
        }
        group_starts_.push_back(static_cast<int32_t>(group_columns_.size()));
      }
      o.num_interaction_groups = static_cast<int32_t>(group_starts_.size()) - 1;
      o.interaction_group_starts = group_starts_.data();
      o.interaction_columns = group_columns_.data();
    } else {
      throw Fail(198, "bartmachine: there is no option " + name);
    }
  }
}

int Progress::report(double share, void* self) {
  Progress& p = *static_cast<Progress*>(self);
  if (break_pressed()) {
    return 1;
  }
  if (p.log_) {
    const int dots = static_cast<int>(std::min(std::max(share, 0.0), 1.0) * 10);
    if (dots > p.shown_) {
      say_part(std::string(static_cast<std::size_t>(dots - p.shown_), '.'));
      p.shown_ = dots;
    }
  }
  return 0;
}

Progress::~Progress() {
  if (log_ && shown_ > 0) {
    say();
  }
}

std::string Fitted::kind() const {
  if (model != nullptr) {
    return classification() ? "classification" : "regression";
  }
  if (extended != nullptr) {
    return bart_kind_name(bart_extended_kind(extended.get()));
  }
  return multiclass != nullptr ? "multiclass" : bart_kind_name(bcf != nullptr ? BART_KIND_BCF : bart_wrapper_kind(wrapper.get()));
}

std::vector<std::string> Fitted::features() const {
  std::vector<std::string> out;
  if (trees() != nullptr) {
    for (int j = 0; j < bart_num_features(trees()); j++) {
      out.emplace_back(bart_feature_name(trees(), j));
    }
  } else if (multiclass != nullptr) {
    for (int j = 0; j < bart_multiclass_num_features(multiclass.get()); j++) {
      out.emplace_back(bart_multiclass_feature_name(multiclass.get(), j));
    }
  }
  return out;
}
