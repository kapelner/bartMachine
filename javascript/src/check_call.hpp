#ifndef BARTMACHINE_CHECK_CALL_HPP
#define BARTMACHINE_CHECK_CALL_HPP

// A call of one of R's checks of fitted models (bart_model_checks.hpp), for the addon and for WebAssembly
#include "bart_model_checks.hpp"

#include <functional>
#include <stdexcept>
#include <string>
#include <vector>

// take(name, member) sets the member if lib/api.js gave an option of that name, which is that of the C interface; the others keep R's defaults. The tables are not among them.
template <class Take>
void take_check_options(bart::CheckOptions& o, Take take) {
  take("new_y", o.new_y);
  take("new_exposure", o.new_exposure);
  take("new_y_upper", o.new_y_upper);
  take("new_time", o.new_time);
  take("new_event", o.new_event);
  take("k_folds", o.k_folds);
  take("folds_vec", o.folds_vec);
  take("conf_level", o.conf_level);
  take("has_seed", o.has_seed);
  take("seed", o.seed);
  take("num_bins", o.num_bins);
  take("statistics", o.statistics);
  take("statistic_names", o.statistic_names);
  take("out_of_fold", o.out_of_fold);
  take("num_draws", o.num_draws);
  take("times", o.times);
  take("num_groups", o.num_groups);
  take("log_scale", o.log_scale);
  take("estimand", o.estimand);
  take("model_propensity", o.model_propensity);
  take("propensity", o.propensity);
  take("max_depth", o.max_depth);
  take("min_size", o.min_size);
  take("num_sign_flips", o.num_sign_flips);
  take("coverage_level", o.coverage_level);
}

// name: R's, such as "check_calibration"
inline bart::Results check_by_name(const std::string& name, const bart::AnyModel& model, const bart::Table* training, const bart::CheckOptions& o, int threads,
                                   const bart::ShareDone& progress) {
  if (name == "check_extrapolation") return bart::check_extrapolation(model, training, o, threads);
  const auto f = name == "check_calibration"              ? bart::check_calibration
                 : name == "log_predictive_density"         ? bart::log_predictive_density
                 : name == "check_posterior_predictive"     ? bart::check_posterior_predictive
                 : name == "check_survival_predictions"     ? bart::check_survival_predictions
                 : name == "check_causal_assumptions"       ? bart::check_causal_assumptions
                 : name == "check_systematic_error_regions" ? bart::check_systematic_error_regions
                                                            : nullptr;
  if (f == nullptr) throw std::invalid_argument("there is no check " + name);
  return f(model, training, o, threads, progress);
}

#endif
