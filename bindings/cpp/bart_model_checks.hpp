#ifndef BART_MODEL_CHECKS_HPP
#define BART_MODEL_CHECKS_HPP

#include "bart.hpp"
#include "bart_extended_models.hpp"
#include "bart_plot.hpp"
#include "bart_wrapper_models.hpp"

#include <cstdint>
#include <string>
#include <vector>

// The checks of fitted models of bartMachine 2.4.0, for the bindings: R's check_calibration(), check_posterior_predictive(), check_survival_predictions(),
// check_causal_assumptions(), check_systematic_error_regions(), check_extrapolation() and log_predictive_density(). The engine computes the numbers (R/src/bart_checks.h,
// bart_held_out.h); here is what R's layer does around it: which numbers apply to which model, the folds, the defaults, the refusals with R's words, the
// tables, the text of print() and the figures.
//
// The results are named arrays. A name with a point, "<table>.<column>", is a column of a table (a data frame in R), whose columns follow each other in R's order and have
// a value per row; a column of texts has them in NamedArray::texts. Everything else is a vector or matrix. NaN: not there (R's NA or NaN). Rows, records and folds count from 1.
namespace bart {

// A model of any kind: the pointer to it. The model must live until the function returns
struct AnyModel {
  AnyModel(const BartModel& m) : trees(&m) {}
  AnyModel(const ExtendedModel& m) : extended(&m) {}
  AnyModel(const Multiclass& m) : multiclass(&m) {}
  AnyModel(const WrapperModel& m) : wrapper(&m) {}
  AnyModel(const BcfModel& m) : bcf(&m) {}
  const BartModel* trees = nullptr;
  const ExtendedModel* extended = nullptr;
  const Multiclass* multiclass = nullptr;
  const WrapperModel* wrapper = nullptr;
  const BcfModel* bcf = nullptr;
};

// The arguments of all the checks, with R's defaults; each function reads those that R's has. An empty vector is one that is not given; the lengths are checked.
struct CheckOptions {
  // Data that the model was not fitted to (null: the folds of the training data are predicted, each by a model of the others)
  const Table* new_data = nullptr;
  std::vector<double> new_y;               // the response; 1 or 0 of a classification (1: the class whose probability is predicted), the levels from 0 of an ordinal or multiclass model
  std::vector<double> new_exposure;        // counts; empty: 1 each; one number: that of every row
  std::vector<double> new_y_upper;         // models with censoring: the upper ends (infinite: right-censored); empty: all observed
  std::vector<double> new_time;            // survival
  std::vector<int> new_event;
  // The folds: any numbers, one per training row (empty: random ones, k_folds of them, infinite for one per row)
  double k_folds = 5;
  std::vector<int> folds_vec;
  double conf_level = NaN;                 // NaN: 0.95, but for check_causal_assumptions() that of the model
  bool has_seed = false;                   // false: a fresh one
  std::int32_t seed = 0;
  int num_bins = 10;                       // check_calibration()
  double coverage_level = 0.9;             // of the intervals whose coverage it gives by the size of the prediction
  // check_posterior_predictive(). statistics: names of STATISTICS, or "" for a function of the user's; statistic_names: empty, or the names that the user gave ("": none)
  std::vector<std::string> statistics, statistic_names;
  bool out_of_fold = false;                // predictions = "out_of_fold"
  int num_draws = 1000;
  // check_survival_predictions()
  std::vector<double> times;               // empty: chosen from the data
  int num_groups = -1;                     // -1: 3 groups of subjects by their risk; check_calibration(): 4 groups by the size of the prediction
  bool log_scale = true;                   // a model with censored responses is of the logarithm of the time
  // check_causal_assumptions()
  int estimand = 0;                        // 0 ATE, 1 ATT, 2 ATC
  bool model_propensity = false;           // propensity = "model"
  std::vector<double> propensity;          // the scores, one per training row
  // check_systematic_error_regions()
  const Table* search_in = nullptr;
  int max_depth = 2;
  int min_size = 0;                        // 0: the larger of 10 and 5% of the records
  int num_sign_flips = 199;
};

// training: the table the model was fitted to, which it does not keep; null where only new data are predicted. bart.h lists the results.
Results check_calibration(const AnyModel& model, const Table* training, const CheckOptions& options, int num_threads, const ShareDone& progress = nullptr);
Results log_predictive_density(const AnyModel& model, const Table* training, const CheckOptions& options, int num_threads, const ShareDone& progress = nullptr);
// With a statistic "" the results are not finished: they have the responses y and the simulated ones, replicates (records x sets), for the caller to apply the user's
// functions to, and finish_posterior_predictive() makes the rest. observed: the value of every function at y; replicated: at every set (sets x functions)
Results check_posterior_predictive(const AnyModel& model, const Table* training, const CheckOptions& options, int num_threads, const ShareDone& progress = nullptr);
Results finish_posterior_predictive(const Results& unfinished, const std::vector<double>& observed, const std::vector<double>& replicated);
Results check_survival_predictions(const AnyModel& model, const Table* training, const CheckOptions& options, int num_threads, const ShareDone& progress = nullptr);
Results check_causal_assumptions(const AnyModel& model, const Table* training, const CheckOptions& options, int num_threads, const ShareDone& progress = nullptr);
Results check_systematic_error_regions(const AnyModel& model, const Table* training, const CheckOptions& options, int num_threads, const ShareDone& progress = nullptr);
Results check_extrapolation(const AnyModel& model, const Table* training, const CheckOptions& options, int num_threads);

// What R prints of the result of one of these functions: print.bartMachine_check() (survival, causal), or print() of the data frame. digits: 0 for R's default, 3 or 7
std::string check_text(const Results& check, int digits = 0);
// The figures that R draws of it: one, but of survival two (Brier score, risk groups), of causal effects three (overlap, balance, sensitivity) and of
// log_predictive_density() none
int num_check_figures(const Results& check);
plot::Figure check_figure(const Results& check, int which = 0);

}  // namespace bart

#endif
