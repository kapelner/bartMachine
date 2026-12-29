#ifndef BARTMACHINE_HELD_OUT_H
#define BARTMACHINE_HELD_OUT_H

#include "bart_core.h"

#include "bart_augment.h"
#include "bart_checks.h"
#include "bart_multiclass.h"
#include "bart_refits.h"
#include "bart_wrappers.h"

namespace bart {

// What a model predicts for records it was not fitted to: every fold of the training data is predicted by a model with the same settings fitted to the other folds. The
// checks of bart_checks.h take these results. One loop per family of models; all give the same result for any number of threads.

struct HeldOutOptions {
  std::vector<int> fold;    // of every record, 1, ..., num_folds
  int num_folds = 0;
  std::int32_t seed = 0;    // of the models (refit_seed(seed, fold)) and the replicates
  int num_replicates = 0;   // how many sets of new responses to draw, from as many evenly spaced posterior draws (at most one from each)
  // for survival times: the times at which survival is wanted, and (regression) whether the response is the logarithm of the time
  std::vector<double> times;
  bool log_time = true;
};

struct HeldOut {
  PredictiveScores scores;                     // regression, counts and hurdle models
  std::vector<double> mean;                    // n: the prediction: E(y | x) (of log y if that is what is modelled), or P(y = 1)
  int num_replicates = 0;
  std::vector<double> replicates;              // n x num_replicates, on the scale of y
  std::vector<double> survival;                // n x times.size()
  std::vector<double> cumulative_hazard, hazard_variance;  // n: up to each record's own time (see observed_expected)
};

// The training data of a regression or binary classification model, with any of the additions to the sampler
struct HeldOutData {
  std::shared_ptr<const Predictors> x;  // with their values
  std::vector<double> y;                // as modelled
  PriorVariance prior_variance;
  bool variance_only = false;           // nonparametric errors: see largest_residual
  Augmentation parts;                   // as given to build_augmented_model
  bool log_response = false;            // y is the logarithm of the response
  double soft_bandwidth = NaN;          // of a model with soft splits (SoftSettings::bandwidth_mean); NaN: hard ones
};
// Records of a group that has none in the other folds are predicted as those of a new group. spec: the settings of every model, best with one chain
HeldOut held_out(const ModelSpec& spec, const HeldOutData& data, const HeldOutOptions& options, int num_threads, const Progress& between_slices);

// The models on columns of data. The options' own seed is not used, and num_chains = 0 means one chain
HeldOut held_out_counts(const std::vector<DataColumn>& covariates, int n, const double* y, const CountOptions& model, const HeldOutOptions& options, int num_threads,
                        const Progress& between_slices);
HeldOut held_out_hurdle(const std::vector<DataColumn>& covariates, int n, const double* y, const HurdleOptions& model, const HeldOutOptions& options, int num_threads,
                        const Progress& between_slices);
// Discrete-time survival. grid: that of the model of all records; times move up to it before the folds are fitted, so that the grid of every fold is a part of it
HeldOut held_out_survival(const std::vector<DataColumn>& covariates, int n, const double* time, const int* event, const EventOptions& model,
                          const std::vector<double>& grid, const HeldOutOptions& options, int num_threads, const Progress& between_slices);

// Survival, hazard and its variance of a discrete-time model at new records, from its curves (n x grid.size()): at the times `at` (step functions, constant after the
// last grid time) and up to the records' own times
HeldOut discrete_survival(const std::vector<double>& curves, const std::vector<double>& grid, const std::vector<double>& time, const std::vector<double>& at);
// The times at which survival is compared by default: at most `most` of the candidates (a grid, or if empty the times of events), evenly spaced, none above the 90%
// quantile of all times (type 1), but at least one
std::vector<double> times_to_check(const std::vector<double>& grid, const std::vector<double>& time, const std::vector<int>& event, int most = 50);

}  // namespace bart

#endif
