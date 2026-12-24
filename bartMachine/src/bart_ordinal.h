#ifndef BARTMACHINE_ORDINAL_H
#define BARTMACHINE_ORDINAL_H

#include "bart_core.h"

#include "bart_augment.h"
#include "bart_refits.h"

namespace bart {

// What R's functions do with many ordinal models built from the data and the settings of one (R/bart_package_ordinal.R), as bart_refits.h for regression and
// binary classification: cross-validation, the hyperparameter searches, inclusion proportions, interactions, the covariate test, variable selection by
// cross-validation, and the partial dependence of the class probabilities. The models may have a linear part and random intercepts too. Models are built in
// parallel, with the seeds of refit_seed(), so nothing depends on the number of threads.

// The training data of an ordinal model. parts: the levels (level, num_levels), the link, the raw linear covariates and the groups, with their priors
struct OrdinalData {
  std::shared_ptr<const Predictors> x;  // with their values
  Augmentation parts;
};

// The seed of the i-th (from 1) of the models made from one with the seed base: spread out, so that they are neither the model's own seed nor those of the
// models made from one with the next seed
std::int32_t refit_seed(std::int32_t base, long long i);

// The errors of class probabilities (n x K) for the levels 0, ..., K - 1. The ranked probability score (Epstein 1969) is the sum over the K - 1 cutpoints
// of the Brier scores of P(y <= level k): proper, aware of the order, and for two levels the Brier score of binary classification
struct OrdinalErrors {
  double ranked_probability_score = NaN, brier = NaN, log_loss = NaN, misclassified = NaN;
};
OrdinalErrors ordinal_errors(const int* level, const double* prob, int n, int num_levels);
enum class OrdinalLoss { ranked_probability_score, brier, log, misclassified };
double loss_of(const OrdinalErrors& errors, OrdinalLoss loss);

struct OrdinalGridPoint {
  double k, alpha;
  int num_trees;
};
// n x K x grid.size(): the out-of-fold class probabilities. fold holds 1, ..., num_folds. A fold's models have the same seed at every point. A group of the random
// intercepts without records among the training rows of a fold is a new group there, as for predict()
std::vector<double> ordinal_cross_validate(const ModelSpec& spec, const OrdinalData& data, const std::vector<int>& fold, int num_folds,
                                           const std::vector<OrdinalGridPoint>& grid, int num_threads, const Progress& between_slices);
// As search_hyperparameters(); the ranges of nu and q must hold one value, which has no effect
std::vector<Trial> ordinal_search_hyperparameters(const ModelSpec& spec, const OrdinalData& data, const std::vector<int>& fold, int num_folds,
                                                  const HyperparameterRanges& ranges, SearchMethod method, int budget, OrdinalLoss loss,
                                                  std::int32_t seed, int num_threads, const Progress& between_slices);

// As replicate_inclusion(), replicate_interactions() and permuted_inclusion_proportions(). They are about the trees: linear covariates and groups are not among
// the predictors. A permuted response is permuted against the predictors, the linear covariates and the groups alike.
std::vector<double> ordinal_replicate_inclusion(const ModelSpec& spec, const OrdinalData& data, int num_models, bool count_trees, int num_threads,
                                                const Progress& between_slices);
std::vector<int> ordinal_replicate_interactions(const ModelSpec& spec, const OrdinalData& data, int num_models, int num_threads,
                                                const Progress& between_slices);
std::vector<double> ordinal_permuted_inclusion(const ModelSpec& spec, const OrdinalData& data, int num_for_average, int num_permuted, int num_threads,
                                               const Progress& between_slices);

// What the covariate test permutes together: columns of the predictors, linear covariates and the groups; nothing: the response
struct OrdinalColumns {
  std::vector<int> predictors, linear;
  bool groups = false;
  bool none() const { return predictors.empty() && linear.empty() && !groups; }
};
// The in-sample ranked probability scores of models of permuted data; stop_after and limit as for permuted_fit() (as good: at most limit)
std::vector<double> ordinal_permuted_losses(const ModelSpec& spec, const OrdinalData& data, const OrdinalColumns& columns, int num_permuted,
                                            int num_threads, const Progress& between_slices, int stop_after = 0, double limit = NaN);

// num_folds x 3: the ranked probability score, summed over the held-out records, of models with the predictors that each rule chose (as
// cross_validate_selection(), whose settings these are; prob_rule is not used). The linear part and the random intercepts stay in every model. Where a
// rule chooses nothing, the model has them only, and without them the shares of the levels among the training records predict.
std::vector<double> ordinal_cross_validate_selection(const SelectionCvSettings& s, const OrdinalData& data, const std::vector<int>& fold, int num_folds,
                                                     int num_threads, const Progress& between_slices);

// The posterior of the class probabilities and of the latent mean, averaged over the records of x (or a random share prop_data of them, drawn for every value
// with the seed) with a predictor (column) or a linear covariate (linear_column; the other is -1) set to each value and the predictors zeroed set to 0
struct OrdinalPartialDependence {
  std::vector<double> probabilities;  // values x num_samples x K
  std::vector<double> latent;         // values x num_samples
};
OrdinalPartialDependence ordinal_partial_dependence(const ForestView& forest, const AugmentedFit& fit, const double* x, int n, const double* linear,
                                                    const int* group, int column, int linear_column, const std::vector<int>& zeroed,
                                                    const std::vector<double>& values, double prop_data, std::int32_t seed, int num_threads);

}  // namespace bart

#endif
