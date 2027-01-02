#ifndef BARTMACHINE_REFITS_H
#define BARTMACHINE_REFITS_H

#include "bart_core.h"

#include "bart_augment.h"
#include "bart_model.h"
#include "bart_search.h"
#include "bart_summaries.h"

namespace bart {

// What R's functions do with many models built from the data and the settings of one: each takes the settings (spec), the data
// and the number of threads, and calls between_slices with the number of models done. Matrices are column-major.
using Progress = std::function<void(int)>;

// The fold (1, ..., num_folds) of every record, at random and of sizes that differ by at most 1
std::vector<int> random_folds(int n, int num_folds, std::int32_t seed);

// num_models models of the data itself
std::vector<ModelResult> replicates(const ModelSpec& spec, const TrainingData& data, int num_models, int num_threads,
                                    const Progress& between_slices);
// num_models x p: the share of every predictor among the splits (or among the uses by trees) of each
std::vector<double> replicate_inclusion(const ModelSpec& spec, const TrainingData& data, int num_models, bool count_trees,
                                        int num_threads, const Progress& between_slices);
// p x p x num_models
std::vector<int> replicate_interactions(const ModelSpec& spec, const TrainingData& data, int num_models, int num_threads,
                                        const Progress& between_slices);

// num_replicates x num_trees.size(): the RMSE of models with that many trees, on a share of the records held out at random or on
// the training data
std::vector<double> rmse_by_num_trees(const ModelSpec& spec, const TrainingData& data, const std::vector<int>& num_trees,
                                      int num_replicates, bool in_sample, double held_out, int num_threads,
                                      const Progress& between_slices);

// Row 0: the average inclusion proportions of num_for_average builds on the data; rows 1, ...: those of builds with a
// permuted response. (num_permuted + 1) x p
std::vector<double> permuted_inclusion_proportions(const ModelSpec& spec, const TrainingData& data, int num_for_average,
                                                   int num_permuted, int num_threads, const Progress& between_slices);

// How well models fit their training data after a permutation: the pseudo R^2 or, for classification, the share of records
// misclassified when a probability above prob_rule means the first class. The rows of the columns are permuted together, which keeps the
// relations between them; without columns the response is permuted.
// With stop_after > 0 the test ends with the permutation, in their order, that is the stop_after-th to fit at least as well as limit; the result
// is shorter then (the sequential p-value of Besag and Clifford 1991). Whichever models are built beyond it are left out, so the result does not
// depend on the number of threads.
// With sign_flip_design (added in 2.3.0; regression without columns only), the response is the residuals r of the least-squares regression of
// something on these predictors and an intercept (every record must be complete), and the null draws are not permutations but the residuals on
// the same design of s_i r_i / sqrt(1 - h_i), with random signs s_i and the leverages h_i: linearity_test's null. The signs keep the size of each
// residual on its record, so the null holds for independent noise symmetric about 0 of any variances (a wild bootstrap, Wu 1986, Liu 1988,
// Mammen 1993, made exact as a sign-flip test, Hemerik, Goeman and Finos 2020); the division by sqrt(1 - h_i) gives every record the variance of
// its noise again (Davidson and Flachaire 2008); and the regression once more makes the draws residuals, orthogonal to the design as r is
// (Freedman and Lane 1983). Each draw's pseudo R^2 is that of its own total sum of squares.
std::vector<double> permuted_fit(const ModelSpec& spec, const TrainingData& data, const std::vector<int>& columns,
                                 int num_permuted, double prob_rule, int num_threads, const Progress& between_slices, int stop_after = 0,
                                 double limit = NaN, const Columns* sign_flip_design = nullptr);
// stop_after for a test at the level stop_alpha (between 0 and 1) with num_permuted permutations: with that many permuted models at least as good as
// the model, the p-value is above stop_alpha whatever the others do. floor(stop_alpha (num_permuted + 1)), at least 1 (if the level cannot be reached at
// all, one is enough); 1e-8 is added before rounding down, for a whole number that rounding leaves just below it. 0 (no early stop) for NaN.
int permutation_stop_after(double stop_alpha, int num_permuted);

// One point of a grid of hyperparameters
struct GridPoint {
  double k, nu, chisq_quantile, alpha;
  int num_trees;
};

// The prior nu lambda / chi^2_nu of sigma^2, on the scale of the draws
struct SigsqPrior {
  double nu, nu_lambda;
};
// The importance weights (they sum to 1) that turn draws from the posterior under one prior of sigma^2 into draws from that under another. Returns the
// effective share of the draws: the squared sum of the weights over the sum of their squares and the number of draws (1 if they are equal).
double reweight_sigsq_prior(const std::vector<double>& sigsqs, const SigsqPrior& from, const SigsqPrior& to, std::vector<double>& weights);

// n x grid.size(): the out-of-fold posterior means (see also summary below). fold holds 1, ..., num_folds. Every point has the same seeds. Points that differ only in nu and the
// quantile share one model per fold, whose draws are reweighted, unless the effective share of the draws is below least_share or their effective number below
// LEAST_EFFECTIVE_DRAWS: then they get a model of their own. (least_share above 1: every point gets its own models; 0: they always share.)
constexpr double LEAST_SHARE = 0.25, LEAST_EFFECTIVE_DRAWS = 100;
// More about the models of a regression
struct CvNoise {
  int variance_trees = 0;     // above 0: heteroskedastic models (Augmentation::variance_trees), on which nu and the quantile have no effect; they share none
  bool log_response = false;  // the response is log(y), and the density that of y
  double variance_prior_sd = DEFAULT_VARIANCE_PRIOR_SD;  // of the heteroskedastic models (Augmentation::variance_prior_sd)
};
// summary: what the predictions are of the draws of a held-out row. For the median and the mode (regression only) every point gets its own models, as the draws that it would
// borrow are weighted; those of a single point are the same as for the mean.
// ln_density (regression; may be null): like the result, the log predictive densities of the responses. They are those of held_out() (bart_held_out.h) with the seed
// of spec, to the bit where a point has its own models: with ln_density the models of the folds have its seeds, refit_seed(seed, fold), which are not those without.
std::vector<double> cross_validate(const ModelSpec& spec, const TrainingData& data, const std::vector<int>& fold, int num_folds,
                                   const std::vector<GridPoint>& grid, int num_threads, const Progress& between_slices,
                                   double least_share = LEAST_SHARE, const CvNoise& noise = CvNoise(), std::vector<double>* ln_density = nullptr,
                                   PosteriorSummary summary = PosteriorSummary::mean);

// What is minimized by cross-validation: for regression the RMSE or the negated mean log predictive density, the others for classification
enum class Loss { rmse, brier, log, misclassified, log_density };
// Of predictions of y (probabilities of the first class for classification); not for log_density, which is minus the mean of log_score() (bart_checks.h)
double loss_of(Loss loss, const double* y, const double* prediction, int n, double prob_rule);

struct HyperparameterRanges {
  SearchRange k, nu, q, alpha, num_trees;
};
// A search (bart_search.h) for the hyperparameters with the smallest out-of-fold error. The points of the trials have the order of the ranges. A
// share of the chain length is that of the burn-in and of the kept draws. Every trial has the same folds and seeds, as in cross_validate.
std::vector<Trial> search_hyperparameters(const ModelSpec& spec, const TrainingData& data, const std::vector<int>& fold, int num_folds,
                                          const HyperparameterRanges& ranges, SearchMethod method, int budget, Loss loss, double prob_rule,
                                          std::int32_t seed, int num_threads, const Progress& between_slices, double least_share = LEAST_SHARE,
                                          const CvNoise& noise = CvNoise());

// ---------------------------------------------------------------------------------------------------------------------
// Variable selection (Bleich, Kapelner, George and Jensen 2014)

// Every rule selects what is above its cutoff; one equal to it is not selected. The cutoffs are order statistics of the B permutations, so that
// at most alpha (B + 1) - 1 of them are at least as large as a selected proportion: counting the observed value as well, the local rule
// then selects a useless predictor, and the global max and the global SE rule any useless predictor, with probability at most alpha. (The paper takes the 1 - alpha quantile of the B
// null values, and for the global SE rule the means and standard deviations of the permutations alone; versions before 2.1.0 and 2.2.0 did that.) All are infinite if 1 / (B + 1) > alpha, where nothing can be selected.
struct Selection {
  std::vector<double> local_cutoff;            // of every predictor
  double global_max_cutoff = NaN;
  std::vector<double> permuted_mean, permuted_se;
  double global_se_constant = NaN;             // the cutoffs are permuted_mean + this * max(permuted_se, se_floor)
  double se_floor = NaN;
  std::vector<int> chosen[3];                  // local, global max, global SE: by decreasing proportion
};
// proportions: the matrix of permuted_inclusion_proportions
Selection select_variables(const std::vector<double>& proportions, int p, double alpha);

struct SelectionCvSettings {
  ModelSpec permuted;  // of the models that select
  ModelSpec final;     // of those that predict with the selected predictors
  int num_for_average = 5, num_permuted = 100;
  double alpha = 0.05, prob_rule = 0.5;
};
// num_folds x 3: the out-of-fold squared error, or number of records misclassified, of the predictors that each rule chose
std::vector<double> cross_validate_selection(const SelectionCvSettings& s, const TrainingData& data, const std::vector<int>& fold,
                                             int num_folds, int num_threads, const Progress& between_slices);

// Cross-validations and the choice of the best setting among all of them, for a build that goes on with it without the caller (R's bartMachineCV(wait = FALSE))
struct Candidate {
  GridPoint point;
  double error = NaN;  // out of fold
  double share = 1;    // of the full length of the chains that it was estimated with
  int round = 0;       // of a search
};
struct CrossValidation {
  std::function<std::vector<Candidate>(const Progress&)> evaluate;
  std::function<double(int)> share_done;  // from the number of models that are done
  double work = 1;                        // relative to the others
};
struct Choice {
  int cross_validation = -1;  // -1: no error is defined
  Candidate best;
};
// report gets the share of all the work, and may throw to stop. The best candidate has the smallest error of those of full length; of equal ones, that of the
// earliest round and then the first
Choice cross_validate_and_choose(const std::vector<CrossValidation>& all, const std::function<void(double)>& report);
// How many models cross_validate() builds for this grid, unless some of the shared ones have to be fitted again
int num_models_of_grid(const std::vector<GridPoint>& grid, int num_folds, bool classification, double least_share);

// Shared with the models of ordinal responses (bart_ordinal.cpp)
namespace refits_detail {
// The share of every predictor in the trees of a model
std::vector<double> inclusion_of(const ModelResult& r, const ModelSpec& spec, int p, bool count_trees);
// The matrix of permuted_inclusion_proportions from the proportions of every build
std::vector<double> average_first_rows(const std::vector<std::vector<double>>& props, int num_for_average, int p);
// The interaction groups of a model of some columns: the groups' columns that are left, by their new numbers
std::vector<std::vector<int>> groups_of_columns(const std::vector<std::vector<int>>& groups, const std::vector<int>& cols);
// The settings of the models of selection by permutation: uniform split probabilities, whatever the prior of the model asked for
ModelSpec with_uniform_splits(ModelSpec spec);
// A share of the chain length, but a few draws are always kept, as the mean of one or two says little
ModelSpec with_chain_share(ModelSpec spec, double share);
// The fits of num_permuted permutations, as permuted_fit describes them. run builds the models of some permutations and stores the fit of each; once its flag (which can
// be null) is raised it need not start more
using StoreFit = std::function<void(int, double)>;
std::vector<double> fits_until(int num_permuted, int stop_after, const std::function<bool(double)>& as_good,
                               const std::function<void(const std::vector<int>&, const StoreFit&, const std::atomic<bool>*)>& run);
}  // namespace refits_detail

}  // namespace bart

#endif
