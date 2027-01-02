#ifndef BART_EXTENDED_MODELS_HPP
#define BART_EXTENDED_MODELS_HPP

#include "bart.hpp"

#include <cstddef>
#include <cstdint>
#include <memory>
#include <string>
#include <vector>

// The models of bartMachine 2.3.0 whose sampler does more than the trees, for the bindings: a linear part and random intercepts, censored and ordinal
// responses, heteroskedastic noise (R's bartMachine() with linear_covariates, random_intercepts, censored / y_upper, an ordered factor, heteroskedastic,
// nonparametric_errors), quantile regression (quantile) and Bayesian causal forests (R's bart_machine_bcf()). The engine computes everything (R/src/bart_augment.h). Saved as kinds 30 to 38 of
// version 3 of the model file, the same bytes as R's bart_machine_save(). Errors, threads, progress and interrupts as in bart.hpp.
namespace bart {

constexpr int KIND_LINEAR_PART = 30, KIND_RANDOM_INTERCEPTS = 31, KIND_ORDINAL = 32, KIND_HETEROSKEDASTIC = 33, KIND_BCF = 34, KIND_CENSORED = 35,
              KIND_LOG_RESPONSE = 36, KIND_QUANTILE = 37, KIND_NONPARAMETRIC_ERRORS = 38;

// The parts can be combined, but only one of a second forest (heteroskedastic) and an ordinal or classification response is possible.
struct ExtendedFitOptions : FitOptions {
  std::vector<std::string> linear_covariates;  // names of columns of numbers; they enter linearly and are not predictors of the trees
  std::string random_intercepts;               // the name of a factor whose levels are the groups (empty: none); not a predictor of the trees either
  // regression: the response of row i lies between y[i] and y_upper[i] (equal: observed exactly; infinite: right censored, R's censored). Empty: all observed
  std::vector<double> y_upper;
  bool heteroskedastic = false;                // regression: the standard deviation of the noise depends on the predictors, by a forest of its own
  int num_variance_trees = 50;
  // heteroskedastic: the prior standard deviation of log s^2(x), from 0.01 to 10, so that s(x) is a priori within a factor of exp(variance_prior_sd) of the
  // prior estimate of sigma with a probability of about 95%. Another value than 1.5 needs heteroskedastic models
  double variance_prior_sd = 1.5;
  int ordinal_link = 0;                        // 0: probit; 1: cumulative cloglog (without a linear part or random intercepts)
  std::vector<std::string> labels;             // of the levels: ordinal, from the lowest; classification, that of the class coded 1 first (empty: "1", "0")
  double prob_rule = 0.5;                      // classification: R's prob_rule_class, for the summary
};

class ExtendedModel {
 public:
  // Regression, or classification if options.classification (y is 1 or 0). At least one of the parts, options.log_response, options.quantile or
  // options.nonparametric_errors must be used. A quantile model may have a linear part and random intercepts, one with nonparametric errors only a linear part.
  static ExtendedModel fit(const Table& data, const double* y, const ExtendedFitOptions& options, int num_threads, const ShareDone& progress = nullptr);
  // An ordinal response of at least 3 levels: level holds 0, ..., options.labels.size() - 1 per row, and every level occurs
  static ExtendedModel fit_ordinal(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, int num_threads,
                                   const ShareDone& progress = nullptr);

  std::vector<unsigned char> serialize() const;
  static ExtendedModel deserialize(const unsigned char* bytes, std::size_t size);

  int kind() const;  // KIND_...: the most specific part, in the order quantile, log_response, ordinal, nonparametric errors, heteroskedastic, random intercepts, linear part, censored
  bool classification() const;
  bool ordinal() const;
  bool censored() const;
  bool heteroskedastic() const;
  // A model of log(y): predict() gives E(y | x) and the interval of a new y on the scale of y. All else is on the logarithmic scale: sd_mean and sd_draws, the
  // linear part, trees() with its sigma^2 and residuals, the summary and fit_results()
  bool log_response() const;
  // The quantile that the model is of; NaN: none. f(x), mean and the draws are of it, and sigma^2 is the variance of the working (asymmetric Laplace) errors, not that
  // of the noise. There are no prediction intervals, sd_mean and sd_draws: for an interval that contains a new y, fit a model for each end
  double quantile() const;
  double prior_k() const;  // the k of a quantile model, also of a loaded one; else NaN
  // The errors are a Dirichlet-process mixture of normals: predict() gives E(y | x), f(x) plus the mean of the errors in every draw, the interval of a new y is of
  // the mixture, and what is sigma^2 elsewhere is the variance of the errors
  bool nonparametric_errors() const;
  int num_samples() const;
  const std::vector<std::string>& labels() const;             // of an ordinal or classification model; else empty
  const std::vector<std::string>& linear_covariates() const;
  const std::string& random_intercepts() const;               // "": none
  const std::vector<std::string>& groups() const;             // the levels of the random intercepts
  // The trees f(x) as a model of its own, for what is asked about trees: split counts and shares, tree shapes, sigma^2 draws, chains. Its columns are those the
  // trees split on. Its predictions leave the other parts out: predictions of the model are predict().
  const BartModel& trees() const;

  // At the rows of data, which needs the columns of the training data (also those of the other parts). A level of the random intercepts that the training
  // data did not have gets the intercept 0, and tau^2 more noise. The results:
  //   mean (n)                  the response, the probability of the class coded 1, or the latent mean of an ordinal model
  //   lower, upper (n)          the central credible interval of it
  //   regression, but of a quantile: prediction_lower, prediction_upper (n), the interval of a new response; sd_mean (n), the posterior mean of the noise's standard deviation
  //   ordinal: class_probs (n x K), and class (n), the most probable level from 0 (the first of ties)
  //   regression: y_hat (n), the prediction: the mean or, by via, the median or the mode of the draws of what the mean is of (classification and ordinal: an error). Of a model
  //   of log(y) with the mean also unreliable_means (1), the number of rows whose mean a few extreme draws rule: see unreliable_means_warning()
  // and with keep_draws: draws (n x num_samples), sd_draws (regression, the same shape), class_draws (ordinal, n x (num_samples K), level after level)
  Results predict(const Table& data, double conf_level, bool keep_draws, int num_threads, SummarizePosteriorVia via = SummarizePosteriorVia::mean) const;
  // Regression, but of a quantile, without censoring or nonparametric errors: the log predictive densities of the responses y at the rows of data, on the scale of y
  std::vector<double> log_density(const Table& data, const double* y, int num_threads) const;
  // R's bart_machine_convergence_diagnostics() of the model: BartModel::convergence_diagnostics() with f(x) of the whole model, the linear part and the
  // random intercepts included (training needs their columns too): the latent mean of an ordinal model, on the logarithmic scale for a model of log(y), on
  // the probit scale for classification. One more result: log_response (1 or 0). BartModel::convergence_text() prints it
  Results convergence_diagnostics(const Table* training, const ConvergenceOptions& options, int num_threads) const;
  // R's get_linear_part(): beta (num_samples x linear covariates; per unit), random_intercepts (num_samples x groups), tau_sq (num_samples), those it has
  Results linear_part() const;
  // R's get_cutpoints(): num_samples x (K - 1)
  Results cutpoints() const;
  // R's get_error_density() of a model with nonparametric errors: grid (G; as given or, if that is empty, 201 points between the 0.001 and the 0.999 quantile of
  // an error), density (G), intervals (G x 2: central credible intervals), density_posterior_samples (G x num_samples), num_clusters and concentration (num_samples)
  Results error_density(const std::vector<double>& grid, double conf_level, int num_threads) const;
  // R's pd_plot() of an ordinal model: averages (values x (num_samples K), level after level), the class probabilities averaged over the rows of data when a
  // feature has each of the values, and latent (values x num_samples), the same of the latent mean. feature: one of trees(), or their number + j for linear
  // covariate j. As in R, the indicator of the feature's missing values is 0.
  Results partial_dependence(const Table& data, int feature, const std::vector<double>& values, int num_threads) const;
  // R's bart_machine_aft_survival() of a censored model of the time, or with log_scale of its logarithm: at increasing times (T of them), with the names of
  // WrapperModel::event_curves(): survival_mean, _lower, _upper (T x n); median_estimate, _lower, _upper; rmst_mean, _sd, _lower, _upper (n); average_rmst_...;
  // rmst_horizon; average_survival_mean, _lower, _upper (T); and with keep_draws median and rmst (n x num_samples). horizon: NaN for the last time.
  Results aft_survival(const Table& data, const std::vector<double>& times, bool log_scale, double horizon, double conf_level, bool keep_draws,
                       int num_threads) const;
  // What R prints before the sampler starts, as bart::fit_messages(); ordinal: of fit_ordinal()
  static std::string fit_messages(const Table& data, const ExtendedFitOptions& options, bool ordinal, const std::string& target_level = "1",
                                  bool integer_response = false);
  // R's summary() (and print()) of the model
  std::string summary(const std::string& version) const;
  Results summary_values() const;  // the numbers of the list that R's summary() returns, as BartModel::summary_values(); ordinal: misclassification_error
  // As BartModel::held_out_errors(), with the prob_rule of the model, on the scale of y for a model of log(y); ordinal: y holds the levels from 0, and the
  // Brier score is the multiclass one. Of a model of log(y) also unreliable_means (1), as predict() gives it. An error for a censored response and for a quantile model, whose errors
  // are quantile_error_values().
  Results held_out_errors(const Table& data, const double* y, int num_threads) const;
  std::string new_data_warning(const Table& data) const;
  // In the program that built the model (else empty): in_sample_mean (n) and, ordinal, class_probs (n x K), class (n), misclassification_error;
  // of a quantile model check_loss, PseudoR1 and share_below, as quantile_error_values()
  const Results& fit_results() const;
  internal::CheckSubject check_subject() const;  // for bart_model_checks.hpp

  friend struct RegressionCvModel fit_regression_cv(const Table& data, const double* y, const ExtendedFitOptions& options, const CvOptions& cv, int num_threads,
                                                    const ShareDone& progress);
  friend class ModelBuild;  // bart_build.hpp

  struct Data;

 private:
  explicit ExtendedModel(std::shared_ptr<const Data> data) : data_(std::move(data)) {}
  std::shared_ptr<const Data> data_;
};

// fit_cv() (R's bartMachineCV()) of a model of log(y), options.log_response. The errors in stats are on the logarithmic scale, but for CvLoss::log_density,
// which is of the density of y
struct ExtendedCvModel {
  ExtendedModel model;
  FitOptions options;
  Results stats;
};
ExtendedCvModel fit_extended_cv(const Table& data, const double* y, const FitOptions& options, const CvOptions& cv, int num_threads,
                                const ShareDone& progress = nullptr);

// R's bartMachineCV() of a regression whatever the kind of its models: options.log_response, options.heteroskedastic (or cv.heteroskedastic_cvs = {1}) or both
// values of cv.heteroskedastic_cvs, or none of them. One of the two models is there: model as BartModel::fit() makes it, or extended if the chosen model has a
// variance forest or is one of log(y). stats: those of fit_cv()
struct RegressionCvModel {
  std::unique_ptr<BartModel> model;
  std::unique_ptr<ExtendedModel> extended;
  ExtendedFitOptions options;
  Results stats;
};
RegressionCvModel fit_regression_cv(const Table& data, const double* y, const ExtendedFitOptions& options, const CvOptions& cv, int num_threads,
                                    const ShareDone& progress = nullptr);
// k_fold_cv() of a regression that may have a variance forest (options.heteroskedastic), on which nu and q have no effect
Results regression_k_fold_cv(const Table& data, const double* y, const ExtendedFitOptions& options, const Grid& grid, const std::vector<int>& fold, int num_folds,
                             CvLoss loss, int num_threads, const ShareDone& progress = nullptr, SummarizePosteriorVia via = SummarizePosteriorVia::mean);

// ---- What R's functions do with many ordinal models of the same data. data, level, options: as for ExtendedModel::fit_ordinal() (options may have a linear part and
// random intercepts). The loss is the ranked probability score unless said otherwise: the sum over the cutpoints of the Brier scores of P(y <= level k).

// R's k_fold_cv() at every point of a grid (P in all; nu and q must be empty). The results: folds (n; from 1), phat (n x (K P)), the out-of-fold class
// probabilities, point after point, y_hat (n x P), the most probable level from 0, the hyperparameters k, alpha, num_trees (P each), and by point
// confusion_matrix ((K + 1) x ((K + 1) P), as the levels are ordered, the shares of errors in the margins) and misclassification_error (both rounded to 3 decimals
// as in R), ranked_probability_score, brier_score and log_loss (the multiclass ones), oos_error, the error that loss names, and best, as bart::k_fold_cv()
Results ordinal_k_fold_cv(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, const Grid& grid, const std::vector<int>& fold,
                          int num_folds, CvLoss loss, int num_threads, const ShareDone& progress = nullptr);
// R's bartMachineCV(): stats as those of fit_cv(). cv: its loss is the one minimized (set it: the default of CvOptions is not R's for ordinal models); k is
// 0.5, 1, 2 by default, but one value with the cloglog link, whose prior has none; prob_rule and share_models have no effect
struct OrdinalCvModel {
  ExtendedModel model;
  ExtendedFitOptions options;
  Results stats;
};
OrdinalCvModel fit_ordinal_cv(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, const CvOptions& cv, int num_threads,
                              const ShareDone& progress = nullptr);
// What R prints of it: before the settings are tried (stats null), and of the chosen one
std::string ordinal_cv_message(const ExtendedFitOptions& options, const CvOptions& cv, const Results* stats);
// R's cov_importance_test(): as permutation_test(), but the fits are in-sample ranked probability scores (small is good). columns: of data, also linear covariates
// and that of the random intercepts
PermutationTest ordinal_permutation_test(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, const std::vector<int>& columns,
                                         int num_permutations, int num_threads, const ShareDone& progress = nullptr, int stop_after = 0);
// The names of the features of the next functions, those of the trees: linear covariates and the random intercepts are none
std::vector<std::string> ordinal_features_of(const Table& data, const ExtendedFitOptions& options);
// R's investigate_var_importance() and interaction_investigator(): as replicate_inclusion() and replicate_interactions()
std::vector<double> ordinal_replicate_inclusion(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, int num_replicates,
                                                bool count_trees, int num_threads, const ShareDone& progress = nullptr);
Interactions ordinal_replicate_interactions(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, int num_replicates, int num_threads,
                                            const ShareDone& progress = nullptr);
// R's var_selection_by_permute(), with the settings of its models (a chain per thread, at most 250 iterations of burn-in, at least 100 samples, no sparse prior),
// and var_selection_by_permute_cv(), whose error_by_method holds sums of ranked probability scores over the held-out rows
SelectedVariables ordinal_select_variables(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, int num_replicates,
                                           int num_permutations, int num_trees, double alpha, int num_threads, const ShareDone& progress = nullptr);
Results ordinal_select_variables_cv(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, const SelectionCvOptions& selection,
                                    int num_threads, const ShareDone& progress = nullptr);

// Bayesian causal forests: y = mu(x, propensity) + b(x) treatment + noise. The defaults of FitOptions (of mu) are R's of bart_machine_bcf().
struct BcfFitOptions : FitOptions {
  BcfFitOptions() {
    num_trees = 200;
    num_burn_in = 500;
    num_samples = 1000;
  }
  int num_effect_trees = 50;
  double effect_alpha = 0.25, effect_beta = 3, effect_k = 2;  // of the effect b(x): shallower trees
  std::vector<double> propensity_scores;                      // one per row; empty: estimated by a probit model of the treatment
  // of the averages over the units, as bart_machine_causal(method = "bcf")
  bool overlap_chisq = false;
  double overlap_cut = NaN;
  bool exclude_flagged = false;
  double conf_level = 0.95;
  // added in 2.4.0: missing values of a covariate are predicted from the other covariates by a model of its own (never from the treatment or the response); else they are refused
  bool impute = true;
};

class BcfModel {
 public:
  // treatment: 0 or 1 per row, both present
  static BcfModel fit(const Table& covariates, const double* treatment, const double* y, const BcfFitOptions& options, int num_threads,
                      const ShareDone& progress = nullptr);
  static std::string fit_messages(const BcfFitOptions& options);  // what R prints when it is fitted; "": nothing
  std::vector<unsigned char> serialize() const;
  static BcfModel deserialize(const unsigned char* bytes, std::size_t size);

  int num_samples() const;
  int num_trees() const;
  int num_effect_trees() const;
  bool estimated_propensity() const;
  const std::vector<TrainingColumn>& columns() const;  // of the covariates
  // num_units, num_treated, ate_draws (num_samples; the mean of b(x) over the training rows); and in the program that built the model
  // averaged_ate_draws (over the units that are averaged, without the flagged ones under exclude_flagged; for tidy()) and what
  // bart_machine_causal(method = "bcf") gives of the averages: att_draws, atc_draws, estimates (3 x 4), num_averaged, num_flagged
  const Results& summary() const;
  // In the program that built the model (else empty), at the training rows: cate_draws (n x num_samples), cate_mean, cate_sd, cate_lower, cate_upper, mu_0, mu_1,
  // sd_0, sd_1, sd_factual, sd_counterfactual, flagged, propensity
  const Results& fit_results() const;
  // The effects b(x) at new rows. propensity_scores: those of the rows, for a model that was given its scores; else null. cate_draws, cate_mean, cate_sd,
  // cate_lower, cate_upper, mu_0, mu_1, sd_0, sd_1, and ate_draws, the draws of the mean effect over the rows (R's bcf_effects())
  Results effects(const Table& covariates, const double* propensity_scores, double conf_level, int num_threads) const;
  std::string summary_text() const;  // R's print()
  std::string new_data_warning(const Table& covariates) const;
  std::string fit_warning() const;  // of a covariate with the name of the column that the model adds; "": none
  internal::CausalSubject causal_subject() const;  // for bart_model_checks.hpp

  struct Data;

 private:
  friend class ModelBuild;  // bart_build.hpp
  // fit(), followed by a ModelBuild (progress is not used then) or not (null)
  static BcfModel build(const Table& covariates, const double* treatment, const double* y, const BcfFitOptions& options, int num_threads,
                        const ShareDone& progress, const internal::Followed* followed);

  explicit BcfModel(std::shared_ptr<const Data> data) : data_(std::move(data)) {}
  std::shared_ptr<const Data> data_;
};

}  // namespace bart

#endif
