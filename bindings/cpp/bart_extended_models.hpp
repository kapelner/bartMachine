#ifndef BART_EXTENDED_MODELS_HPP
#define BART_EXTENDED_MODELS_HPP

#include "bart.hpp"

#include <cstddef>
#include <cstdint>
#include <memory>
#include <string>
#include <vector>

// The models of bartMachine 2.3.0 whose sampler does more than the trees, for the bindings: a linear part and random intercepts, censored and ordinal
// responses, heteroskedastic noise (R's bartMachine() with linear_covariates, random_intercepts, censored / y_upper, an ordered factor, heteroskedastic),
// and Bayesian causal forests (R's bart_machine_bcf()). The engine computes everything (bartMachine/src/bart_augment.h). Saved as kinds 30 to 36 of
// version 3 of the model file, the same bytes as R's bart_machine_save(). Errors, threads, progress and interrupts as in bart.hpp.
namespace bart {

constexpr int KIND_LINEAR_PART = 30, KIND_RANDOM_INTERCEPTS = 31, KIND_ORDINAL = 32, KIND_HETEROSKEDASTIC = 33, KIND_BCF = 34, KIND_CENSORED = 35,
              KIND_LOG_RESPONSE = 36;

// The parts can be combined, but only one of a second forest (heteroskedastic) and an ordinal or classification response is possible.
struct ExtendedFitOptions : FitOptions {
  std::vector<std::string> linear_covariates;  // names of columns of numbers; they enter linearly and are not predictors of the trees
  std::string random_intercepts;               // the name of a factor whose levels are the groups (empty: none); not a predictor of the trees either
  // regression: the response of row i lies between y[i] and y_upper[i] (equal: observed exactly; infinite: right censored, R's censored). Empty: all observed
  std::vector<double> y_upper;
  bool heteroskedastic = false;                // regression: the standard deviation of the noise depends on the predictors, by a forest of its own
  int num_variance_trees = 50;
  int ordinal_link = 0;                        // 0: probit; 1: cumulative cloglog (without a linear part or random intercepts)
  std::vector<std::string> labels;             // of the levels: ordinal, from the lowest; classification, that of the class coded 1 first (empty: "1", "0")
  double prob_rule = 0.5;                      // classification: R's prob_rule_class, for the summary
};

class ExtendedModel {
 public:
  // Regression, or classification if options.classification (y is 1 or 0). At least one of the parts, or options.log_response, must be used.
  static ExtendedModel fit(const Table& data, const double* y, const ExtendedFitOptions& options, int num_threads, const ShareDone& progress = nullptr);
  // An ordinal response of at least 3 levels: level holds 0, ..., options.labels.size() - 1 per row, and every level occurs
  static ExtendedModel fit_ordinal(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, int num_threads,
                                   const ShareDone& progress = nullptr);

  std::vector<unsigned char> serialize() const;
  static ExtendedModel deserialize(const unsigned char* bytes, std::size_t size);

  int kind() const;  // KIND_...: the most specific part, in the order log_response, ordinal, heteroskedastic, random intercepts, linear part, censored
  bool classification() const;
  bool ordinal() const;
  bool censored() const;
  bool heteroskedastic() const;
  // A model of log(y): predict() gives E(y | x) and the interval of a new y on the scale of y. All else is on the logarithmic scale: sd_mean and sd_draws, the
  // linear part, trees() with its sigma^2 and residuals, the summary and fit_results()
  bool log_response() const;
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
  //   regression: prediction_lower, prediction_upper (n), the interval of a new response; sd_mean (n), the posterior mean of the noise's standard deviation
  //   ordinal: class_probs (n x K), and class (n), the most probable level from 0 (the first of ties)
  // and with keep_draws: draws (n x num_samples), sd_draws (regression, the same shape), class_draws (ordinal, n x (num_samples K), level after level)
  Results predict(const Table& data, double conf_level, bool keep_draws, int num_threads) const;
  // R's bart_machine_convergence_diagnostics() of the model: BartModel::convergence_diagnostics() with f(x) of the whole model, the linear part and the
  // random intercepts included (training needs their columns too): the latent mean of an ordinal model, on the logarithmic scale for a model of log(y), on
  // the probit scale for classification. One more result: log_response (1 or 0). BartModel::convergence_text() prints it
  Results convergence_diagnostics(const Table* training, const ConvergenceOptions& options, int num_threads) const;
  // R's get_linear_part(): beta (num_samples x linear covariates; per unit), random_intercepts (num_samples x groups), tau_sq (num_samples), those it has
  Results linear_part() const;
  // R's get_cutpoints(): num_samples x (K - 1)
  Results cutpoints() const;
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
  std::string new_data_warning(const Table& data) const;
  // In the program that built the model (else empty): in_sample_mean (n) and, ordinal, class_probs (n x K), class (n), misclassification_error
  const Results& fit_results() const;

  friend struct ExtendedCvModel fit_extended_cv(const Table& data, const double* y, const FitOptions& options, const CvOptions& cv, int num_threads,
                                                const ShareDone& progress);

  struct Data;

 private:
  explicit ExtendedModel(std::shared_ptr<const Data> data) : data_(std::move(data)) {}
  std::shared_ptr<const Data> data_;
};

// fit_cv() (R's bartMachineCV()) of a model of log(y), options.log_response; the other parts of an extended model are not cross-validated, as in R. The
// errors in stats are on the logarithmic scale
struct ExtendedCvModel {
  ExtendedModel model;
  FitOptions options;
  Results stats;
};
ExtendedCvModel fit_extended_cv(const Table& data, const double* y, const FitOptions& options, const CvOptions& cv, int num_threads,
                                const ShareDone& progress = nullptr);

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
};

class BcfModel {
 public:
  // treatment: 0 or 1 per row, both present; the covariates must not miss values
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

  struct Data;

 private:
  explicit BcfModel(std::shared_ptr<const Data> data) : data_(std::move(data)) {}
  std::shared_ptr<const Data> data_;
};

}  // namespace bart

#endif
