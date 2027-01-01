#ifndef BART_WRAPPER_MODELS_HPP
#define BART_WRAPPER_MODELS_HPP

#include "bart.hpp"

#include <cstddef>
#include <cstdint>
#include <memory>
#include <string>
#include <vector>

// The models built on the existing fits (bartMachine 2.3.0; R's bart_machine_causal(), bart_machine_survival(),
// bart_machine_competing_risks(), bart_machine_recurrent() and bart_machine_hurdle()), for the bindings. The engine computes everything
// (R/src/bart_wrappers.h); this layer takes a Table and the options of bart.hpp, keeps the model as the model file stores it
// (version 3, R/inst/model_file_format.md, so that a model saved here loads in R and the other way round), and gives results as
// named arrays, so that each language needs one way to read them. Errors, threads, progress and interrupts as in bart.hpp.
namespace bart {

// The kinds of model, with the codes of the model file
constexpr int KIND_REGRESSION = 1, KIND_CLASSIFICATION = 2, KIND_CAUSAL = 10, KIND_SURVIVAL = 11, KIND_COMPETING_RISKS = 12,
              KIND_RECURRENT = 13, KIND_HURDLE = 14, KIND_COUNT = 15;
// The kind of the model in the bytes of a model file (versions 1 to 3); throws if they are not a model file
int model_kind_of(const unsigned char* bytes, std::size_t size);
// The name of a kind: "regression", "classification", "causal", "survival", "competing_risks", "recurrent", "hurdle", "count", ...
std::string kind_name(int kind);

// The results are named arrays (NamedArray, Results and find() in bart.hpp)

// What the models besides those of bart.hpp take. The options of FitOptions apply to every model of the wrapper (classification is set by
// the wrapper and must be false; factor_orders must be 0); column_weights and interaction_constraints are on the columns of the table, and
// added_weights, if not empty, are the weights of the columns the wrapper adds (A of them, in this order: causal "treatment" and, with a
// propensity score, "propensity_score"; survival "time"; recurrent "time", "num_previous", "time_since"; hurdle none). In
// interaction_constraints, the numbers C, ..., C + A - 1 (C: the columns of the table) name the added columns; an added column that no group
// names may interact with every column.
struct WrapperFitOptions : FitOptions {
  std::vector<double> added_weights;
  double conf_level = 0.95;  // of the intervals of the results at fitting time (conf_level)
};

enum class Propensity { none = 0, estimated = 1, given = 2 };

// sparse = -1, the default, is off here, and on in every other model
struct CausalFitOptions : WrapperFitOptions {
  bool binary = false;                            // y is 0/1 and the effects are differences of P(y = 1)
  Propensity propensity = Propensity::estimated;  // a probit model of the treatment whose posterior mean becomes a covariate
  std::vector<double> propensity_scores;          // with Propensity::given: one per row
  bool overlap_chisq = false;                     // the overlap rule: false for "sd", true for "chisq" (Hill and Su 2013)
  double overlap_cut = NaN;                       // NaN: 1 for sd, 0.05 for chisq
  bool exclude_flagged = false;                   // leave the units without overlap out of the averages
  std::string event_level;                        // for display: the level of a binary response coded 1 (empty: none)
  // Since 2.4.0: the sparse prior for the covariates, in both models, but not for the treatment and the propensity score, which have the fixed share
  // 1 / (number of covariates + 2) of the splits each. It cannot be combined with sparse = 0 or with added_weights
  bool sparse_covariates_only = false;
};

struct EventFitOptions : WrapperFitOptions {
  int num_time_points = 0;  // 0: the grid is every distinct time; else this many quantiles of them
};

struct HurdleFitOptions : WrapperFitOptions {
  bool log_transform = true;  // the positive part on the log scale
};

// Counts with log-linear BART (Murray 2021; R's bart_machine_count()). sample_k = 1, num_warm_start and dispersed_starts are refused, and so are q, nu,
// s_sq_y and sig_sq_est other than their defaults: a count model has no error variance
struct CountFitOptions : WrapperFitOptions {
  bool negative_binomial = false;                       // else Poisson
  std::vector<double> exposure;                         // positive, one per row; empty: 1 each
  double prior_sd = NaN;                                // of the logarithm of the rate; NaN: from the counts and k
  double dispersion_prior_a = 5, dispersion_prior_b = 3;  // negative binomial: kappa / (1 + kappa) ~ Beta(a, b)
};

// Event histories for recurrent events: subject i's event times are event_times[offsets[i]], ..., event_times[offsets[i + 1] - 1],
// increasing and not after end_time[i]. offsets has n + 1 entries from 0.
struct EventHistories {
  const std::int32_t* offsets = nullptr;
  const double* event_times = nullptr;
  const double* end_time = nullptr;
};

class WrapperModel {
 public:
  // treatment: 0 or 1 per row (both present); y: the response (0 or 1 if binary)
  static WrapperModel fit_causal(const Table& covariates, const double* treatment, const double* y, const CausalFitOptions& options,
                                 int num_threads, const ShareDone& progress = nullptr);
  // time: positive; event: 0 (censored) or 1, ..., C. C = 1 is survival, more competing risks (each code from 1 to C must occur).
  static WrapperModel fit_events(const Table& covariates, const double* time, const std::int32_t* event, const EventFitOptions& options,
                                 int num_threads, const ShareDone& progress = nullptr);
  static WrapperModel fit_recurrent(const Table& covariates, const EventHistories& histories, const EventFitOptions& options, int num_threads,
                                    const ShareDone& progress = nullptr);
  // y: not negative, with zeros and at least 5 positive values
  static WrapperModel fit_hurdle(const Table& covariates, const double* y, const HurdleFitOptions& options, int num_threads,
                                 const ShareDone& progress = nullptr);

  // y: whole numbers, not negative and not all 0
  static WrapperModel fit_count(const Table& covariates, const double* y, const CountFitOptions& options, int num_threads,
                                const ShareDone& progress = nullptr);

  // As a model file of version 3. The training data are not kept, nor the results that only fitting gives (fit_results()).
  std::vector<unsigned char> serialize() const;
  // Reads a model file of a kind of this class (a regression or classification model is refused: use BartModel)
  static WrapperModel deserialize(const unsigned char* bytes, std::size_t size);

  int kind() const;
  // The columns of the table the model was built with, and the features (the covariates' model matrix: what new data must give)
  const std::vector<TrainingColumn>& columns() const;
  const std::vector<std::string>& features() const;
  bool use_missing_data() const;
  // For display: the level of a binary response of a causal model coded 1 (or empty)
  const std::string& event_level() const;
  // The forests by role ("outcome", "propensity"; "event_1", ...; "intensity" (recurrent events, counts); "zero", "positive"), with their settings
  std::vector<std::string> roles() const;
  int num_samples() const;  // posterior draws of each forest
  int num_trees(const std::string& role) const;

  // What the file stores besides the forests (the "numbers" of the kind in the specification: estimates, times, counts, ...). Counts: also what R's
  // summary() has: base_rate, negative_binomial (0 or 1), num_trees, num_samples and, negative binomial, dispersion_mean, dispersion_lower, dispersion_upper
  Results summary() const;
  // What only fitting gives, at the rows of the training data; empty after loading. Causal: cate_draws (n x G), cate_mean, cate_sd,
  // cate_lower, cate_upper, mu_0, mu_1, sd_0, sd_1, sd_factual, sd_counterfactual, flagged, propensity (if any). Survival and recurrent:
  // the person-time records, record_subject (0-based), record_time (1-based position in the grid), record_y, and for recurrent
  // record_num_previous, record_time_since. Negative binomial counts: dispersion_trace, kappa in every iteration ((iterations + 1) x chains).
  const Results& fit_results() const;
  // R's print() of the model, line for line: print.bartMachineCausal, print.bartMachineSurvival (survival, competing risks, recurrent
  // events), print.bartMachineHurdle or print.bartMachineCount
  std::string summary_text() const;
  // R's warning when new covariates have features that the training data did not, which predictions ignore; "": none (see BartModel)
  std::string new_data_warning(const Table& covariates) const;
  std::string fit_warning() const;  // of covariates with the name of a column that the model adds; "": none

  // Causal: the individual effects at new rows. propensity_scores: with Propensity::given, the scores of the rows; else null.
  // cate_draws (n x G), cate_mean, cate_sd, cate_lower, cate_upper, mu_0, mu_1, sd_0, sd_1
  Results causal_effects(const Table& covariates, const double* propensity_scores, double conf_level, int num_threads) const;
  // Survival and competing risks: the curves at new rows on the grid of K times. horizon: of the restricted mean survival time, NaN for
  // the last grid time. times (K); survival_mean, survival_lower, survival_upper (K x n); incidence_mean, incidence_lower,
  // incidence_upper (K x nC, cause after cause; C > 1 only); rmst, median (n x G); median_estimate, median_lower, median_upper (n);
  // average_survival (K x G); average_incidence, average_hazard (K x GC); as R's predict() summarizes them: rmst_mean, rmst_sd, rmst_lower,
  // rmst_upper (n); average_rmst_mean, _sd, _lower, _upper (1); rmst_horizon; average_survival_mean, _lower, _upper (K);
  // average_incidence_mean, _lower, _upper (K x C, competing risks only)
  Results event_curves(const Table& covariates, double horizon, double conf_level, int num_threads) const;
  // The ratio of the average hazard of event (1-based) over rows_1 to that over rows_0 at each grid time and of their sums (row K + 1):
  // mean, median, lower, upper
  Results hazard_ratio(const Table& rows_1, const Table& rows_0, int event, double conf_level, int num_threads) const;
  // Recurrent events at new subjects with their histories: record_subject, record_time, record_y, record_num_previous,
  // record_time_since; intensity_mean, intensity_sd, intensity_lower, intensity_upper (per record); cumulative_mean, cumulative_lower,
  // cumulative_upper (per record); expected_mean, expected_sd, expected_lower, expected_upper (per subject)
  Results recurrent(const Table& covariates, const EventHistories& histories, double conf_level, int num_threads) const;
  // Hurdle: mean, sd, lower, upper of E(y | x); pi_lower, pi_upper (the predictive interval); prob_zero; positive_mean; with keep_draws
  // also mean_draws, predictive_draws (n x G). seed: of the predictive draws; null for the model's seed, or a fresh one if it has none.
  Results hurdle(const Table& covariates, double conf_level, const std::int32_t* seed, bool keep_draws, int num_threads) const;
  // Counts: mean, sd, lower, upper of the expected count; pi_lower, pi_upper, the prediction interval of a new count (of its exact predictive distribution);
  // prob_zero; with keep_draws also mean_draws (n x G). exposure: one per row, or null for 1 each
  Results count(const Table& covariates, const double* exposure, double conf_level, bool keep_draws, int num_threads) const;
  // For bart_model_checks.hpp; the second of a causal model
  internal::CheckSubject check_subject() const;
  internal::CausalSubject causal_subject() const;

  struct Data;

 private:
  friend class ModelBuild;  // bart_build.hpp
  // the fits, followed by a ModelBuild (progress is not used then) or not (null)
  static WrapperModel causal(const Table& covariates, const double* treatment, const double* y, const CausalFitOptions& options, int num_threads,
                             const ShareDone& progress, const internal::Followed* followed);
  static WrapperModel events(const Table& covariates, const double* time, const std::int32_t* event, const EventFitOptions& options, int num_threads,
                             const ShareDone& progress, const internal::Followed* followed);
  static WrapperModel recurrent_events(const Table& covariates, const EventHistories& histories, const EventFitOptions& options, int num_threads,
                                       const ShareDone& progress, const internal::Followed* followed);
  static WrapperModel two_parts(const Table& covariates, const double* y, const HurdleFitOptions& options, int num_threads, const ShareDone& progress,
                                const internal::Followed* followed);
  static WrapperModel counts(const Table& covariates, const double* y, const CountFitOptions& options, int num_threads, const ShareDone& progress,
                             const internal::Followed* followed);

  explicit WrapperModel(std::shared_ptr<const Data> data) : data_(std::move(data)) {}
  std::shared_ptr<const Data> data_;
};

// ---------------------------------------------------------------------------------------------------------------------
// Multiclass classification (K >= 3 classes; R's bartMachine() with a factor response of more than two levels): sequential binary probit
// models, multinomial probit with independent utilities (R's default), the multinomial probit with correlated utilities, or multinomial logistic
// regression (Murray 2021) (R/src/bart_multiclass.h). Saved as kinds 20 to 23 of version 3 of the model file, with the class labels, so that R
// loads it with its labels.
constexpr int KIND_MULTICLASS_SEQUENTIAL = 20, KIND_MULTICLASS_PROBIT_INDEPENDENT = 21, KIND_MULTICLASS_PROBIT = 22, KIND_MULTICLASS_LOGIT = 23;

// logit takes no sample_k = 1, num_warm_start or dispersed_starts
enum class MulticlassType { sequential = 0, probit_independent = 1, probit = 2, logit = 3 };

// classification must be false (the response has K classes); the options apply to every forest
struct MulticlassFitOptions : FitOptions {
  MulticlassType method = MulticlassType::probit_independent;
  std::vector<int> class_order;  // sequential: the class codes in the order of the binary models (all K, or all but the last); empty: 0, ..., K - 1
  int reference_class = -1;      // probit: the code of the class whose utility is 0; -1: the last class
  double gamma_variance = 0.25, phi_df = NaN, phi_scale = NaN;  // the prior of the covariance of the probit (NaN: the default)
  int num_mc = 500;              // probit: the normal vectors of the simulated probabilities of predictions
};

class Multiclass {
 public:
  // y: the class of every row, a code 0, ..., K - 1 for the labels class_labels (K >= 3, every class present)
  static Multiclass fit(const Table& data, const std::int32_t* y, const std::vector<std::string>& class_labels, const MulticlassFitOptions& options,
                        int num_threads, const ShareDone& progress = nullptr);
  std::vector<unsigned char> serialize() const;
  static Multiclass deserialize(const unsigned char* bytes, std::size_t size);

  int kind() const;  // KIND_MULTICLASS_...
  MulticlassType method() const;
  const std::vector<std::string>& class_labels() const;
  int num_classes() const;
  int num_samples() const;
  int num_trees() const;  // of every forest
  const std::vector<TrainingColumn>& columns() const;
  const std::vector<std::string>& features() const;
  // the class of every forest, then last_class: sequential, the order of the binary models; probit, the classes of the utilities, then
  // the reference class; probit_independent and logit: the class of every forest
  std::vector<int> class_order() const;
  int reference_class() const;  // probit; else -1

  // The class probabilities at the rows of data: mean n x K and, if not null, draws n x num_samples x K (row fastest)
  void probabilities(const Table& data, int num_threads, double* mean, double* draws = nullptr) const;
  // n x 2 x K: the central intervals of every class probability
  void credible_intervals(const Table& data, double conf_level, int num_threads, double* intervals) const;
  // What fitting gives (empty after loading): p_hat_train (n x K), the in-sample errors (counts K x K, [actual + K * predicted];
  // misclassified, brier, log_loss), num_leaves_<f> ((iterations + 1) x chains per forest) and, for the probit, sigma22
  const Results& fit_results() const;
  // The errors of probabilities prob (n x K) for the classes y: counts, misclassified, brier, log_loss
  static Results errors(const std::int32_t* y, const double* prob, int n, int num_classes);
  // R's pd_plot() of a multiclass model: values.size() x num_samples x K (value fastest), the class probabilities averaged over the rows of data when a feature
  // has each of the values. As in R, the indicator of the feature's missing values stays as it is.
  void partial_dependence(const Table& data, int feature, const std::vector<double>& values, int num_threads, double* averages) const;
  // R's investigate_var_importance() of a multiclass model: by_forest (forests x features), the share of every feature among the splits (count_trees: among the
  // uses by trees) of every forest; mean (features), their average over the forests; forest_class, the code of the class of every forest (which R names
  // "<class>", or "<class> vs later" for the sequential method)
  Results inclusion(bool count_trees) const;
  // probit: the covariance of the utilities of every kept sample (D x D x num_samples, D = K - 1, in the order of class_order()); else empty
  std::vector<double> covariances() const;
  // R's summary() (and print()) of the model, line for line (summary_multiclass), for the engine version given. A model of fit() keeps
  // its training rows, burn-in, build time and in-sample confusion matrix; a loaded one, as in R, does not.
  std::string summary(const std::string& version) const;
  // The numbers of the list that R's summary() returns: n, num_trees, num_burn_in, num_samples, time_to_build (NaN: a loaded model does not know) and, of a
  // model fitted in this program, confusion_matrix ((K + 1) x (K + 1), the shares of errors in the margins)
  Results summary_values() const;
  // As BartModel::held_out_errors(): held_out_n, held_out_misclassification_error and held_out_brier_score (the multiclass one). y: the classes, from 0
  Results held_out_errors(const Table& data, const std::int32_t* y, int num_threads) const;
  std::string new_data_warning(const Table& data) const;  // as BartModel's

  // R's bart_machine_convergence_diagnostics() of a multiclass model: the results of BartModel::convergence_diagnostics() for the number of leaves of
  // every forest (quantity 2) and the probability of every class at the rows (quantity 4, all rows of the first class first), and by quantity also
  // class (its code; for the leaves, that of the forest). Only in the program that built the model.
  Results convergence_diagnostics(const Table* training, const ConvergenceOptions& options, int num_threads) const;
  // R's print() of them
  std::string convergence_text(const Results& diagnostics, int max_rows_shown = 10) const;
  internal::CheckSubject check_subject() const;  // for bart_model_checks.hpp

  struct Data;

 private:
  friend class ModelBuild;  // bart_build.hpp
  // fit(), followed by a ModelBuild (progress is not used then) or not (null)
  static Multiclass build(const Table& data, const std::int32_t* y, const std::vector<std::string>& class_labels, const MulticlassFitOptions& options,
                          int num_threads, const ShareDone& progress, const internal::Followed* followed);

  explicit Multiclass(std::shared_ptr<const Data> data) : data_(std::move(data)) {}
  std::shared_ptr<const Data> data_;
};

// R's cov_importance_test() of a multiclass model: as permutation_test(), but the fits are the in-sample multiclass Brier scores (small is good) of the model of these
// data and options and of the models of permuted data
PermutationTest multiclass_permutation_test(const Table& data, const std::int32_t* y, const std::vector<std::string>& class_labels,
                                            const MulticlassFitOptions& options, const std::vector<int>& columns, int num_permutations, int num_threads,
                                            const ShareDone& progress = nullptr);

// R's bartMachineCV() for a response of several classes (a grid only; no nu_cvs, q_cvs or num_cuts_cvs): the settings are scored by the errors of their
// out-of-fold class probabilities. Without k_cvs, k is 0.5, 1 and 2, but 1, 2 and 3.5 for logit. The folds' models have the options of the model that is then built, so k is fixed unless options.sample_k is 1.
struct MulticlassCvModel {
  Multiclass model;
  MulticlassFitOptions options;
  Results stats;  // in the order of the errors: k, num_trees, alpha, brier_score, log_loss, misclassification_error, oos_error, percent_diff; and folds
};
MulticlassCvModel fit_multiclass_cv(const Table& data, const std::int32_t* y, const std::vector<std::string>& class_labels,
                                    const MulticlassFitOptions& options, const CvOptions& cv, int num_threads, const ShareDone& progress = nullptr);
namespace internal {
// The first part of it: options, those of the best setting, and stats. share_of_cv: of all the work, what this part of it is; ready, if not null, is called once
// the arguments are checked
struct MulticlassChoice {
  MulticlassFitOptions options;
  Results stats;
  double share_of_cv = 0;
};
MulticlassChoice choose_multiclass(const Table& data, const std::int32_t* y, const std::vector<std::string>& class_labels, const MulticlassFitOptions& options,
                                   const CvOptions& cv, int num_threads, const ShareDone& progress, const std::function<void()>& ready);
}  // namespace internal
// What R prints of it (verbose = TRUE): before the settings are tried (stats null), and of the chosen one
std::string multiclass_cv_message(const MulticlassFitOptions& options, const CvOptions& cv, const Results* stats);
// What R prints when it starts to build a multiclass model
std::string multiclass_fit_messages(int num_classes, const MulticlassFitOptions& options);

}  // namespace bart

#endif
