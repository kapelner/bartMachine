#ifndef BARTMACHINE_WRAPPERS_H
#define BARTMACHINE_WRAPPERS_H

#include "bart_core.h"

#include "bart_augment.h"
#include "bart_checks.h"
#include "bart_model.h"
#include "bart_model_file.h"
#include "bart_preprocess.h"

#include <atomic>
#include <functional>
#include <stdexcept>
#include <string>
#include <vector>

namespace bart {

// Models built on the existing fits (version 2.3.0): causal effects of a binary treatment, discrete-time survival, competing risks,
// recurrent events, and the two-part (hurdle) model for responses with many zeros. Each fits one or more ordinary BART models
// (build_model) to data that it derives from the user's, and summarizes their posterior draws. Everything is computed here; a
// language binding converts its data to DataColumns, its options to the structs below, and the result structs to its own types.
//
// Conventions: matrices are column-major std::vectors; "n x G" has a row per record (or subject) and a column per posterior draw.
// The covariates of the subjects come as DataColumns (bart_preprocess.h) and become a model matrix; the features of a fit (the
// names of its columns) are what new data must give. The options extend WrapperOptions (below), with every default set here. Each fit takes the number of threads and between_slices, called about every 0.1 seconds outside of parallel
// regions with the progress of the chains (it may throw to stop, as for build_model). Seeds: with options.has_seed, the k-th model of a
// wrapper (k = 0, 1, ...) has the seed itself for k = 0 and derive_seed(seed, k) after; the predictive draws of the hurdle model
// take their own seed.
// With stop (null: the model is not to be stopped) a fit ends early once it is true, as build_model does. The models of a fit whose draws are combined
// (competing risks, hurdle) then advance together (build_together()), so that they end with the same samples; the result is that of a shorter run. The
// num_samples of the fitted models say how many there are; if none was past its burn-in, the fit is stopped by the exception NothingBuilt. Such a fit
// calls between_slices with no progress (an empty vector) once its arguments are checked and its data are prepared.
using BetweenSlices = std::function<void(const std::vector<int>&)>;
struct NothingBuilt : std::runtime_error {
  using std::runtime_error::runtime_error;
};

// What the options of every wrapper hold besides those of Options. Missing covariate values (NaN, R's NA, the level of a factor that
// means missing) are allowed only with use_missing_data, and are then handled by the trees as in bartMachine (Kapelner and Bleich 2015):
// in every model of the wrapper, the propensity model and the person-time records included. With missing_indicators too, each column
// of the covariates with missing values gets a column "M_<column>" (1 if missing), as bartMachine's model matrix (bart_preprocess.h);
// these are among the fit's features. Predictions at new rows always accept missing values (as bartMachine's do).
//
// The prior weights of the split variables and the interaction constraints of Options extend to the columns a wrapper adds after the
// p columns of the covariates' model matrix (A of them: "treatment" and, if used, "propensity_score" for causal effects; "time" for
// survival and competing risks; "time", "num_previous" and "time_since" for recurrent events; none for the hurdle model):
// - predictor_weights: empty for the default weights; p weights, one per column of the covariates' model matrix (as for bartMachine),
//   and then the added columns have weight 1; or p + A weights, the last A for the added columns in their order. Anything else is an error.
// - interaction_constraints: groups of numbers (0-based) of the C columns of the covariates (the DataColumns), as for bartMachine, where
//   the numbers C, ..., C + A - 1 name the added columns in their order. An added column that no group names joins every group: it may
//   interact with every covariate (the treatment, so that the effect can vary with the covariates; the time, so that the hazard can).
//   One that a group names belongs to the groups that name it only.
// Both apply to every model of the wrapper, each model taking the columns it has: the outcome and the propensity model (which has
// only the covariates: their weights, and the groups without the added columns, empty groups dropped), the model of every type of event,
// and both parts of the hurdle model.
struct WrapperOptions : Options {
  bool use_missing_data = false;    // allow missing covariate values
  bool missing_indicators = false;  // with use_missing_data, the columns "M_<column>" (bartMachine's use_missing_data_dummies_as_covars)
};

// A model built by a wrapper: its settings, its result (forest, sigma^2 draws, ...) and the number of columns of its model matrix,
// the covariates' and then those the wrapper adds (named in the fit's struct)
struct FittedModel {
  ModelSpec spec;
  ModelResult result;
  int p = 0;
  ForestView view() const { return result.view(spec, p); }
};

// A fitted model as the predictions of the wrappers need it (a FittedModel's, or one read back from where a binding keeps it)
struct ModelView {
  ForestView forest;
  ResponseScale scale;
  const double* kept_sigsqs = nullptr;  // regression: one per posterior sample
};
ModelView view_of(const FittedModel& model);
// A model as the model file stores it (bart_model_file.h), with the names of its columns: the covariates' features followed by the
// columns the wrapper adds ("treatment", "propensity_score"; "time"; "time", "num_previous", "time_since")
StoredForest stored_forest(const FittedModel& model, const std::vector<std::string>& features);
// And back: a view of a stored model, valid while it lives
ModelView view_of(const StoredForest& model);

// The posterior mean, standard deviation and central interval of each row of an n x G matrix of draws
struct DrawSummary {
  std::vector<double> mean, sd, lower, upper;
};
DrawSummary summarize_rows(const std::vector<double>& draws, int n, int G, double coverage, int num_threads = 1);

// ---------------------------------------------------------------------------------------------------------------------
// Causal effects (Hill 2011): the response surface f(x, z) with the treatment z as a covariate (and the estimated propensity score as
// another, the columns "treatment" and "propensity_score" after the covariates); the draws of the individual effects
// f(x_i, 1) - f(x_i, 0), and their averages over all units (ATE), the treated (ATT) and the controls (ATC). Overlap: the rules of Hill and
// Su (2013) as in bartCause.

enum class OverlapRule { sd, chisq };

struct CausalOptions : WrapperOptions {
  bool binary = false;              // y is 0/1 and the effects are differences of P(y = 1)
  bool estimate_propensity = true;  // a classification model of the treatment, whose posterior mean at the units becomes a covariate
  std::vector<double> propensity;   // given propensity scores, one per unit, used instead if not empty
  OverlapRule overlap_rule = OverlapRule::sd;
  double overlap_cut = NaN;         // NaN: 1 for sd, 0.05 for chisq
  bool exclude_flagged = false;     // leave the flagged units out of the averages
  double coverage = 0.95;           // of the credible intervals
  // The sparse prior for the covariates only (sparse must not be 0, and is then on in both models): the columns "treatment" and "propensity_score" of the outcome model
  // are exempt from it, each with the fixed share 1 / (number of covariates + 2) of the splits, a factor counted once (Settings::fixed_split_probs). The share
  // is the same without a propensity score. The weights of the predictors are then those of the covariates only. Study: calibration/causal/treatment_outside_sparse
  bool sparse_covariates_only = false;
};

// The individual effects at some rows
struct CausalEffects {
  std::vector<double> cate_draws;  // n x G
  DrawSummary cate;
  std::vector<double> mu_0, mu_1;  // the posterior means of f(x, 0) and f(x, 1)
  std::vector<double> sd_0, sd_1;  // and their posterior standard deviations
};

struct CausalFit {
  std::vector<std::string> features;  // of the covariates
  FittedModel outcome;
  bool has_propensity_model = false;
  FittedModel propensity_model;       // classification of the treatment (1 = treated) on the covariates
  std::vector<double> propensity;     // the covariate "propensity_score" (empty if none)
  CausalEffects effects;              // at the units
  std::vector<double> sd_factual, sd_counterfactual;
  std::vector<int> flagged;           // 0 or 1 per unit
  int num_flagged = 0;
  std::vector<double> ate_draws, att_draws, atc_draws;  // G each; NaN if no unit is averaged
  // 3 x 4: ATE, ATT and ATC by mean, sd, lower and upper end of the interval
  std::vector<double> estimates;
  std::vector<int> num_averaged;      // 3
};
// treatment: 0 or 1 per unit, with both present; y: the response (0/1 if binary)
// With stop, between_slices gets the iterations of the chains of the propensity model, if there is one, and then of the outcome model too. The effects need the scores, so
// stop during the propensity model throws NothingBuilt; later it ends the outcome model only. The result is then that of a shorter run that is given
// these scores (options.propensity), which come from all the draws of the propensity model.
CausalFit fit_causal(const std::vector<DataColumn>& covariates, int n, const double* treatment, const double* y, const CausalOptions& options,
                     int num_threads, const BetweenSlices& between_slices, const std::atomic<bool>* stop = nullptr);
// The individual effects at new rows of covariates, which need the features. propensity_model: the fit's, if it has one; else
// propensity: the scores of the rows, if the fit was given scores (else null)
CausalEffects causal_effects(const ModelView& outcome, const ModelView* propensity_model, const double* propensity,
                             const std::vector<std::string>& features, const std::vector<DataColumn>& covariates, int n, double coverage,
                             int num_threads);

// The effects from given posterior draws of f(x_i, 0) and f(x_i, 1) (n x G each)
CausalEffects effects_from_draws(const std::vector<double>& f_0, const std::vector<double>& f_1, int n, int G, double coverage, int num_threads = 1);
// What fit_causal computes after its fits (effects, overlap flags, averages), from given draws; the models of the result are empty
CausalFit causal_from_draws(const std::vector<double>& f_0, const std::vector<double>& f_1, int n, int G, const double* treatment, const CausalOptions& options,
                            int num_threads = 1);
// The same for a Bayesian causal forest (bart_augment.h): f(x, 0) = mu(x), f(x, 1) = mu(x) + b(x), at the rows x of the mu forest's model matrix
// (its last column the propensity); mu: the mu forest with the response scale, effect: the effect forest. Only the overlap and averaging
// options of options are used.
CausalFit causal_from_bcf(const ModelView& mu, const ForestView& effect, const double* x, int n, const double* treatment, const CausalOptions& options,
                          int num_threads);
// The effects of a Bayesian causal forest at rows x (as causal_effects)
CausalEffects bcf_causal_effects(const ModelView& mu, const ForestView& effect, const double* x, int n, double coverage, int num_threads);

// A Bayesian causal forest whose propensity scores are estimated first, in one call: the scores are the in-sample posterior means of a classification model
// of the treatment, and become a column of the forest's predictors
struct BcfPlan {
  ModelSpec scores_spec;
  std::vector<double> scores_x;   // n x (its predictors), column-major
  ModelSpec spec;                 // of the forest; its sample_var_y is set by fit_bcf()
  Augmentation additions;         // with the treatment and the forest of its effects
  std::vector<double> x;          // n x (its predictors), column-major; the values of scores_column are set by fit_bcf()
  int scores_column = 0;
  std::vector<double> y;
};
struct BcfFit {
  ModelResult scores_model;
  double sample_var_y = NaN;
  AugmentedModel model;
};
// between_slices gets the iterations of the chains of the propensity model and then those of the forest too. stop: as for fit_causal(); built, of
// the forest, as for build_model()
BcfFit fit_bcf(BcfPlan plan, int num_threads, const BetweenSlices& between_slices, const std::atomic<bool>* stop, ModelSpec* built);

// ---------------------------------------------------------------------------------------------------------------------
// Discrete-time survival and competing risks (Sparapani et al. 2016, 2020): every subject becomes a record for each time of a grid up to its
// own; the column "time" (the grid time) follows the covariates. Model c (c = 1, ..., C) is probit classification of "event c at this
// time" on the records of subjects at risk that had none of the events 1, ..., c - 1 there.

struct EventOptions : WrapperOptions {
  int num_time_points = 0;  // 0: the grid is all distinct times; else this many quantiles (type 1) of them, and each time moves up to the next
  double coverage = 0.95;
};

// The grid, and the position (1-based) of each time in it: the first grid time at or after it
struct TimeGrid {
  std::vector<double> times;
  std::vector<int> position;
};
TimeGrid time_grid(const std::vector<double>& times, int num_time_points);
// The positions of times in a grid; throws if a time is after its last time
std::vector<int> grid_positions(const std::vector<double>& grid, const double* times, int n);

// Person-time records: a record per subject and time point of the grid at which the subject is at risk. subject is 0-based, time the
// 1-based position in the grid. y: 0, or at the subject's last record the code of its event (1, ..., C) or 0 if censored; for recurrent
// events 1 at every time point with an event. num_previous and time_since (recurrent events only): the number of the subject's events
// before the time point, and the time since the last of them (or since 0).
struct PersonTime {
  std::vector<int> subject, time, y, num_previous;
  std::vector<double> time_since;
};
// last[i]: the position of subject i's time in the grid; status[i]: 0 if censored, else the code of the event
PersonTime expand_survival(const int* last, const int* status, int n);
// end[i]: the position of subject i's end of follow-up; its events are at positions events[offsets[i]], ..., events[offsets[i + 1] - 1],
// increasing and not after end[i]; grid: the times of the grid
PersonTime expand_recurrent(const int* end, const int* offsets, const int* events, int n, const double* grid);

struct EventFit {
  std::vector<std::string> features;  // of the covariates
  std::vector<double> times;          // the grid
  PersonTime records;
  std::vector<FittedModel> models;    // one per type of event
};
// time: positive; event: 0 (censored) or 1, ..., C, each of which occurs
EventFit fit_events(const std::vector<DataColumn>& covariates, int n, const double* time, const int* event, const EventOptions& options,
                    int num_threads, const BetweenSlices& between_slices, const std::atomic<bool>* stop = nullptr);

// The summaries of C competing events (C = 1: survival) for n subjects at the K times of the grid. From the posterior draws of q_c, the
// probability of event c at a time given at risk and none of the events 1, ..., c - 1 there: the hazard h_c = q_c (1 - q_1) ... (1 - q_{c-1}),
// survival S(t_j) = prod over l <= j and c of (1 - q_c(t_l)), cumulative incidence F_c(t_j) = sum over l <= j of S(t_{l-1}) h_c(t_l).
struct EventCurves {
  // K x n: the posterior mean and the central interval of S; K x (n C), cause after cause: of F_c (if C > 1)
  std::vector<double> survival_mean, survival_lower, survival_upper;
  std::vector<double> incidence_mean, incidence_lower, incidence_upper;
  // n x G: the restricted mean survival time up to the horizon, and the median survival time (the first grid time with S <= 1/2,
  // infinity if there is none)
  std::vector<double> rmst, median;
  // n: the posterior median of the median survival time and its central interval, quantiles of type 1 (the medians are grid times)
  std::vector<double> median_estimate, median_lower, median_upper;
  // K x G: the average over the subjects of S; K x (G C): of F_c and of h_c
  std::vector<double> average_survival, average_incidence, average_hazard;
  // G: the average over the subjects of the restricted mean survival time, summed in subject order (not by R's colMeans, whose long double
  // sum differs between platforms)
  std::vector<double> average_rmst;
};
// conditional[c]: a (n K) x G matrix of the draws of q_c, record i K + j for subject i at grid point j
EventCurves event_curves(const std::vector<const double*>& conditional, int n, int K, int G, const double* grid, double horizon,
                         double coverage, int num_threads = 1);
// The curves at new rows of covariates, predicted in blocks of rows so that at most about 10^7 draws are held. horizon: NaN for the
// last grid time, else at most it
EventCurves event_curves_at(const std::vector<ModelView>& models, const std::vector<std::string>& features, const std::vector<double>& times,
                            const std::vector<DataColumn>& covariates, int n, double horizon, double coverage, int num_threads);

// Survival curves of an accelerated failure time model: a censored regression (bart_augment.h, Augmentation::upper) of the time (log_scale
// false) or of its logarithm (true). means, variances: n x G posterior draws of the mean and of the noise variance of the response
// (augmented_posterior: draws, noise_variance). In draw g, S(t | x) = 1 - Phi((h(t) - mean) / sd) with h = log or the identity. At the
// times of the grid (positive, increasing): the survival summaries (K x n), the average curve (K x G), the median survival time of every
// draw (exp(mean) or mean; median_estimate/lower/upper as for event_curves) and the restricted mean survival time up to the horizon (NaN:
// the last time), by the trapezoid rule on 0, the grid times before the horizon and the horizon. The incidence and hazard fields stay empty.
EventCurves aft_curves(const std::vector<double>& means, const std::vector<double>& variances, int n, int G, const std::vector<double>& times,
                       bool log_scale, double horizon, double coverage, int num_threads = 1);

// The ratio of the average hazard of event c (1-based) over the rows of one set of covariates to that over another, at each grid time,
// and of their sums over the grid (the last row)
struct HazardRatio {
  std::vector<double> mean, median, lower, upper;  // K + 1
};
HazardRatio hazard_ratio(const std::vector<ModelView>& models, const std::vector<std::string>& features, const std::vector<double>& times,
                         const std::vector<DataColumn>& covariates_1, int n_1, const std::vector<DataColumn>& covariates_0, int n_0, int event,
                         double coverage, int num_threads);

// ---------------------------------------------------------------------------------------------------------------------
// Recurrent events (Sparapani et al. 2020): a record per subject and grid time up to its end of follow-up, with the columns "time",
// "num_previous" and "time_since" after the covariates; probit classification of "event at this time".

// Histories: subject i's event times are times[offsets[i]], ..., times[offsets[i + 1] - 1], increasing and not after end_time[i]
struct Histories {
  const int* offsets = nullptr;  // n + 1, from 0
  const double* times = nullptr;
  const double* end_time = nullptr;
};

struct RecurrentFit {
  std::vector<std::string> features;
  std::vector<double> times;
  PersonTime records;
  FittedModel model;
};
RecurrentFit fit_recurrent(const std::vector<DataColumn>& covariates, int n, const Histories& histories, const EventOptions& options,
                           int num_threads, const BetweenSlices& between_slices, const std::atomic<bool>* stop = nullptr);

// Sums of the draws of consecutive records of each subject (rows offsets[i], ..., offsets[i + 1] - 1 of an R x G matrix): the running
// sum's posterior mean and central interval at every record, and the subject's total (n x G)
struct RunningSums {
  std::vector<double> mean, lower, upper, total;
};
RunningSums running_sums(const double* draws, int R, int G, const int* offsets, int n, double coverage, int num_threads = 1);

// For subjects with their histories: the records, the intensity (probability of an event) at each and its running sum (the expected
// number of events up to that time given the history), and the expected number over each subject's follow-up
struct RecurrentPrediction {
  PersonTime records;
  DrawSummary intensity;
  RunningSums cumulative;
  DrawSummary expected_events;  // per subject
};
RecurrentPrediction recurrent_at(const ModelView& model, const std::vector<std::string>& features, const std::vector<double>& times,
                                 const std::vector<DataColumn>& covariates, int n, const Histories& histories, double coverage, int num_threads);

// ---------------------------------------------------------------------------------------------------------------------
// Two-part (hurdle) model (Linero, Sinha and Lipsitz 2020): probit classification of y > 0 (1 = positive) on all rows, and regression of
// log y (or y) on the positive rows. Their draws are paired: the likelihood is a product, so the posteriors are independent.

struct HurdleOptions : WrapperOptions {
  bool log_transform = true;  // the positive part on the log scale
  double coverage = 0.95;
};

struct HurdleFit {
  std::vector<std::string> features;
  FittedModel zero_model, positive_model;
};
// y: non-negative, with zeros and at least 5 positive values; both models keep options.num_samples draws
HurdleFit fit_hurdle(const std::vector<DataColumn>& covariates, int n, const double* y, const HurdleOptions& options, int num_threads,
                     const BetweenSlices& between_slices, const std::atomic<bool>* stop = nullptr);

// positive[i + g n], the probability that y_i > 0 in draw g; location and sigsqs: the regression of the positive part in the same draws.
// mean: n x G draws of E(y | x) = p exp(mu + sigma^2 / 2) (or p mu); predictive: n x G draws of a new response, one per posterior draw
// (zero with probability 1 - p, else log-normal, or normal)
struct HurdleDraws {
  std::vector<double> mean, predictive;
};
HurdleDraws hurdle_draws(const double* positive, const double* location, const double* sigsqs, int n, int G, bool log_scale,
                         std::int32_t seed);

struct HurdlePrediction {
  DrawSummary mean;                    // of E(y | x)
  std::vector<double> pi_lower, pi_upper;  // the central interval of the predictive draws
  std::vector<double> prob_zero;       // posterior mean of P(y = 0 | x)
  std::vector<double> positive_mean;   // posterior mean of E(y | x, y > 0)
  HurdleDraws draws;                   // if asked for
};
HurdlePrediction hurdle_at(const ModelView& zero_model, const ModelView& positive_model, bool log_transform, const std::vector<std::string>& features,
                           const std::vector<DataColumn>& covariates, int n, double coverage, std::int32_t seed, bool keep_draws, int num_threads);

// The predictive distribution at the responses y of the rows (bart_checks.h: hurdle_scores)
PredictiveScores hurdle_scores_at(const ModelView& zero_model, const ModelView& positive_model, bool log_transform, const std::vector<std::string>& features,
                                  const std::vector<DataColumn>& covariates, int n, const std::vector<double>& y, int num_threads, bool joint = false);

// ---------------------------------------------------------------------------------------------------------------------
// Count regression with log-linear BART (Murray 2021; bart_log_linear.h): y_i is Poisson, or negative binomial with the variance mean + mean^2 / kappa,
// with the mean exposure_i mu_0 f(x_i), log f a sum of trees.

struct CountOptions : WrapperOptions {
  bool negative_binomial = false;
  std::vector<double> exposure;  // one per row, positive; empty: 1 each
  double prior_sd = NaN;         // of log f(x); NaN: from the counts and k (CountSpec)
  double dispersion_a = 5, dispersion_b = 3;  // kappa / (1 + kappa) ~ Beta(a, b)
};

struct CountFit {
  std::vector<std::string> features;
  FittedModel model;                     // its forest gives log f(x)
  double ln_base_rate = 0;               // log mu_0
  double prior_sd = NaN;                 // as used
  std::vector<double> dispersion;        // negative binomial: kappa of every kept sample
  std::vector<double> dispersion_trace;  // and of every iteration, (num_iterations + 1) x num_chains
};
// y: whole numbers, not negative and not all 0. Takes no sample_k = 1, num_warm_start or dispersed_starts
CountFit fit_count(const std::vector<DataColumn>& covariates, int n, const double* y, const CountOptions& options, int num_threads,
                   const BetweenSlices& between_slices, const std::atomic<bool>* stop = nullptr);

struct CountPrediction {
  DrawSummary mean;                        // of the expected count exposure mu_0 f(x)
  std::vector<double> pi_lower, pi_upper;  // the central interval of a new count (whole numbers), from its exact posterior predictive distribution
  std::vector<double> prob_zero;           // its probability of 0
  std::vector<double> mean_draws;          // n x G, if asked for
};
// dispersion: kappa of every sample (null: Poisson); exposure: one per row (null: 1 each)
CountPrediction count_at(const ModelView& model, double ln_base_rate, const double* dispersion, const std::vector<std::string>& features,
                         const std::vector<DataColumn>& covariates, int n, const double* exposure, double coverage, bool keep_draws, int num_threads);

}  // namespace bart

#endif
