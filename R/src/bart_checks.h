#ifndef BARTMACHINE_CHECKS_H
#define BARTMACHINE_CHECKS_H

#include "bart_core.h"

#include "bart_data.h"

#include <functional>

namespace bart {

class Rng;

// Checks of what a model predicts against what was observed, best on records that the model was not fitted to: the calibration of
// probabilities and of predictive distributions. Matrices are column-major; "n x G" has a row per record and a column per posterior draw.

// A test: NaN where there is nothing to test
struct CheckTest {
  double statistic = NaN, df = NaN, p_value = NaN;
};

// The central interval of level conf of Wilson (1927) for a probability, from `successes` of n independent trials
std::pair<double, double> wilson_interval(double successes, double n, double conf);

// ---------------------------------------------------------------------------------------------------------------------
// The calibration of the probabilities p_i of outcomes y_i (0 or 1)

struct ProbabilityCalibration {
  // Groups of about equally many records with similar probabilities, ascending; equal probabilities are never split, so there may be fewer groups than asked for
  std::vector<double> predicted, observed, lower, upper;  // the mean probability, the share of outcomes 1, and its Wilson interval
  std::vector<int> count;
  double error = NaN;  // the mean over the records of |observed - predicted| of their groups (the expected calibration error)
  // Both are standard normal if the outcomes are independent with these probabilities. location: sum (y - p) / sqrt(sum p (1 - p)), positive if the outcome
  // is more frequent than predicted. spread: Spiegelhalter's (1986) z, sum (y - p)(1 - 2 p) / sqrt(sum (1 - 2 p)^2 p (1 - p)), positive if the
  // probabilities are too close to 0 and 1, negative if they are too close to 1/2
  // For new data, which one model predicts: with the n x G posterior draws of the probabilities the variances in both denominators are those of outcomes that are
  // independent given the draw, so that they have the covariances between the records that the posterior gives them (see joint_covariance())
  CheckTest location, spread;
};
ProbabilityCalibration probability_calibration(const double* prob, const double* outcome, int n, int num_bins, double conf, const double* draws = nullptr, int G = 0);

// ---------------------------------------------------------------------------------------------------------------------
// The calibration of predictive distributions F_i of responses y_i

// Per record: P(Y < y) and P(Y <= y), equal for a continuous response, and the log of the density (or probability) of y. For a censored response, known to lie
// in (y, upper]: the distribution function at both ends, and the log of the probability between them.
struct PredictiveScores {
  std::vector<double> below, at_most, ln_density;
  std::vector<double> covariance;  // if asked for (joint): joint_covariance()
  explicit PredictiveScores(int n = 0) : below(n), at_most(n), ln_density(n) {}
};

// The covariance (3 x 3) of the three statistics of uniformity_tests(), each a sum over the n records over sqrt(n), if the records are new data that one model
// predicts. What the model has wrong (the mean, the noise) is then shared by the records, and the posterior says how much that is: given draw g the records are
// independent, and the term of record i has the mean m_ig, whose mean over the draws is 0. So the covariance is that of independent uniform values, the identity, plus
// that of sum_i m_ig over the draws less the sum of those of each m_ig, over n: the covariances between different records.
// cuts(): a function for one thread. For record i it writes the distribution functions of R draws at ascending points, all draws of the first point first, and returns
// the number of points, which divide the line into cells within which a response counts as an average one; 0: the term does not depend on the draw (a censored record)
using CutFunction = std::function<int(int i, std::vector<double>& cdf)>;
std::vector<double> joint_covariance(int n, int R, int num_threads, const std::function<CutFunction()>& cuts);
// Standard normal quantiles that divide the line into cells of equal probability, where the points of a continuous response are
const std::vector<double>& cut_quantiles();
// At most this many draws are used (evenly spaced)
constexpr int JOINT_DRAWS = 500;

// Equal mixtures over the draws of N(means[i, g], variances[i, g]); variances: n x G, or G (one per draw). upper: empty, or per record the end of the interval
// of a censored response (y itself: observed; INF: right-censored)
PredictiveScores normal_scores(const std::vector<double>& means, const std::vector<double>& variances, const std::vector<double>& y,
                               const std::vector<double>& upper, int G, int num_threads, bool joint = false);
// ln_density of normal_scores() alone, to the bit, for one variance per draw (G) and without censoring. weights: empty, or of every draw (they sum to 1)
std::vector<double> normal_ln_density(const std::vector<double>& means, const std::vector<double>& variances, const std::vector<double>& y,
                                      const std::vector<double>& weights, int num_threads);
// Of Poisson, or with dispersion (kappa of every draw) negative binomial counts with these means
PredictiveScores count_scores(const std::vector<double>& means, const std::vector<double>& dispersion, const std::vector<double>& y, int G, int num_threads, bool joint = false);
// Of the two-part model (see hurdle_draws in bart_wrappers.h). The density of y > 0 has the probability of a positive response as a factor
PredictiveScores hurdle_scores(const std::vector<double>& positive, const std::vector<double>& location, const std::vector<double>& sigsqs, bool log_scale,
                               const std::vector<double>& y, int num_threads, bool joint = false);

// The probability integral transforms: uniform between both values of the distribution function (Smith 1985), which makes them uniform on (0, 1) under
// the right model for discrete and for censored responses too. One random number per record, used or not,
// from another stream than that of a model with this seed.
std::vector<double> integral_transforms(const std::vector<double>& below, const std::vector<double>& at_most, std::int32_t seed);

// Neyman's (1937) smooth test of the uniformity of u, by the first three Legendre polynomials on (0, 1). Each component is about standard normal for uniform
// values. location: positive if the responses are above their predictions; spread: positive if more of them than expected are in the tails (the
// distributions are too narrow), negative if too wide; skewness: positive if the lower tails are too light and the upper ones too heavy, or the
// reverse, once location is allowed for; omnibus: the sum of the squares, chi^2 with 3 degrees of freedom
struct UniformityTests {
  CheckTest location, spread, skewness, omnibus;
};
// covariance: empty for independent records, such as held-out ones of the training data; joint_covariance() for new data
UniformityTests uniformity_tests(const std::vector<double>& u, const std::vector<double>& covariance = {});

// The density of u in num_bins equal parts of (0, 1), and the central interval of level conf that each has for uniform values (from the binomial distribution)
struct Histogram {
  std::vector<double> density;
  double lower = NaN, upper = NaN;
};
Histogram uniform_histogram(const std::vector<double>& u, int num_bins, double conf);

// For every level, the share of u in the central interval of that level, |2 u - 1| <= level, with its Wilson interval
struct CoverageCurve {
  std::vector<double> coverage, lower, upper;
};
CoverageCurve coverage_curve(const std::vector<double>& u, const std::vector<double>& levels, double conf);

// The share of u in the central interval of one level (|2 u - 1| <= level) by groups of about equally many records of similar predictions (score_groups()), which
// must not depend on the responses that u is of: held-out ones. from, to: the smallest and the largest prediction of a group (their exp with log_scale); lower,
// upper: the Wilson interval of the share. test: whether the shares differ between the groups, Pearson's chi^2 for their equality (degrees of freedom: groups - 1; NaN
// for one group). Not whether all differ from the level: that is what uniformity_tests() is for, and an error of the estimated noise, which moves the shares of all
// groups together, would be found too often on new data (calibration/model_diagnostics)
struct CoverageByPrediction {
  std::vector<double> from, to, coverage, lower, upper;
  std::vector<int> count;
  CheckTest test;
};
CoverageByPrediction coverage_by_prediction(const std::vector<double>& u, const std::vector<double>& predicted, bool log_scale, int num_groups, double level, double conf);

// ---------------------------------------------------------------------------------------------------------------------
// Posterior predictive checks: new responses of the same records, one set per posterior draw, and statistics of them

// Which R of G posterior draws are used, evenly spaced (all if R >= G), and these columns of an n x G matrix
std::vector<int> spaced_draws(int G, int R);
std::vector<double> some_draws(const std::vector<double>& draws, int n, int G, int R);
// n x min(R, G): y ~ N(means[i, g], variances[i, g]) (means: n x G; variances: n x G, or G); with log_response exp(y)
std::vector<double> normal_replicates(const std::vector<double>& means, const std::vector<double>& variances, int n, int G, bool log_response, int R, std::int32_t seed);
// Poisson, or with dispersion (kappa of every draw) negative binomial counts
std::vector<double> count_replicates(const std::vector<double>& means, const std::vector<double>& dispersion, int n, int G, int R, std::int32_t seed);

// Statistics of the columns of an n x G matrix. variance: with n - 1; skewness: the third central moment over the 1.5th power of the second (NaN if constant)
enum class SampleStatistic { mean, variance, skewness, min, max, share_zeros };
std::vector<double> statistic_of_columns(const double* x, int n, int G, SampleStatistic statistic);

// The statistic of the data against those of the replicates: their mean and central interval, and twice the smaller of the shares of them at least as large and at
// least as small as the observed one (at most 1)
struct PredictiveCheck {
  double mean = NaN, lower = NaN, upper = NaN, p_value = NaN;
};
PredictiveCheck predictive_check(double observed, const std::vector<double>& replicated, double conf);

// The sum of the log densities of n records, its standard error from the variation between them (NaN for one), and their mean
struct LogScore {
  double sum = NaN, se = NaN, mean = NaN;
};
LogScore log_score(const std::vector<double>& ln_density);

// ---------------------------------------------------------------------------------------------------------------------
// Checks of predicted survival. Record i has the time time[i], at which it had the event (event[i] = 1) or was censored (0); censoring at the time of an event
// comes after it. Predicted survival: n x K at K ascending times (column-major).

// Harrell's concordance index: of the pairs of records whose order is known (the earlier one had the event), the share whose scores have the same order (a
// larger score: longer survival; equal scores count half). se: by the jackknife, leaving out one record at a time. NaN without such pairs
struct Concordance {
  double estimate = NaN, se = NaN, pairs = 0;
  double lower = NaN, upper = NaN;  // of level conf: the estimate less and plus the normal quantile times se, within [0, 1]
};
Concordance concordance_index(const std::vector<double>& score, const std::vector<double>& time, const std::vector<int>& event, double conf = 0.95);

// The Kaplan-Meier estimate at the times `at` (ascending), with central intervals of level conf on the log(-log) scale from Greenwood's variance (NaN where
// the estimate is 0 or 1)
struct KaplanMeier {
  std::vector<double> survival, lower, upper;
  std::vector<int> at_risk;  // just before the time
};
KaplanMeier kaplan_meier(const std::vector<double>& time, const std::vector<int>& event, const std::vector<double>& at, double conf);

// The Brier score at every time, sum w_i (I(T_i > t) - S_i(t))^2 / sum w_i, with the inverse probability of censoring weights of Graf, Schmoor, Sauerbrei and
// Schumacher (1999): w_i = 1 / G(min(T_i, t)-), or 0 for a record censored before t; G is the Kaplan-Meier estimate of the censoring distribution. reference: that of the
// Kaplan-Meier estimate of all records as everyone's prediction. integrated: the areas under both curves from (0, 0) by the trapezoid rule, over the last time
struct BrierCurve {
  std::vector<double> score, reference, scaled;  // scaled: 1 - score / reference
  double integrated = NaN, integrated_reference = NaN, integrated_scaled = NaN;
};
BrierCurve survival_brier(const std::vector<double>& survival, const std::vector<double>& time, const std::vector<int>& event, const std::vector<double>& at);

// The area under each record's predicted survival from S(0) = 1 to the last time (trapezoid rule): its predicted survival time, restricted to that horizon
std::vector<double> survival_areas(const std::vector<double>& survival, int n, const std::vector<double>& at);

// 0, ..., num_groups - 1: groups of about equally many records by ascending score; equal scores are never split, so there may be fewer
std::vector<int> score_groups(const std::vector<double>& score, int num_groups);

// The number of events of each group against the number expected, the sum of the cumulative hazards of the records at their own times: their difference is a
// martingale with the variance `variance`, so (observed - expected) / sqrt(variance) is about standard normal for the right model
struct ObservedExpected {
  std::vector<int> size, observed;
  std::vector<double> expected;
  std::vector<CheckTest> test;
};
// The cumulative hazards of discrete-time predictions up to the position (1-based, 0: none) of each record's time in the grid, from its survival at the K times of the
// grid (n x K): the sum of h_j = 1 - S_j / S_(j-1), and the variance of the martingale, the sum of h_j (1 - h_j)
struct CumulativeHazards {
  std::vector<double> hazard, variance;
};
CumulativeHazards cumulative_hazards(const std::vector<double>& survival, const std::vector<int>& position);
ObservedExpected observed_expected(const std::vector<int>& group, int num_groups, const std::vector<int>& event, const std::vector<double>& cumulative_hazard,
                                   const std::vector<double>& variance);

// All of it: the scores are the areas under the curves; group: of each record, 0 the highest risk (the smallest area). predicted (the average predicted survival) and the
// parts of kaplan_meier: K values per group, group after group
struct SurvivalChecks {
  Concordance concordance;
  BrierCurve brier;
  std::vector<int> group;
  ObservedExpected by_group, all;
  std::vector<double> predicted;
  KaplanMeier kaplan_meier;
};
SurvivalChecks survival_checks(const std::vector<double>& survival, const std::vector<double>& at, const std::vector<double>& time, const std::vector<int>& event,
                               const std::vector<double>& cumulative_hazard, const std::vector<double>& variance, int num_groups, double conf);

// ---------------------------------------------------------------------------------------------------------------------
// Checks of the assumptions behind an estimated treatment effect. x: the covariates as columns of numbers, NaN where missing; treatment: 0 or 1

enum class Estimand { ate, att, atc };
// The weights that make both arms like all units (1 / P(own arm)), like the treated (1, and p / (1 - p) for the controls) or like the controls
std::vector<double> balancing_weights(const std::vector<double>& propensity, const std::vector<double>& treatment, Estimand estimand);

// Per covariate, from the records that have it: the means of both arms, their difference over the pooled standard deviation sqrt((s_1^2 + s_0^2) / 2), and the ratio of the
// variances s_1^2 / s_0^2; and the same with weights (the standard deviation stays the one without). NaN where a variance is 0, and
// for the ratios of covariates with two values, whose variances follow from the means
struct CovariateBalance {
  std::vector<double> mean_treated, mean_control, difference, variance_ratio, weighted_difference, weighted_variance_ratio;
  double effective_treated = NaN, effective_control = NaN;  // Kish's effective numbers of units with the weights, (sum w)^2 / sum w^2
};
CovariateBalance covariate_balance(const Columns& x, const std::vector<double>& treatment, const std::vector<double>& weights);

// What each observed covariate would do as an unmeasured confounder, by least squares (missing values: the column's mean). The columns of a factor have the same
// data_column, and are left out together. difference: how much higher covariate j is among the treated, given the other covariates, in standard deviations of j;
// effect: the change of the response with one standard deviation of j, given the treatment and the other covariates, in standard deviations of the
// response. Their product is the bias, in standard deviations of the response, of a linear estimate of the effect that leaves out j. NaN for a constant one
struct ConfounderBenchmarks {
  std::vector<double> difference, effect;
  std::vector<double> bias;  // difference effect sd_y
  double sd_y = NaN;         // of the response
};
ConfounderBenchmarks confounder_benchmarks(const Columns& x, const std::vector<int>& data_column, const std::vector<double>& treatment,
                                           const std::vector<double>& y, int num_threads);

// The propensity scores of an arm: their range and median, and how many are outside of the range of the other arm
struct ArmOverlap {
  int size = 0, outside = 0;
  double min = NaN, median = NaN, max = NaN;
};
struct Overlap {
  ArmOverlap treated, control;
};
Overlap propensity_overlap(const std::vector<double>& propensity, const std::vector<double>& treatment);

// The bias that would explain an effect away (VanderWeele and Arah 2011): an unmeasured confounder whose mean differs by delta between the arms given the
// covariates, and that changes the response by gamma per unit, adds gamma delta to every draw of the effect. bias_estimate and bias_interval: what moves the mean
// of the draws, and the nearer end of their central interval, to 0 (0 if the interval contains 0). strength: sqrt(|bias| / sd_y), the delta (in standard deviations
// of the confounder) and gamma (in those of the response) that have this product when they are equal
struct Sensitivity {
  double estimate = NaN, lower = NaN, upper = NaN, bias_estimate = NaN, bias_interval = NaN, strength_estimate = NaN, strength_interval = NaN;
};
Sensitivity confounding_sensitivity(const std::vector<double>& effect_draws, double sd_y, double conf);

// ---------------------------------------------------------------------------------------------------------------------
// Where a model fails: a small regression tree of the held-out errors on the predictors

// A tree whose splits reduce the squares of the errors the most, with at least min_size records per leaf and at most max_depth splits above it. Missing values go to
// the side where they reduce the squares more. Nodes: the root first, daughters after their parent
struct ErrorTree {
  struct Node {
    int parent = -1;
    bool is_left = false;           // the daughter with the values at most `value` of the parent
    int column = -1;                // of its split; -1: a leaf
    double value = NaN;
    bool missing_left = false;
    int leaf = -1;                  // the number of the leaf
  };
  std::vector<Node> nodes;
  std::vector<int> leaf_of_record;
  int num_leaves = 0;
};
// The leaves with their errors: mean, its standard error from the leaf's own variance, z = mean / se, and the p-value: the share of num_sign_flips sets of the errors with
// random signs (the data counted as one more) whose tree, grown the same way, has a leaf with |z| at least as large. It therefore allows for the search for the splits and for the
// number of leaves. The signs keep the size of every error at its record, so it is exact for independent errors that are symmetric about 0, whatever their variances (a wild
// bootstrap, as in permuted_fit()'s sign_flip_design)
// The leaves are renumbered: the first has the largest |z|. lower, upper: the interval of level conf of the mean from the t distribution, which does not allow for
// the search; share: the share of the sum of all squared errors that is size mean^2
struct ErrorRegions {
  ErrorTree tree;
  std::vector<int> size;
  std::vector<double> mean, se, lower, upper, share;
  std::vector<CheckTest> test;
};
ErrorRegions error_regions(const Columns& x, const std::vector<double>& errors, int max_depth, int min_size, int num_sign_flips, double conf,
                           std::int32_t seed, int num_threads);
// Every leaf in words, such as "x1 > 0.31 & g_b = 1": the tightest conditions on each side of each column, in the order of the splits from the root. Columns of 0
// and 1 get "= 0" or "= 1"; "(x1 > 0.31 or missing)" where the column has missing values that go there; "all records" for a tree without splits
std::vector<std::string> region_names(const ErrorTree& tree, const Columns& x, const std::vector<std::string>& column_names);
// A number to 4 significant digits, without zeros at the end: "0.31", "-1250", "1.5e-07"
std::string four_digits(double x);

// ---------------------------------------------------------------------------------------------------------------------
// How far new records are from the training data (Meyer and Pebesma 2021): the distance to the nearest training record, over the mean distance between training
// records, in predictors divided by their standard deviation and multiplied by their weight. A pair of records is compared in the predictors that both have, scaled up to
// all of them; without any the distance is NaN. Predictors that are constant in the training data are left out.
struct Dissimilarity {
  std::vector<double> index;     // of the new records
  std::vector<int> flagged;      // 1 if above the threshold, 0 if not, -1 if the index is NaN
  std::vector<int> nearest;      // the training record, -1 if there is none
  std::vector<double> training;  // the same of training records, each to its nearest other: of all, or of MOST_COMPARED evenly spaced ones
  double threshold = NaN;        // the largest value of `training` that is at most the third quartile plus 1.5 times the interquartile range
  static constexpr int MOST_COMPARED = 5000;
};
Dissimilarity dissimilarity(const Columns& training, const Columns& fresh, const std::vector<double>& weights, int num_threads);
// 1 where a value of the new data is outside of the range of its column in the training data (as many as new values), 0 where it is inside or missing
std::vector<int> outside_range(const Columns& training, const Columns& fresh);

}  // namespace bart

#endif
