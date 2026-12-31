#ifndef BARTMACHINE_MULTICLASS_H
#define BARTMACHINE_MULTICLASS_H

#include "bart_core.h"

#include "bart_forest.h"
#include "bart_model.h"
#include "bart_model_file.h"

#include <atomic>
#include <functional>

namespace bart {

// Multiclass classification: a response with K >= 3 classes, coded 0, ..., K - 1. The entry points for R and the other
// language bindings: build_multiclass fits a model, multiclass_probabilities predicts the class probabilities (posterior draws
// and means), multiclass_errors and multiclass_intervals summarize them. Everything is free of R.
//
// Four methods:
// - sequential: K - 1 binary probit BART models (as BART::mbart). With the classes in the order class_order, model k is fit to the
//   records of classes class_order[k], ..., class_order[K - 1] and gives q_k = P(y = class_order[k] | y is one of these). A draw of the
//   class probabilities combines draw g of every model: P(class_order[k]) = q_k prod_{j < k} (1 - q_j), P(class_order[K - 1]) =
//   prod_{j < K - 1} (1 - q_j). The models have independent posteriors, so every such combination is a posterior draw.
// - probit_independent: multinomial probit with independent utilities, one forest per class (bart_multinomial.h).
// - probit: multinomial probit with K - 1 correlated utilities relative to the reference class, and their covariance (bart_multinomial.h).
// - logit: multinomial logistic (Murray 2021), one forest per class, whose exponential is the weight of the class (bart_log_linear.h). It
//   takes no sample_k = 1, num_warm_start or dispersed_starts.
enum class MulticlassMethod { sequential = 0, probit_independent = 1, probit = 2, logit = 3 };

struct MulticlassSpec {
  ModelSpec model;  // the settings of binary classification; every forest has model.settings.num_trees trees
  int num_classes = 3;
  MulticlassMethod method = MulticlassMethod::sequential;
  std::vector<int> class_order;  // sequential: all K classes; empty: 0, ..., K - 1
  int reference_class = -1;      // probit: the class whose utility is 0; -1: the last class (K - 1)
  // the prior of the covariance of the probit, see MultinomialSpec (NaN: the default)
  double gamma_variance = 0.25, phi_df = NaN, phi_scale = NaN;
};

// A fitted model. Forest f (its kept samples in chain order) belongs to class forest_class[f]: for the sequential method the class its
// binary model splits off (whose probability it gives on the probit scale, pnorm of the sum of the trees), for the probit methods the
// class whose utility it is, and for logit the class whose log weight it is (the sum of the trees itself). last_class: the class of the
// sequential method that comes last, or the reference class of the probit (-1 for probit_independent and logit).
struct MulticlassModel {
  MulticlassMethod method = MulticlassMethod::sequential;
  int num_classes = 0, num_samples = 0, num_trees = 0, p = 0;
  std::vector<ForestArrays> forests;
  std::vector<int> forest_class;
  int last_class = -1;
  std::vector<double> covariances;  // probit: the covariance of the utilities of every kept sample, D x D column-major, D = K - 1
  // diagnostics: the number of leaves of each forest after every iteration of every chain, (num_iterations + 1) x num_chains per forest
  std::vector<std::vector<int>> num_leaves;
  std::vector<double> sigma22;  // probit: Sigma[2, 2] after every iteration, (num_iterations + 1) x num_chains
};

// x: n x p, column-major (missing values NaN); y: the class of every record. between_slices: as for build_model (progress of each
// chain of the running fits; may throw to stop). stop and built (null: the model is not to be stopped): the model ends early once stop is true, with the same
// number of samples of every chain in every forest, as the one that a shorter run gives; built says how many (0: none, and the model is empty). The chains
// of all methods but sequential have all forests, and end as those of build_model(). With stop the binary models of the sequential method advance together
// (build_together()), else one after the other as threads get free.
MulticlassModel build_multiclass(const MulticlassSpec& spec, const double* x, int n, int p, const std::vector<int>& y, int num_threads,
                                 const std::function<void(const std::vector<int>&)>& between_slices, const std::atomic<bool>* stop = nullptr,
                                 ModelSpec* built = nullptr);

// A model wherever its arrays are held
struct MulticlassView {
  MulticlassMethod method;
  int num_classes;
  std::vector<ForestView> forests;
  const int* forest_class;
  int last_class;
  const double* covariances;  // probit only
};
MulticlassView view_of(const MulticlassModel& model);

// The class probabilities of the n rows of x (n x p, column-major): draws, n x num_samples x K (row fastest), and their posterior
// means, n x K; either may be null. num_mc: the number of fixed normal vectors of the simulated probabilities of the probit method.
void multiclass_probabilities(const MulticlassView& model, const double* x, int n, int num_mc, int num_threads, double* draws, double* mean);

struct MulticlassErrors {
  std::vector<int> counts;  // K x K, [actual + K * predicted]: the predicted class is the most probable one (the first of ties)
  double misclassified = NaN;
  double brier = NaN;     // the mean over rows of sum_k (p_k - [y = k])^2
  double log_loss = NaN;  // - the mean of log p_y, with p_y at least 1e-15
};
// prob: n x K
MulticlassErrors multiclass_errors(const int* y, const double* prob, int n, int num_classes);

// n x 2 x K: the central intervals of every class probability with the given posterior probability, from draws n x num_samples x K
void multiclass_intervals(const double* draws, int n, int num_samples, int num_classes, double coverage, int num_threads, double* intervals);

// The losses of class probabilities that the functions below can minimize or test with
enum class MulticlassLoss { brier = 0, log_loss = 1, misclassification = 2 };
double loss_of(const MulticlassErrors& errors, MulticlassLoss loss);

// The out-of-fold class probabilities (posterior means, n x K) of one model: every fold is predicted by a model of the others, with the seed
// derive_seed(spec.model.seed, f)
std::vector<double> multiclass_held_out(const MulticlassSpec& spec, const double* x, int n, int p, const std::vector<int>& y, const std::vector<int>& folds,
                                        int num_mc, int num_threads, const std::function<void(const std::vector<int>&)>& between_slices);

// Cross-validation, for bartMachineCV: for each of the settings (complete ModelSpecs, e.g. spec.model with another num_trees, k or
// alpha), a model is fit to the records of all folds but one and predicts the class probabilities (posterior means) of that fold;
// the result is the errors of the out-of-fold probabilities of all records, one per setting. folds: the fold of every record, 1, ..., F.
// The model of setting g and fold f has the seed derive_seed(settings[g].seed, f) (a fresh seed if the setting has none). after_setting gets the number of
// settings that are done, after each.
std::vector<MulticlassErrors> multiclass_cross_validate(const MulticlassSpec& spec, const std::vector<ModelSpec>& settings, const double* x,
                                                        int n, int p, const std::vector<int>& y, const std::vector<int>& folds, int num_mc,
                                                        int num_threads,
                                                        const std::function<void(const std::vector<int>&)>& between_slices,
                                                        const std::function<void(int)>& after_setting = nullptr);

// The permutation test of covariate importance, for cov_importance_test: num_permutations models fit with the rows of the given columns
// of x permuted together (or, with no columns, the classes y permuted), each giving the loss of its in-sample class probabilities
// (posterior means). Permutation b shuffles with the seed derive_seed(seed, 2 b) and fits with derive_seed(seed, 2 b + 1), seed being
// spec.model's (a fresh one if it has none).
std::vector<double> multiclass_permuted_losses(const MulticlassSpec& spec, const double* x, int n, int p, const std::vector<int>& y,
                                               const std::vector<int>& columns, int num_permutations, MulticlassLoss loss, int num_mc,
                                               int num_threads, const std::function<void(const std::vector<int>&)>& between_slices);

// Partial dependence, for pd_plot: for each value v of column `column` (0-based) and each posterior sample, the class probabilities
// averaged over the n rows of x (n x p, column-major) with that column set to v. Returns values.size() x num_samples x K (value fastest).
std::vector<double> multiclass_partial_dependence(const MulticlassView& model, const double* x, int n, int column, const std::vector<double>& values,
                                                  int num_mc, int num_threads);

// The model file (bart_model_file.h, kinds 20-23): a model as serialize_model() writes it, with the class labels in their order, the
// columns of the training data and the features (the columns of the model matrix that all forests split on); and back.
struct MulticlassFileInfo {
  std::vector<std::string> class_labels;  // K, in the order of the class codes
  std::vector<std::string> features;
  std::vector<StoredColumn> columns;
  bool use_missing_data = false, missing_indicators = false;
  int num_chains = 1;
  bool has_seed = false;
  std::int32_t seed = 0;
  int num_mc = 500;  // what predictions of the probit use
};
StoredModel stored_multiclass(const MulticlassModel& model, const MulticlassFileInfo& info);
MulticlassModel multiclass_of_stored(const StoredModel& stored, MulticlassFileInfo* info);
bool is_multiclass_kind(ModelKind kind);

}  // namespace bart

#endif
