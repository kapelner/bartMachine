#ifndef BART_INTERNAL_HPP
#define BART_INTERNAL_HPP

#include "bart.hpp"

#include "bart_held_out.h"

#include <memory>
#include <deque>
#include <atomic>
#include <functional>
#include <string>
#include <vector>

// What bart.cpp and bart_wrapper_models.cpp share. Not a part of the interface: bindings include bart.hpp and bart_wrapper_models.hpp only.
namespace bart {
namespace internal {

// ---- Convergence diagnostics (R's bart_machine_convergence_diagnostics()) ----

// R's kept_draws_chain_layout(): the chains whose kept draws are compared (from 0) and the draws of each used, for quantities of the kept
// samples (pooled in chain order, share per chain, the last chain cut short when num_samples is not a multiple of num_chains)
struct KeptLayout {
  std::vector<int> chains;
  int length = 0, share = 0;
};
KeptLayout kept_layout(int num_samples, int num_chains);
// The pooled draws of the kept samples as a length x chains matrix following the layout (R's kept_draws_to_chains())
std::vector<double> to_chains(const std::vector<double>& pooled, const KeptLayout& layout);

// A quantity whose draws are compared: length x chains.size() of them
struct Quantity {
  int code;    // 0 sigma^2, 1 k, 2 number of leaves, 3 f(x), 4 a class probability, 5 tau^2, the variance of the random intercepts
  double row;  // of the training data, from 1; NaN: none
  std::vector<double> draws;
  int length;
  std::vector<int> chains;
};

// The kept iterations of every chain of a record of (num_iterations + 1) x num_chains numbers, as R's after_burn_in_by_chain()
template <class Record>
std::vector<double> kept_of_record(const Record& record, int num_iterations, int num_chains, int num_burn_in, int thin, int samples_per_chain) {
  std::vector<double> out;
  const std::size_t rows = static_cast<std::size_t>(num_iterations) + 1;
  for (int c = 0; c < num_chains; c++) {
    for (int j = 1; j <= samples_per_chain; j++) {
      out.push_back(static_cast<double>(record[rows * c + num_burn_in + static_cast<std::size_t>(j) * thin - 1]));
    }
  }
  return out;
}

void check_convergence_options(const ConvergenceOptions& options);
// The rows of the training data to check, from 1. rows_of_model: of the data the model was fitted to; 0 if it does not know
std::vector<int> convergence_rows(const ConvergenceOptions& options, const Table* training, int rows_of_model);

// Some rows (from 1) of a table, which holds their numbers
class RowsOfTable {
 public:
  RowsOfTable(const Table& from, const std::vector<int>& rows);
  RowsOfTable(const RowsOfTable&) = delete;
  RowsOfTable& operator=(const RowsOfTable&) = delete;
  const Table& table() const { return table_; }

 private:
  std::vector<std::vector<double>> numbers_;
  std::vector<std::vector<std::int32_t>> codes_;
  Table table_;
};

// f(x) at rows of the training data (their numbers there are for the names) as draws x chains. draws: rows x num_samples; probabilities: they are pnorm(f(x)),
// which is checked on the probit scale
std::vector<Quantity> f_at_rows(const std::vector<double>& draws, bool probabilities, const std::vector<int>& rows, const KeptLayout& layout);

struct ConvergenceSetup {
  int num_chains = 1, draws_per_chain = 0, thin = 1;
  bool dispersed_starts = false, classification = false;
};
// The named arrays of bart_convergence_diagnostics() (bart.h)
Results diagnose(const std::vector<Quantity>& quantities, const KeptLayout& layout, const std::vector<int>& rows, const ConvergenceSetup& setup,
                 const ConvergenceOptions& options);
// R's print() of them. leaves_name: the name of the i-th quantity where that is a number of leaves ("num_leaves"); multiclass: the rows are (row, class) pairs
std::string diagnostics_text(const Results& diagnostics, int max_rows_shown, const std::function<std::string(std::size_t)>& leaves_name, bool multiclass);

// ---- The checks of models (bart_model_checks.hpp) ----

// What the checks ask of a model of any kind. The functions keep what they need of the model alive. A model has the response and the settings of its fit only in the program
// that built it, and never its other training data, which the caller gives again.
struct CheckSubject {
  enum class Kind { regression, classes, count, hurdle, survival, other };
  Kind kind = Kind::other;
  std::string r_class = "bartMachine";  // that of R's object, for the messages
  std::string pred_type = "regression";  // R's: "classification", "ordinal", "multiclass"
  std::vector<std::string> levels;      // of kind classes; of a classification the one whose probability is predicted first
  double quantile = NaN;
  bool log_response = false, censored = false, use_missing_data = false;
  bool one_event = true;                // survival: neither competing risks nor recurrent events
  bool negative_binomial = false;

  bool has_fit = false;                 // built in this program
  int num_rows = 0;
  std::vector<double> y;                // as modelled (log(y), the time); of kind classes the number of the level, from 0
  std::vector<double> upper;            // the upper ends of a censored response
  std::vector<int> event;               // discrete-time survival
  std::vector<double> grid;             // its times

  // At new rows. y: as modelled (kind classes: not used); upper: empty, or the upper ends. joint: also what the tests of check_calibration() need, as one model
  // predicts all of these rows (joint_covariance() in the scores; draws)
  struct AtNew {
    PredictiveScores scores;
    std::vector<double> mean;           // the prediction, as modelled
    std::vector<double> probabilities;  // kind classes: n x levels
    std::vector<double> draws;          // joint: n x posterior draws x levels (of a binary model only its first level)
  };
  std::function<AtNew(const Table& data, const std::vector<double>& y, const std::vector<double>& upper, const double* exposure, int num_threads, bool joint)> at_new;
  // From the folds of the training data
  std::function<HeldOut(const Table& training, const HeldOutOptions& options, int num_threads, const ShareDone& progress)> held_out;
  std::function<std::vector<double>(const Table& training, const HeldOutOptions& options, int num_threads, const ShareDone& progress)> held_out_probabilities;
  // Simulated responses of the training rows by the model itself, n x min(num_draws, posterior draws)
  std::function<std::vector<double>(const Table& training, int num_draws, std::int32_t seed, int num_threads)> replicates;
  // Survival and cumulative hazards at new rows
  std::function<HeldOut(const Table& data, const std::vector<double>& time, const std::vector<double>& times, bool log_scale, int num_threads)> survival_at;

  // The predictors as numbers, by columns: those the trees split on, then the linear covariates
  struct Design {
    std::vector<double> x;
    std::vector<std::string> names;
  };
  std::function<Design(const Table& data)> design;
  int num_features = 0;                      // the first columns of it, those of the trees
  std::vector<double> feature_shares;        // of the splits, for each of them
  std::vector<std::string> numeric_columns;  // the predictors that are numbers
};

// The same of a model of a treatment's effects
// A table whose missing values are filled in
struct FilledTable {
  Table table;
  std::deque<std::vector<double>> numbers;
  std::deque<std::vector<std::int32_t>> codes;
};

struct CausalSubject {
  bool has_fit = false;
  std::vector<double> treatment, y, propensity, flagged;  // propensity: empty without
  bool propensity_given = false;                          // by the user
  std::vector<std::vector<double>> effect_draws;          // of the ATE, ATT and ATC
  double conf_level = 0.95;
  std::vector<TrainingColumn> columns;
  FitOptions propensity_options;                          // of the models of the folds
  std::function<std::shared_ptr<const FilledTable>(const Table&)> impute;  // of a causal forest that imputed its covariates; else empty
};

// format(x, digits = digits) in R
std::vector<std::string> r_format(const std::vector<double>& x, int digits);
// The matrix that R's pre_process_training_data() makes of the columns named (all if empty), with the column of the data behind each column
struct PlainMatrix {
  std::vector<double> x;
  std::vector<std::string> names;
  std::vector<int> data_column;
};
PlainMatrix plain_matrix(const Table& data, const std::vector<TrainingColumn>& columns);

// ---- Texts ----

// a number as R's as.character() (paste()) writes it
std::string r_number(double x);
// signif(x, digits) as as.character() writes it
std::string r_signif(double x, int digits);
// The features that new data give and a model's training data did not, and R's warning about them ("": none)
std::string ignored_features_warning(const Table& data, const std::vector<TrainingColumn>& columns, const std::vector<std::string>& features,
                                     bool missing_indicators);

// The line of R's summary() that says how to get the held-out error (with_cv: k_fold_cv() is one way), which summary_with_held_out() replaces
std::string held_out_hint(bool with_cv);

// Throws if a quantile model is asked for where there is none
void refuse_quantile(const FitOptions& options);

// Refuses the options of nonparametric errors, for all but ExtendedModel::fit()
void refuse_nonparametric_errors(const FitOptions& options);

// ---- Models that are built in the background (ModelBuild in bart.cpp) ----

// What is built, as far as the progress is told in it
struct BuildPlan {
  int num_chains = 1, num_burn_in = 0, num_samples = 0, thin = 1;
  std::vector<int> num_iterations;  // of every chain of each model
  std::vector<std::string> models;  // the names of the models; empty: there is one, without a name
  std::vector<double> work;         // the cost of an iteration of each model, relative to the others; empty: the same
  std::size_t first_counted = 0;    // the draws of the models before this one do not count, as those of the propensity scores

  BuildPlan() = default;
  // the chains and draws that the options ask for, for models of num_samples draws
  BuildPlan(const Options& o, int num_samples_, int num_threads, std::vector<std::string> models_ = {}, std::vector<double> work_ = {}, std::size_t first_counted_ = 0);
};
// How a fit that ModelBuild runs on its thread tells what it does. A fit that gets none (null) is an ordinary one
struct Followed {
  std::function<void(const BuildPlan&)> begin;           // before the sampler runs
  std::function<void()> ready;                           // the arguments are checked, so that the start can return. The first report says so too
  std::function<void(const std::vector<int>&)> report;   // the iterations of the chains of the first model, then of the second, ...
  const std::atomic<bool>* stop = nullptr;               // whether to end early
};
// options of a model that was stopped, for the models that its checks fit: as many draws and, if their number was given, chains as it has
template <class O>
void as_built(O& options, int num_samples, int num_chains) {
  options.num_samples = num_samples;
  options.num_chains = options.num_chains > 0 ? num_chains : options.num_chains;
}

// ---- Cross-validation ----

// R's round(x, 3) (the algorithm of R 4.0.0), of the shares of records misclassified
double round_share(double x);
// The settings of a search over a grid with the defaults of bartMachineCV() filled in: num_trees changes fastest, then (nu, q), k and alpha. num_cuts,
// sparse, sample_k and heteroskedastic are settings of the whole model: each combination of their values, a variant, has the points from starts[v] on
// (heteroskedastic changes fastest)
struct CvGrid {
  std::vector<int> num_trees;
  std::vector<double> k, nu, q, alpha;
  std::vector<int> num_cuts, sample_k, sparse, heteroskedastic;
  std::vector<std::size_t> starts;
  bool show_alpha = false, show_cuts = false, show_sample_k = false, show_sparse = false, show_heteroskedastic = false;
  std::size_t size() const { return k.size(); }
  std::size_t size_of(std::size_t variant) const { return (variant + 1 < starts.size() ? starts[variant + 1] : size()) - starts[variant]; }
};
CvGrid cv_grid(const CvOptions& cv, const Options& options, bool classification, bool k_is_drawn, bool multiclass);
std::vector<int> cv_folds(const CvOptions& cv, int n, const Options& options);
std::string cv_setting_text(const CvGrid& grid, std::size_t g, const std::string& what, bool with_nu_q);
// The positions of errors in increasing order, NaN last, ties in their order (R's order())
std::vector<std::size_t> increasing(const std::vector<double>& errors);

// R's background_convergence_line(), of what ModelBuild::progress(true) gives; "" without the convergence
std::string convergence_line(const Results& progress);

}  // namespace internal
}  // namespace bart

#endif
