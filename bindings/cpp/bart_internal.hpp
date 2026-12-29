#ifndef BART_INTERNAL_HPP
#define BART_INTERNAL_HPP

#include "bart.hpp"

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
  int code;    // 0 sigma^2, 1 k, 2 number of leaves, 3 f(x), 4 a class probability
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

}  // namespace internal
}  // namespace bart

#endif
