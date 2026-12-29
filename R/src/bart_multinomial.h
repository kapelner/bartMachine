#ifndef BARTMACHINE_MULTINOMIAL_H
#define BARTMACHINE_MULTINOMIAL_H

#include "bart_core.h"

#include "bart_forest.h"
#include "bart_model.h"

#include <atomic>
#include <functional>

namespace bart {

// Multinomial probit BART (Kindo, Wang & Pena 2016). Record i of class y_i has latent utilities W_i ~ N(G(x_i), Sigma), one
// sum of trees per utility, and its class is the one whose utility is largest. Given the other utilities and Sigma, the
// utility of one class is normal, so its forest is updated by an ordinary Gaussian BART step (a Chain whose latent responses and
// variance are set from here); the utilities are drawn from univariate truncated normals, one class at a time.
//
// Two versions:
// - independent (Sigma = I): one forest and one utility per class, no reference class. P(class k | G) is a one-dimensional integral.
// - full covariance: the utility of the last class (the reference) is 0, the K - 1 others have a full Sigma whose first diagonal
//   element is 1, which fixes the scale. Sigma is parameterized as in McCulloch, Polson & Rossi (2000):
//   Sigma = [1, gamma'; gamma, Phi + gamma gamma'], gamma ~ N(0, gamma_variance I), Phi ~ inverse Wishart(phi_df, phi_scale I),
//   both drawn from their full conditionals, so every step of the sampler is an exact Gibbs step. P(class k | G, Sigma) is a
//   simulated integral (a fixed set of normal vectors for every posterior sample, the same for every row).
struct MultinomialSpec {
  ModelSpec model;  // its settings must be those of classification (the leaf prior and the start of the utilities)
  int num_classes = 3;
  bool full_covariance = false;
  double gamma_variance = 0.25;  // the prior of Sigma: E(Sigma) has a unit diagonal and E(Phi) = (1 - gamma_variance) I
  double phi_df = NaN;           // NaN: (K - 2) + 3, the smallest with a finite mean of Phi
  double phi_scale = NaN;        // NaN: (phi_df - (K - 2) - 1) * (1 - gamma_variance)
  int num_utilities() const { return full_covariance ? num_classes - 1 : num_classes; }
};

struct MultinomialResult {
  std::vector<ForestArrays> forests;  // by utility, the kept samples of all chains in their order
  std::vector<double> covariances;    // with a full covariance: Sigma of every kept sample, D x D column-major, one after the other
  std::vector<double> covariance_trace;  // Sigma[2, 2] (full) of every iteration and chain, (num_iterations + 1) x num_chains, for diagnostics
  std::vector<int> num_leaves;        // (num_iterations + 1) x D x num_chains
  std::vector<unsigned char> mh_record;  // (num_iterations + 1) x num_trees x D x num_chains, see Chain::mh_record
};

// y: the class of every record, 0, ..., num_classes - 1 (with a full covariance the last is the reference class). stop and built: as for build_model(); a
// chain has all forests, so they end together
MultinomialResult build_multinomial(const MultinomialSpec& spec, std::shared_ptr<const Predictors> x, const std::vector<int>& y,
                                    int num_threads, const std::function<void(const std::vector<int>&)>& between_slices,
                                    const std::atomic<bool>* stop = nullptr, ModelSpec* built = nullptr);

namespace multinomial_detail {
// Adds the trees of a chain to those of the chains before it; empties from
void append_forest(ForestArrays& to, ForestArrays& from);
}  // namespace multinomial_detail

// The class probabilities of one row and draw given the utility means g (K of them), with Sigma = I. scratch is reused.
void independent_probabilities(const double* g, int num_classes, double* p, std::vector<double>& scratch);
// The same with a full covariance: g has the K - 1 utilities of the classes other than the reference (the last class); lz holds
// the num_mc vectors L z_m (L z of Sigma = L L', z standard normal), D values each
void correlated_probabilities(const double* g, int num_utilities, const double* lz, int num_mc, double* p);
// num_mc standard normal vectors of dimension d (antithetic pairs) from a fixed seed and the number of the posterior sample, so that
// predictions depend on nothing else, while the simulation errors of different samples are independent and average out in the means
std::vector<double> fixed_normals(int d, int num_mc, int sample = 0);
// The lower Cholesky factor of the d x d (column-major) positive definite matrix a, column-major
std::vector<double> cholesky(const double* a, int d);

// The class probabilities of n rows (x is n x p, column-major) under the kept samples of a model: forests are those of the
// utilities; covariances as in MultinomialResult (null for Sigma = I). draws (n x num_samples x K) and mean (n x K) may be null.
// column_class: where the probability of each class in the model's order (the utilities, then the reference) goes; null: in that order.
// logit: the forests are the logarithms of the class weights of the multinomial logistic model (bart_log_linear.h; no covariances).
void multinomial_probabilities(const std::vector<ForestView>& forests, const double* covariances, int num_classes,
                               const double* x, int n, int num_mc, int num_cores, double* draws, double* mean,
                               const int* column_class = nullptr, bool logit = false);
// The averages over the rows of the probabilities with the column set to each value (values x samples x classes), if a GPU can do it; else false, and out is not written
bool multinomial_partial_dependence_on_gpu(const std::vector<ForestView>& forests, const double* covariances, int num_classes, const double* x, int n, int column,
                                           const std::vector<double>& values, int num_mc, int num_cores, double* out, const int* column_class);

}  // namespace bart

#endif
