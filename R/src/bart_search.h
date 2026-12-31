#ifndef BARTMACHINE_SEARCH_H
#define BARTMACHINE_SEARCH_H

#include "bart_core.h"

#include <functional>

namespace bart {

// Searches for the hyperparameters with the smallest cross-validated error, over ranges instead of a grid. The error has no gradient and is
// noisy, so the methods only compare values. Nothing here knows about trees: what is tried is a function of points.

// The range of one hyperparameter. low == high: it is fixed.
struct SearchRange {
  enum class Scale { linear, log, log_complement };  // log_complement: evenly in log(1 - x), for a probability near 1
  double low, high;
  Scale scale = Scale::linear;
  bool whole = false;  // a whole number; the others are rounded to 3 digits, so that a point can be typed in again

  double at(double u) const;        // the value at a share u of the range
  double share_of(double x) const;  // its inverse (0 for a fixed one)
};

enum class SearchMethod { random, halving, bayesian };

struct Trial {
  std::vector<double> point;
  double share;  // of the full length of the chains that the error was estimated with
  double error;
  int round;     // trials of one round were run together
};

// The errors at some points, each estimated with a share of the full chain length. NaN: not defined.
using SearchObjective = std::function<std::vector<double>(const std::vector<std::vector<double>>&, double)>;

// All trials in the order in which they were made. budget: the work, in trials of full length. The points are distinct, so there can be
// fewer if the ranges have few values.
//  random:   budget points, drawn at random but evenly (a randomly shifted low-discrepancy sequence; Bergstra and Bengio 2012)
//  halving:  about 3 budget random points with 1/9 of the chain length, the best third of them with 1/3, the best third of those with all of
//            it (successive halving, Jamieson and Talwalkar 2016). Each round is a third of the work.
//  bayesian: a third of the budget at random, then 3 points at a time with the largest expected improvement under a Gaussian process fitted to
//            the logarithms of the errors so far
// log_errors: the errors are logarithms already (a mean negative log density, of any sign), which that process takes as they are
std::vector<Trial> search(SearchMethod method, const std::vector<SearchRange>& ranges, int budget, std::int32_t seed,
                          const SearchObjective& objective, bool log_errors = false);

// About which share of the work of such a search is done after num_trials trials, for messages
double share_of_search(SearchMethod method, int budget, double num_trials);

// The trial to choose: the smallest error among those of full length. -1 if none is defined.
int best_trial(const std::vector<Trial>& trials);

// A Gaussian process with a Matern 5/2 kernel, a length scale per dimension and noise, fitted to values at points of the unit cube by the mode
// of its posterior under weak priors. The points are the rows of a matrix stored by rows.
class GaussianProcess {
 public:
  GaussianProcess(std::vector<double> points, int dim, std::vector<double> values);
  struct Prediction {
    double mean, sd;  // of the function, without the noise
  };
  Prediction predict(const double* point) const;
  // Adds an observation equal to its prediction, which takes the uncertainty away from its neighborhood
  void believe(const double* point);
  double noise_sd() const;

 private:
  double kernel(const double* a, const double* b) const;
  bool factor();                // false if the matrix is not numerically positive definite
  double log_posterior();       // of theta_, after factor()
  void fit();
  std::vector<double> x_, y_;   // y_: standardized
  int dim_, n_;
  double center_, spread_;
  std::vector<double> theta_;   // logarithms of the length scales, the function's sd and the noise's sd
  std::vector<double> l_, a_;   // the Cholesky factor (by rows) and the weights of the prediction
};

// The positions of num candidates (rows of a matrix stored by rows) to try next, by expected improvement on the best point so far, each in
// the belief that those before it gave what was predicted
std::vector<int> next_candidates(GaussianProcess process, const std::vector<double>& evaluated, const std::vector<double>& candidates, int dim, int num);

}  // namespace bart

#endif
