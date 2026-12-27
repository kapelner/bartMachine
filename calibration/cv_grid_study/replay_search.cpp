// For replay_search.R: the Gaussian process of bartMachine/src/bart_search.h on points that were recorded
#include "bart_core.h"
#include "bart_search.h"
#include <Rcpp.h>

static std::vector<double> by_rows(const Rcpp::NumericMatrix& m) {
  std::vector<double> out;
  for (int i = 0; i < m.nrow(); i++) for (int j = 0; j < m.ncol(); j++) out.push_back(m(i, j));
  return out;
}
// [[Rcpp::export]]
Rcpp::IntegerVector next_points(Rcpp::NumericMatrix tried, std::vector<double> values, Rcpp::NumericMatrix candidates, int num) {
  const std::vector<double> x = by_rows(tried);
  return Rcpp::wrap(bart::next_candidates(bart::GaussianProcess(x, tried.ncol(), values), x, by_rows(candidates), tried.ncol(), num));
}
// [[Rcpp::export]]
Rcpp::NumericVector smoothed(Rcpp::NumericMatrix tried, std::vector<double> values) {
  const std::vector<double> x = by_rows(tried);
  const bart::GaussianProcess gp(x, tried.ncol(), values);
  Rcpp::NumericVector out(tried.nrow());
  for (int i = 0; i < tried.nrow(); i++) out[i] = gp.predict(&x[i * tried.ncol()]).mean;
  return out;
}
