#ifndef BART_ORDINAL_CALL_HPP
#define BART_ORDINAL_CALL_HPP

#include "bart_extended_models.hpp"

#include <cmath>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

// The functions of bart_extended_models.hpp that build many ordinal models by their names, with their arguments from one object of the language and their results in one form, for the
// bindings that use C++. Numbers of rows, features and folds are the engine's (features and points from 0, folds from 1).
struct OrdinalCall {
  std::string what;
  bart::Grid grid;
  std::vector<int> folds, columns;
  int num_folds = 5, loss = 3, num_replicates = 1, num_permutations = 1, num_trees = 20, num_trees_final = 50, stop_after = 0, count_trees = 0;
  double alpha = 0.05;

  // read: has(name), number(name), ints(name) and doubles(name) of the object
  template <class Read>
  OrdinalCall(std::string name, const Read& read) : what(std::move(name)) {
    for (const auto& [key, to] : {std::pair{"num_points", &grid.num_points}, {"num_folds", &num_folds}, {"loss", &loss}, {"num_replicates", &num_replicates},
                                  {"num_permutations", &num_permutations}, {"num_trees", &num_trees}, {"num_trees_final", &num_trees_final}, {"stop_after", &stop_after},
                                  {"count_trees", &count_trees}}) {
      if (read.has(key)) {
        const double value = read.number(key);
        if (!(std::abs(value) <= 2147483647) || value != std::floor(value)) {
          throw std::invalid_argument(std::string(key) + " must be a whole number");
        }
        *to = static_cast<int>(value);
      }
    }
    for (const auto& [key, to] : {std::pair{"grid_k", &grid.k}, {"grid_q", &grid.q}, {"grid_nu", &grid.nu}, {"grid_alpha", &grid.alpha}}) {
      if (read.has(key)) *to = read.doubles(key);
    }
    for (const auto& [key, to] : {std::pair{"grid_num_trees", &grid.num_trees}, {"folds", &folds}, {"columns", &columns}}) {
      if (read.has(key)) *to = read.ints(key);
    }
    if (read.has("alpha")) alpha = read.number("alpha");
  }

  bart::Results run(const bart::Table& data, const std::int32_t* level, const bart::ExtendedFitOptions& o, int threads, const bart::ShareDone& report) const {
    const auto vec = [](const char* name, std::vector<double> v) {
      const int size = static_cast<int>(v.size());
      return bart::NamedArray{name, std::move(v), {size}};
    };
    const auto rows = [](const char* name, std::vector<double> v, int n) {
      const int columns = static_cast<int>(v.size()) / n;
      return bart::NamedArray{name, std::move(v), {n, columns}};
    };
    if (what == "k_fold_cv") {
      return bart::ordinal_k_fold_cv(data, level, o, grid, folds, num_folds, static_cast<bart::CvLoss>(loss), threads, report);
    }
    if (what == "permutation_test") {
      bart::PermutationTest t = bart::ordinal_permutation_test(data, level, o, columns, num_permutations, threads, report, stop_after);
      return {vec("fit", {t.fit}), vec("permuted_fits", std::move(t.permuted_fits)), vec("p_value", {t.p_value})};
    }
    if (what == "replicate_inclusion") {
      return {rows("shares", bart::ordinal_replicate_inclusion(data, level, o, num_replicates, count_trees != 0, threads, report), num_replicates)};
    }
    if (what == "replicate_interactions") {
      bart::Interactions i = bart::ordinal_replicate_interactions(data, level, o, num_replicates, threads, report);
      return {vec("mean", std::move(i.mean)), vec("sd", std::move(i.sd))};
    }
    if (what == "select_variables") {
      bart::SelectedVariables s = bart::ordinal_select_variables(data, level, o, num_replicates, num_permutations, num_trees, alpha, threads, report);
      const auto numbers = [](const std::vector<int>& v) { return std::vector<double>(v.begin(), v.end()); };
      return {vec("inclusion", std::move(s.inclusion)), vec("local", numbers(s.chosen[0])), vec("global_max", numbers(s.chosen[1])), vec("global_se", numbers(s.chosen[2])),
              vec("local_cutoff", std::move(s.local_cutoff)), vec("global_max_cutoff", {s.global_max_cutoff}), vec("global_se_cutoff", std::move(s.global_se_cutoff))};
    }
    if (what == "select_variables_cv") {
      bart::SelectionCvOptions s;
      s.folds = folds;
      s.num_folds = num_folds;
      s.num_replicates = num_replicates;
      s.num_permutations = num_permutations;
      s.num_trees = num_trees;
      s.num_trees_final = num_trees_final;
      s.alpha = alpha;
      return bart::ordinal_select_variables_cv(data, level, o, s, threads, report);
    }
    throw std::invalid_argument("there is no function " + what + " for ordinal responses");
  }
};

#endif
