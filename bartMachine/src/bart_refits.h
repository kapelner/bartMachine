#ifndef BARTMACHINE_REFITS_H
#define BARTMACHINE_REFITS_H

#include "bart_core.h"

#include "bart_model.h"

namespace bart {

// What R's functions do with many models built from the data and the settings of one: each takes the settings (spec), the data
// and the number of threads, and calls between_slices with the number of models done. Matrices are column-major.
using Progress = std::function<void(int)>;

// The fold (1, ..., num_folds) of every record, at random and of sizes that differ by at most 1
std::vector<int> random_folds(int n, int num_folds, std::int32_t seed);

// num_models models of the data itself
std::vector<ModelResult> replicates(const ModelSpec& spec, const TrainingData& data, int num_models, int num_threads,
                                    const Progress& between_slices);
// num_models x p: the share of every predictor among the splits (or among the uses by trees) of each
std::vector<double> replicate_inclusion(const ModelSpec& spec, const TrainingData& data, int num_models, bool count_trees,
                                        int num_threads, const Progress& between_slices);
// p x p x num_models
std::vector<int> replicate_interactions(const ModelSpec& spec, const TrainingData& data, int num_models, int num_threads,
                                        const Progress& between_slices);

// num_replicates x num_trees.size(): the RMSE of models with that many trees, on a share of the records held out at random or on
// the training data
std::vector<double> rmse_by_num_trees(const ModelSpec& spec, const TrainingData& data, const std::vector<int>& num_trees,
                                      int num_replicates, bool in_sample, double held_out, int num_threads,
                                      const Progress& between_slices);

// Row 0: the average inclusion proportions of num_for_average builds on the data; rows 1, ...: those of builds with a
// permuted response. (num_permuted + 1) x p
std::vector<double> permuted_inclusion_proportions(const ModelSpec& spec, const TrainingData& data, int num_for_average,
                                                   int num_permuted, int num_threads, const Progress& between_slices);

// How well models fit their training data after a permutation: the pseudo R^2 or, for classification, the share of records
// misclassified when a probability above prob_rule means the first class. The rows of the columns are permuted together, which keeps the
// relations between them; without columns the response is permuted.
std::vector<double> permuted_fit(const ModelSpec& spec, const TrainingData& data, const std::vector<int>& columns,
                                 int num_permuted, double prob_rule, int num_threads, const Progress& between_slices);

// One point of a grid of hyperparameters
struct GridPoint {
  double k, nu, chisq_quantile, alpha;
  int num_trees;
};
// n x grid.size(): the out-of-fold posterior means. fold holds 1, ..., num_folds. Every point has the same seeds.
std::vector<double> cross_validate(const ModelSpec& spec, const TrainingData& data, const std::vector<int>& fold, int num_folds,
                                   const std::vector<GridPoint>& grid, int num_threads, const Progress& between_slices);

// ---------------------------------------------------------------------------------------------------------------------
// Variable selection (Bleich, Kapelner, George and Jensen 2014)

// Every rule selects what is above its cutoff; one equal to it is not selected. The cutoffs are order statistics of the B permutations, so that
// at most alpha (B + 1) - 1 of them are at least as large as a selected proportion: counting the observed value as well, the local and the
// global max rule then select a useless predictor with probability at most alpha. (Not exactly the global SE rule,
// whose means and standard deviations are of the permutations alone. The paper takes the 1 - alpha quantile of the B
// null values; versions before 2.1.0 did that.) All are infinite if 1 / (B + 1) > alpha, where nothing can be selected.
struct Selection {
  std::vector<double> local_cutoff;            // of every predictor
  double global_max_cutoff = NaN;
  std::vector<double> permuted_mean, permuted_se;
  double global_se_constant = NaN;             // the cutoffs are permuted_mean + this * permuted_se
  std::vector<int> chosen[3];                  // local, global max, global SE: by decreasing proportion
};
// proportions: the matrix of permuted_inclusion_proportions
Selection select_variables(const std::vector<double>& proportions, int p, double alpha);

struct SelectionCvSettings {
  ModelSpec permuted;  // of the models that select
  ModelSpec final;     // of those that predict with the selected predictors
  int num_for_average = 5, num_permuted = 100;
  double alpha = 0.05, prob_rule = 0.5;
};
// num_folds x 3: the out-of-fold squared error, or number of records misclassified, of the predictors that each rule chose
std::vector<double> cross_validate_selection(const SelectionCvSettings& s, const TrainingData& data, const std::vector<int>& fold,
                                             int num_folds, int num_threads, const Progress& between_slices);

}  // namespace bart

#endif
