#ifndef BARTMACHINE_MODEL_H
#define BARTMACHINE_MODEL_H

#include "bart_core.h"

#include "bart_chain.h"
#include "bart_data.h"
#include "bart_forest.h"

#include <functional>

namespace bart {

// ---------------------------------------------------------------------------------------------------------------------
// Running independent jobs in parallel

class Job {
 public:
  virtual ~Job() = default;
  // Does a small piece of the work; false once the job is done
  virtual bool advance() = 0;
  // How far it is, for messages
  virtual int progress() const { return 0; }
};

// Runs jobs 0, ..., num_jobs - 1, at most num_threads at a time. The threads stop together about every 0.1 seconds;
// between_slices is then called, outside of any parallel region, with the progress of every job (-1: not started), so
// that the caller can print messages and look for an interrupt (it may throw). A job that throws stops everything
// with an error naming it ("<noun> <i> of <n> failed: ...").
void run_jobs(int num_jobs, int num_threads, const std::string& noun,
              const std::function<std::unique_ptr<Job>(int)>& make_job,
              const std::function<void(const std::vector<int>&)>& between_slices);

// ---------------------------------------------------------------------------------------------------------------------
// Models

struct ModelSpec {
  Settings settings;
  int num_chains = 1;
  int num_samples = 1000;  // kept in all the chains together
  bool has_seed = false;
  std::int32_t seed = 0;

  // every chain runs num_iterations() iterations and keeps samples_per_chain() samples (the last chain perhaps fewer)
  int samples_per_chain() const { return (num_samples - 1) / num_chains + 1; }
  int num_iterations() const { return settings.num_burn_in + settings.thin * samples_per_chain(); }
  int num_kept(int chain) const;
  // the iteration of kept sample j of a chain
  int kept_iteration(int j) const { return settings.num_burn_in + (j + 1) * settings.thin - 1; }
};

struct ModelResult {
  ForestArrays forest;
  ResponseScale scale;
  std::vector<double> sigsqs;             // (num_iterations + 1) x num_chains, on the scale of y
  std::vector<double> kept_sigsqs;        // the draw of the same iteration as the trees of each kept sample
  std::vector<int> num_leaves;            // (num_iterations + 1) x num_chains
  std::vector<unsigned char> mh_record;   // (num_iterations + 1) x num_trees x num_chains, see Chain::mh_record
  std::vector<double> in_sample_mean;     // if asked for
  ForestView view(const ModelSpec& spec, int p) const;
};

// Builds a model, its chains in parallel
ModelResult build_model(const ModelSpec& spec, std::shared_ptr<const Predictors> x, std::vector<double> y, bool in_sample,
                        int num_threads, const std::function<void(const std::vector<int>&)>& between_slices);

// ---------------------------------------------------------------------------------------------------------------------
// Many models on changed data, one thread each. All of them derive their seeds from the model's seed and the index of the
// build, so the results do not depend on the number of threads.

struct PermutationData {
  std::shared_ptr<const Predictors> x;
  std::vector<double> y;
  // the prior of sigma^2 of a build on permuted data comes from an OLS fit to that data (s_sq_y = "mse"), else it is
  // the model's
  bool ols_for_permuted = false;
  bool impute_for_ols = false;
};

// Row 0: the average inclusion proportions of num_for_average builds on the data; rows 1, ...: those of builds with a
// permuted response. (num_permuted + 1) x p, column-major.
std::vector<double> permuted_inclusion_proportions(const ModelSpec& spec, const PermutationData& data, int num_for_average,
                                                   int num_permuted, bool count_trees, int num_threads,
                                                   const std::function<void()>& between_slices);

// The pseudo R^2 of builds in which the given predictors were permuted (none given: the response was)
std::vector<double> permuted_pseudo_rsq(const ModelSpec& spec, const PermutationData& data,
                                        const std::vector<int>& predictors, int num_permuted, int num_threads,
                                        const std::function<void()>& between_slices);

// Out-of-fold posterior means. fold holds 1, ..., num_folds; fold_sample_var_y is the estimate behind each fold
// model's prior of sigma^2.
std::vector<double> cross_validate(const ModelSpec& spec, const PermutationData& data, const std::vector<int>& fold,
                                   int num_folds, const std::vector<double>& fold_sample_var_y, int num_threads,
                                   const std::function<void()>& between_slices);

// The sample variance of the residuals of the OLS regression of the transformed response on the predictors, as R's lm
// computes it (aliased columns are dropped). Records with a missing predictor are left out or, if impute, get the
// column's mean. NaN if no record is complete.
double ols_residual_variance(const Predictors& x, const std::vector<double>& y, bool impute);

}  // namespace bart

#endif
