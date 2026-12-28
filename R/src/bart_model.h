#ifndef BARTMACHINE_MODEL_H
#define BARTMACHINE_MODEL_H

#include "bart_core.h"

#include "bart_chain.h"
#include "bart_data.h"
#include "bart_dpm.h"
#include "bart_forest.h"

#include <atomic>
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
// with an error naming it ("<noun> <i> of <n> failed: ..."). If several neighboring jobs make one thing, jobs_per_thing, the error
// names the thing.
void run_jobs(int num_jobs, int num_threads, const std::string& noun,
              const std::function<std::unique_ptr<Job>(int)>& make_job,
              const std::function<void(const std::vector<int>&)>& between_slices, int jobs_per_thing = 1);

// ---------------------------------------------------------------------------------------------------------------------
// Models

struct Augmentation;  // bart_augment.h

struct ModelSpec {
  Settings settings;
  int num_chains = 1;
  int num_samples = 1000;  // kept in all the chains together
  bool has_seed = false;
  std::int32_t seed = 0;
  std::shared_ptr<const Augmentation> augmentation;  // the additions to the sampler (bart_augment.h); null: none
  std::shared_ptr<const std::vector<ChainStart>> starts;  // where every chain starts (chain_starts); null: at stumps, as the settings say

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
  std::vector<double> ks;                 // the same for k, if it is sampled
  std::vector<double> split_probs;        // the posterior means of the split probabilities with the sparse prior
  std::vector<double> concentrations;     // of its Dirichlet distribution, like ks
  std::vector<double> kept_sigsqs;        // the draw of the same iteration as the trees of each kept sample
  std::vector<int> num_leaves;            // (num_iterations + 1) x num_chains
  std::vector<unsigned char> mh_record;   // (num_iterations + 1) x num_trees x num_chains, see Chain::mh_record
  std::vector<double> in_sample_mean;     // if asked for
  // with additions to the sampler: their draws in the kept samples (Augmentation::draws_per_sample each), and the kept trees of the second forest
  std::vector<double> augmentation_draws;
  ForestArrays second_forest;
  ErrorDraws error_draws;  // with nonparametric errors (bart_dpm.h)
  ForestView view(const ModelSpec& spec, int p) const;
};

// Starts for the chains of a model from the last kept samples of the same chains of another one, to update it with new records. columns: the new model's
// column of each column of the forest (-1: none, an error if a tree to start from splits on it); kept_sigsqs: on the scale of y (null for classification);
// ks and concentrations: one per chain, or empty
std::vector<ChainStart> chain_starts(const ForestView& forest, const ResponseScale& scale, const double* kept_sigsqs, int num_chains, const std::vector<int>& columns,
                                     const std::vector<double>& ks, const std::vector<double>& concentrations);

// Builds a model, its chains in parallel
ModelResult build_model(const ModelSpec& spec, std::shared_ptr<const Predictors> x, std::vector<double> y, bool in_sample,
                        int num_threads, const std::function<void(const std::vector<int>&)>& between_slices);

class LeastSquares;

// Estimates the variance of responses to the same predictors, as PriorVariance::estimate does for one, but factors the predictors only once
class VarianceEstimator {
 public:
  // without: columns that are given to estimate_with
  VarianceEstimator(const PriorVariance& prior, const Columns& x, const std::vector<int>& without = {}, int num_threads = 1);
  double estimate(const std::vector<double>& y) const;
  // with these columns of x in the design too (see LeastSquares::residual_squares_with)
  double estimate_with(const Columns& x, const std::vector<int>& columns, const std::vector<double>& y) const;

 private:
  double estimate_by(const std::vector<double>& y, const std::function<double(const std::vector<double>&)>& residual_squares) const;
  PriorVariance prior_;
  std::shared_ptr<const LeastSquares> design_;  // null where the sample variance of the response is used
};

// The data of a model
struct TrainingData {
  std::shared_ptr<const Predictors> x;
  std::vector<double> y;
  PriorVariance prior_variance;
};

// Some records, or all columns of some records
std::vector<double> rows_of(const Predictors& x, const std::vector<int>& rows);
std::vector<double> rows_of(const std::vector<double>& y, const std::vector<int>& rows);

// ---------------------------------------------------------------------------------------------------------------------
// Many models

struct Build {
  ModelSpec spec;
  std::shared_ptr<const Predictors> x;
  std::vector<double> y;
  bool in_sample = false;
  std::function<void(const ModelResult&)> use;  // called with the model, on one of the threads; it is then gone
};

// Builds models of num_chains chains each; the chains of all of them share the threads. plan(b) is called on one of the threads just before
// build b starts, between_slices with the number of models that are done. Builds start in their order. Once stop is true, no more builds start, but
// those that have started are completed, so all before them are done too.
void run_builds(int num_builds, int num_chains, int num_threads, const std::string& noun, const std::function<Build(int)>& plan,
                const std::function<void(int)>& between_slices, const std::atomic<bool>* stop = nullptr);

// The seeds of build b of a run: one for its own draws (permutations, rows held out), one for its model. They come from the
// model's seed, if it has one, so the results do not depend on the number of threads.
struct BuildSeeds {
  BuildSeeds(const ModelSpec& spec, long long b);
  std::int32_t draws, model;
};
// spec with the seed of a build
ModelSpec seeded(const ModelSpec& spec, std::int32_t seed);

// The largest absolute residual of y on the scale of the transformed response, for the prior of nonparametric errors (ErrorPrior::largest_residual): of the
// regression on the predictors where the prior of sigma^2 could use one (more records than predictors), else, or if variance_only, of the mean of y
double largest_residual(const Columns& x, const std::vector<double>& y, bool impute, bool variance_only);

// What the OLS regression of y on the predictors leaves unexplained, for every record; NaN for the records it leaves out (see LeastSquares)
std::vector<double> ols_residuals(const Columns& x, const std::vector<double>& y, bool impute);

}  // namespace bart

#endif
