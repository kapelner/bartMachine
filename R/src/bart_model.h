#ifndef BARTMACHINE_MODEL_H
#define BARTMACHINE_MODEL_H

#include "bart_core.h"

#include "bart_chain.h"
#include "bart_data.h"
#include "bart_dpm.h"
#include "bart_forest.h"

#include <algorithm>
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
  // For run_chains(): ends the chain that the job runs after this iteration, with at most num_kept samples, as Chain::end_at does
  virtual void end_at(int iteration, int num_kept);
};

// Runs jobs 0, ..., num_jobs - 1, at most num_threads at a time. The threads stop together about every 0.1 seconds;
// between_slices is then called, outside of any parallel region, with the progress of every job (-1: not started), so
// that the caller can print messages and look for an interrupt (it may throw). A job that throws stops everything
// with an error naming it ("<noun> <i> of <n> failed: ..."). If several neighboring jobs make one thing, jobs_per_thing, the error
// names the thing.
void run_jobs(int num_jobs, int num_threads, const std::string& noun,
              const std::function<std::unique_ptr<Job>(int)>& make_job,
              const std::function<void(const std::vector<int>&)>& between_slices, int jobs_per_thing = 1);

// As run_jobs(), but all jobs advance together, even if there are more of them than threads: between_slices is called when they all have the same progress
// or are done, or after about 0.1 seconds, when they are on their way to the next common progress.
void run_jobs_in_step(int num_jobs, int num_threads, const std::string& noun, const std::function<std::unique_ptr<Job>(int)>& make_job,
                      const std::function<void(const std::vector<int>&)>& between_slices, int jobs_per_thing = 1);

// ---------------------------------------------------------------------------------------------------------------------
// Models

struct Augmentation;  // bart_augment.h
class Watch;          // bart_watch.h

struct ModelSpec {
  Settings settings;
  int num_chains = 1;
  int num_samples = 1000;  // kept in all the chains together
  bool has_seed = false;
  std::int32_t seed = 0;
  std::shared_ptr<const Augmentation> augmentation;  // the additions to the sampler (bart_augment.h); null: none
  std::shared_ptr<Watch> watch;  // shows the draws to other threads while build_model() makes them, of this one model only; null: nobody looks

  // every chain runs num_iterations() iterations and keeps samples_per_chain() samples (the last chain perhaps fewer)
  int samples_per_chain() const { return (num_samples - 1) / num_chains + 1; }
  int num_iterations() const { return settings.num_burn_in + settings.thin * samples_per_chain(); }
  int num_kept(int chain) const;
  // the iteration of kept sample j of a chain
  int kept_iteration(int j) const { return settings.num_burn_in + (j + 1) * settings.thin - 1; }
};

// Where the chains of a model end that is stopped early (see build_model)
struct EarlyEnd {
  std::vector<int> ends;    // the last iteration of every chain, 0 for those left out
  std::vector<int> chains;  // the others, in their order
  int num_kept = 0;         // the samples of each (the last perhaps has fewer)
  ModelSpec built;          // of the model as it will be; num_samples 0: no chain was past its burn-in
};
// iterations: how many each chain has completed (-1: not started)
EarlyEnd early_end(const ModelSpec& spec, const std::vector<int>& iterations);

// Runs the chains of a model, jobs with end_at(), and ends them early once stop (which may be null) is true. The result says which chains count: all of
// them if nobody stopped them. What a chain has beyond the iterations of result.built is to be ignored. several_forests: a chain updates several forests in turn,
// so that some of them can be past the iteration that it is in, with one more kept sample; the end is then late enough for them.
EarlyEnd run_chains(const ModelSpec& spec, int num_threads, const std::function<std::unique_ptr<Job>(int)>& make_chain,
                    const std::function<void(const std::vector<int>&)>& between_slices, const std::atomic<bool>* stop, bool several_forests = false);

// built, unless it is null, becomes what was asked for with the num_chains and num_samples that the model has
void tell_built(ModelSpec* built, const ModelSpec& asked_for, const EarlyEnd& end);

// The first rows of a column-major matrix: what a stopped chain has by iteration, without the iterations it did not do
template <class T>
void keep_rows(std::vector<T>& values, std::size_t rows, std::size_t num_columns = 1) {
  const std::size_t all = values.size() / num_columns;
  if (rows >= all) {
    return;
  }
  for (std::size_t j = 1; j < num_columns; j++) {
    std::copy_n(values.begin() + static_cast<std::ptrdiff_t>(j * all), rows, values.begin() + static_cast<std::ptrdiff_t>(j * rows));
  }
  values.resize(rows * num_columns);
}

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

// Builds a model, its chains in parallel.
// Once stop is true, the chains end early, after the same number of kept samples m each, and the last ones that are less than half as far as the furthest one are
// left out: the model is then the one that these chains give with m kept samples each. m is the smallest number that no chain is past, so those behind
// first catch up. built, if given, becomes spec with the num_chains and num_samples that the model has; num_samples is 0, and the result empty, if
// no chain was past its burn-in.
ModelResult build_model(const ModelSpec& spec, std::shared_ptr<const Predictors> x, std::vector<double> y, bool in_sample,
                        int num_threads, const std::function<void(const std::vector<int>&)>& between_slices,
                        const std::atomic<bool>* stop = nullptr, ModelSpec* built = nullptr);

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
  // residual_squares: of the transformed response; its second argument becomes the rank of the design
  double estimate_by(const std::vector<double>& y, const std::function<double(const std::vector<double>&, int&)>& residual_squares) const;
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

// Builds models that belong together, as the draws of all are combined: the same num_chains, num_samples, burn-in and thin. Their chains advance
// together, so that once stop is true all models end with the same number of samples of every chain (no chain is left out), each of them the model that a
// shorter run gives; built becomes the first one's spec with that num_samples (0: they were in their burn-in, and the results are empty). Else the
// results are those of build_model(). between_slices gets the iterations of the chains of the first model, then of the second, ...
std::vector<ModelResult> build_together(std::vector<Build> builds, int num_threads, const std::string& noun,
                                        const std::function<void(const std::vector<int>&)>& between_slices, const std::atomic<bool>* stop, ModelSpec* built);

// The seeds of build b of a run: one for its own draws (permutations, rows held out), one for its model. They come from the
// model's seed, if it has one, so the results do not depend on the number of threads.
struct BuildSeeds {
  BuildSeeds(const ModelSpec& spec, long long b);
  std::int32_t draws, model;
};
// spec with the seed of a build
ModelSpec seeded(const ModelSpec& spec, std::int32_t seed);

// The largest absolute residual of y on the scale of the transformed response, for the prior of nonparametric errors (ErrorPrior::largest_residual): of the
// regression on the predictors where the prior of sigma^2 by s_sq_y uses one, else of the mean of y
double largest_residual(const Columns& x, const std::vector<double>& y, bool impute, PriorVariance::From s_sq_y);

// What the OLS regression of y on the predictors leaves unexplained, for every record; NaN for the records it leaves out (see LeastSquares)
std::vector<double> ols_residuals(const Columns& x, const std::vector<double>& y, bool impute);

}  // namespace bart

#endif
