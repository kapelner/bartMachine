#ifndef BARTMACHINE_WATCH_H
#define BARTMACHINE_WATCH_H

#include "bart_core.h"

#include "bart_model.h"

#include <mutex>

namespace bart {

// What other threads can see of the draws of a model while build_model() makes it (R's wait = FALSE): sigma^2 and the number of leaves by iteration, and
// f(x) of the kept samples at a few training rows. It only shows: nothing of the sampler depends on it, and it draws no random numbers. The chains hand
// over what is new when they pause, about every 0.1 seconds.
class Watch {
 public:
  explicit Watch(std::vector<int> rows) : rows_(std::move(rows)) {}  // 0-based

  // For build_model()
  const std::vector<int>& rows() const { return rows_; }
  void start(const ModelSpec& spec, std::shared_ptr<const Response> y);
  void add(int c, Chain& chain);  // what chain c did since the last time; not while it runs
  // No chain runs any more. After a stop: the model that was built and its chains (empty: it has none, or the model was not stopped)
  void finish(const ModelSpec& built, const std::vector<int>& chains);

  // For any thread. The convergence of the draws after the burn-in, the same number of the first ones from every chain compared. Once the model is complete, these are the
  // draws of the finished model that R's bart_machine_convergence_diagnostics() takes, which leaves out a last chain that keeps less than half as many samples as the others.
  enum class State { known, too_few, chain_behind };  // too few draws in all chains; chain `behind` has much fewer than another
  struct Seen {
    State state = State::too_few;
    int behind = -1;
    int num_chains = 0, num_draws = 0;  // compared: draws of f(x) per chain
    int every = 1;                      // only the last of every so many draws was used, so that a look at a long run does not take long; 1 once it is complete
    Convergence f;                      // the largest R-hat and the smallest effective sizes of the rows
    bool has_sigsq = false;             // not for classification, nor if the variance depends on x
    Convergence sigsq;
    // sampling_error_of_mean() at the rows, of all num_draws draws; NaN for an ordinal response, whose levels have no variance to compare it with, for a censored one,
    // whose variance is not known, and for one chain
    double sampling_error = NaN;
    bool ordinal = false, censored = false;
  };
  // num_threads: for a complete model; while the chains run, the cores are theirs
  Seen convergence(int num_threads = 1) const;

  // Every iteration so far, from 0 (the start of the chain), the burn-in included, chain after chain (0-based)
  struct Draws {
    std::vector<int> chain, iteration, num_leaves;
    std::vector<double> sigsq;  // on the scale of the response; empty without has_sigsq
  };
  Draws draws() const;

 private:
  struct ChainDraws {
    std::vector<double> sigsqs, f;  // f: by kept sample, the rows of one after those of another, on the scale of the predictions (ordinal: the latent scale)
    std::vector<int> num_leaves;
    std::size_t clusters = 0;       // numbers of ErrorDraws::clusters that are done
  };
  const std::vector<int> rows_;
  mutable std::mutex mutex_;  // of all that follows
  ModelSpec spec_;
  std::shared_ptr<const Response> y_;
  bool has_sigsq_ = false, done_ = false;
  double var_y_ = NaN;
  std::vector<ChainDraws> chains_;
};

}  // namespace bart

#endif
