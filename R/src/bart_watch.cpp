#include "bart_core.h"
#include "bart_watch.h"

#include "bart_augment.h"
#include "bart_diagnostics.h"
#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_parallel.h"

#include <algorithm>

namespace bart {

namespace {
// Draws per chain below which R-hat is mostly noise, so that it is not shown while more are to come
const int FEWEST_WHILE_BUILDING = 20;
const int FEWEST_FOR_RHAT = 4;  // convergence()
// Draws of a quantity, of all chains, that are compared at most while the model is built: with 50 rows this takes a second or two, and 10 times as many 20 seconds
const int MOST_WHILE_BUILDING = 20000;
}  // namespace

void Watch::start(const ModelSpec& spec, std::shared_ptr<const Response> y) {
  const std::lock_guard<std::mutex> lock(mutex_);
  spec_ = spec;
  spec_.watch = nullptr;  // this object, which would then own itself
  y_ = std::move(y);
  has_sigsq_ = !spec.settings.classification && !(spec.augmentation && spec.augmentation->variance_trees > 0);
  var_y_ = sample_variance(y_->y.data(), static_cast<int>(y_->y.size()));
  done_ = false;
  chains_.assign(spec.num_chains, {});
}

void Watch::add(int c, Chain& chain) {
  std::vector<double>& sums = chain.watched();
  const std::lock_guard<std::mutex> lock(mutex_);
  ChainDraws& to = chains_[c];
  for (int t = static_cast<int>(to.num_leaves.size()); t <= chain.iteration(); t++) {
    to.num_leaves.push_back(chain.num_leaves()[t]);
    if (has_sigsq_) {
      to.sigsqs.push_back(y_->sigsq_to_response(chain.sigsqs()[t]));
    }
  }
  // f(x) as augmented_posterior() and predict() make it from the sum of the trees
  const std::size_t num_rows = rows_.size();
  const Augmentation* a = spec_.augmentation.get();
  const ChainExtension* extension = chain.extension();
  for (std::size_t k = 0; k < sums.size(); k += num_rows) {
    double* f = sums.data() + k;
    if (extension != nullptr) {
      const std::size_t sample = to.f.size() / num_rows, n = static_cast<std::size_t>(chain.n());
      const double* draws = extension->kept_draws().data() + sample * a->draws_per_sample();
      const ErrorDraws* errors = extension->error_draws();
      const double error_mean = errors != nullptr ? errors->mean_of(sample, to.clusters) : 0;
      for (std::size_t r = 0; r < num_rows; r++) {
        const std::size_t i = static_cast<std::size_t>(rows_[r]);
        for (int j = 0; j < a->num_linear; j++) {
          f[r] += a->linear_x[static_cast<std::size_t>(j) * n + i] * draws[j];
        }
        if (a->num_groups > 0) {
          f[r] += draws[a->num_linear + a->group[i]];
        }
        f[r] += error_mean;
        if (a->num_levels > 0 && a->ordinal_link == 1) {
          f[r] = -f[r];
        }
      }
    }
    if (!y_->scale.classification) {
      for (std::size_t r = 0; r < num_rows; r++) {
        f[r] = y_->scale.to_response(f[r]);
      }
    } else if (a == nullptr || a->num_levels == 0) {
      kernels().normal_cdfs(f, f, static_cast<int>(num_rows));
    }
    to.f.insert(to.f.end(), f, f + num_rows);
  }
  sums.clear();
}

void Watch::finish(const ModelSpec& built, const std::vector<int>& chains) {
  const std::lock_guard<std::mutex> lock(mutex_);
  done_ = true;
  if (chains.empty()) {
    return;
  }
  spec_.num_chains = built.num_chains;
  spec_.num_samples = built.num_samples;
  std::vector<ChainDraws> kept;
  for (int c : chains) {
    kept.push_back(std::move(chains_[c]));
    ChainDraws& d = kept.back();
    const std::size_t iterations = static_cast<std::size_t>(spec_.num_iterations()) + 1;
    d.sigsqs.resize(std::min(d.sigsqs.size(), iterations));
    d.num_leaves.resize(std::min(d.num_leaves.size(), iterations));
    d.f.resize(std::min(d.f.size(), static_cast<std::size_t>(spec_.num_kept(static_cast<int>(kept.size()) - 1)) * rows_.size()));
  }
  chains_ = std::move(kept);
}

Watch::Seen Watch::convergence(int num_threads) const {
  Seen out;
  std::vector<std::vector<double>> f;  // by row
  std::vector<double> sigsqs;
  int f_per_chain = 0, sigsqs_per_chain = 0;
  bool probabilities = false;
  {
    const std::lock_guard<std::mutex> lock(mutex_);
    if (chains_.empty() || rows_.empty()) {
      return out;
    }
    out.has_sigsq = has_sigsq_;
    out.ordinal = spec_.augmentation && spec_.augmentation->num_levels > 0;
    out.censored = spec_.augmentation && !spec_.augmentation->upper.empty();
    probabilities = y_->scale.classification && !out.ordinal;
    if (!done_) {
      num_threads = 1;
    }
    // the chains and the draws of each that the finished model is judged by (R: kept_draws_chain_layout())
    int most = spec_.samples_per_chain(), num_chains = 0;
    while (num_chains < spec_.num_chains && spec_.num_kept(num_chains) > 0) {
      num_chains++;
    }
    const int last = spec_.num_kept(num_chains - 1);
    if (last < most) {
      if (2LL * last >= most) {
        most = last;
      } else {
        num_chains--;
      }
    }
    out.num_chains = num_chains;
    int fewest = most, furthest = 0, behind = 0;
    for (int c = 0; c < num_chains; c++) {
      const int done = static_cast<int>(std::min(static_cast<std::size_t>(most), chains_[c].f.size() / rows_.size()));
      if (done < fewest) {
        fewest = done;
        behind = c;
      }
      furthest = std::max(furthest, done);
    }
    out.num_draws = fewest;
    const int enough = done_ ? FEWEST_FOR_RHAT : FEWEST_WHILE_BUILDING;
    if (furthest < enough) {
      return out;
    }
    if (fewest < enough || 2LL * fewest < furthest) {
      out.state = State::chain_behind;
      out.behind = behind;
      return out;
    }
    out.state = State::known;
    if (!done_) {
      out.every = std::max(1, static_cast<int>((static_cast<long long>(fewest) * num_chains - 1) / MOST_WHILE_BUILDING + 1));
    }
    f_per_chain = fewest / out.every;
    if (!out.ordinal && !out.censored) {  // sums, which are fast enough for all draws
      std::vector<const double*> draws;
      for (int c = 0; c < num_chains; c++) {
        draws.push_back(chains_[c].f.data());
      }
      out.sampling_error = sampling_error_of_mean(draws, fewest, static_cast<int>(rows_.size()), var_y_);
    }
    f.resize(rows_.size());
    for (std::size_t r = 0; r < rows_.size(); r++) {
      for (int c = 0; c < num_chains; c++) {
        for (int s = out.every - 1; s < fewest; s += out.every) {
          f[r].push_back(chains_[c].f[static_cast<std::size_t>(s) * rows_.size() + r]);
        }
      }
    }
    if (has_sigsq_) {  // in the finished model every chain has all of them, also one that keeps fewer trees
      const int chains = done_ ? spec_.num_chains : num_chains;
      sigsqs_per_chain = done_ ? spec_.samples_per_chain() : f_per_chain;
      for (int c = 0; c < chains; c++) {
        for (int s = 0; s < sigsqs_per_chain; s++) {
          sigsqs.push_back(chains_[c].sigsqs.at(spec_.kept_iteration((s + 1) * out.every - 1)));
        }
      }
    }
  }
  // the slow part, while the chains can go on
  std::vector<Convergence> by_row(f.size());
  parallel_blocks(static_cast<int>(f.size()), num_threads, [&]() {
    return [&](int r) {
      if (probabilities) {
        std::transform(f[r].begin(), f[r].end(), f[r].begin(), probit_scale);
      }
      by_row[r] = bart::convergence(f[r].data(), f_per_chain, out.num_chains);
    };
  });
  for (const Convergence& one : by_row) {
    // NaN (draws that do not vary) counts only if all are, as in the summary of a finished model
    out.f.rhat = std::fmax(out.f.rhat, one.rhat);
    out.f.ess_bulk = std::fmin(out.f.ess_bulk, one.ess_bulk);
    out.f.ess_tail = std::fmin(out.f.ess_tail, one.ess_tail);
  }
  if (out.has_sigsq) {
    out.sigsq = bart::convergence(sigsqs.data(), sigsqs_per_chain, static_cast<int>(sigsqs.size()) / sigsqs_per_chain);
  }
  return out;
}

Watch::Draws Watch::draws() const {
  const std::lock_guard<std::mutex> lock(mutex_);
  Draws out;
  for (std::size_t c = 0; c < chains_.size(); c++) {
    const ChainDraws& d = chains_[c];
    out.sigsq.insert(out.sigsq.end(), d.sigsqs.begin(), d.sigsqs.end());
    out.num_leaves.insert(out.num_leaves.end(), d.num_leaves.begin(), d.num_leaves.end());
    for (std::size_t t = 0; t < d.num_leaves.size(); t++) {
      out.chain.push_back(static_cast<int>(c));
      out.iteration.push_back(static_cast<int>(t));
    }
  }
  return out;
}

}  // namespace bart
