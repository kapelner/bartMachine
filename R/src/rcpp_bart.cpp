#include "bart_core.h"

#include "bart_augment.h"
#include "bart_background.h"
#include "bart_checks.h"
#include "bart_quantile.h"
#include "bart_diagnostics.h"
#include "bart_gpu.h"
#include "bart_held_out.h"
#include "bart_heteroskedasticity.h"
#include "bart_independence.h"
#include "bart_kernels.h"
#include "bart_least_squares.h"
#include "bart_math.h"
#include "bart_model.h"
#include "bart_multiclass.h"
#include "bart_ordinal.h"
#include "bart_model_file.h"
#include "bart_options.h"
#include "bart_parallel.h"
#include "bart_preprocess.h"
#include "bart_refits.h"
#include "bart_rng.h"
#include "bart_soft.h"
#include "bart_summaries.h"
#include "bart_watch.h"
#include "bart_wrappers.h"

#include <algorithm>
#include <chrono>
#include <cstdio>
#include <map>
#include <memory>
#include <numeric>

#include <Rcpp.h>

// The thin layer between R and the engine: it converts types and nothing else. No function here calls R inside a parallel
// region: run_jobs (bart_jobs.cpp) looks for an interrupt and prints between its slices of work.

namespace {

std::vector<double> to_vector(const Rcpp::NumericVector& x) { return std::vector<double>(x.begin(), x.end()); }

std::shared_ptr<const bart::Predictors> predictors(const Rcpp::NumericMatrix& x, int num_cores) {
  return std::make_shared<const bart::Predictors>(std::vector<double>(x.begin(), x.end()), x.nrow(), x.ncol(), num_cores);
}

// A setting that may be absent or NULL
Rcpp::RObject optional_setting(const Rcpp::List& s, const char* name) {
  return s.containsElementNamed(name) ? Rcpp::RObject(s[name]) : Rcpp::RObject(R_NilValue);
}

bart::ModelSpec model_spec(const Rcpp::List& s) {
  bart::ModelSpec spec;
  bart::Settings& b = spec.settings;
  b.classification = Rcpp::as<bool>(s["classification"]);
  b.num_trees = Rcpp::as<int>(s["num_trees"]);
  b.num_burn_in = Rcpp::as<int>(s["num_burn_in"]);
  b.thin = Rcpp::as<int>(s["thin"]);
  b.num_cuts = Rcpp::as<int>(s["num_cuts"]);
  b.alpha = Rcpp::as<double>(s["alpha"]);
  b.beta = Rcpp::as<double>(s["beta"]);
  b.k = Rcpp::as<double>(s["k"]);
  b.nu = Rcpp::as<double>(s["nu"]);
  b.chisq_quantile = Rcpp::as<double>(s["chisq_quantile"]);
  b.sample_var_y = Rcpp::as<double>(s["sample_var_y"]);
  b.prob_grow = Rcpp::as<double>(s["prob_grow"]);
  b.prob_prune = Rcpp::as<double>(s["prob_prune"]);
  const Rcpp::RObject change_any_node = optional_setting(s, "change_any_node");
  b.change_any_node = !change_any_node.isNULL() && Rcpp::as<bool>(change_any_node);
  const Rcpp::RObject num_warm_start = optional_setting(s, "num_warm_start");
  b.num_warm_start = num_warm_start.isNULL() ? 0 : Rcpp::as<int>(num_warm_start);
  const Rcpp::RObject sparse = optional_setting(s, "sparse");
  b.sparse = !sparse.isNULL() && Rcpp::as<bool>(sparse);
  const Rcpp::RObject fixed_split_probs = optional_setting(s, "fixed_split_probs");  // experimental
  if (!fixed_split_probs.isNULL()) {
    b.fixed_split_probs = Rcpp::as<std::vector<double>>(fixed_split_probs);
  }
  const Rcpp::RObject keep_leaf_y_avg = optional_setting(s, "keep_leaf_y_avg");
  b.keep_leaf_y_avg = !keep_leaf_y_avg.isNULL() && Rcpp::as<bool>(keep_leaf_y_avg);
  const Rcpp::RObject sample_k = optional_setting(s, "sample_k");
  b.sample_k = !sample_k.isNULL() && Rcpp::as<bool>(sample_k);
  if (b.sample_k) {
    const Rcpp::RObject shape = optional_setting(s, "leaf_var_shape"), rate = optional_setting(s, "leaf_var_rate");  // for experiments, not set by R
    b.leaf_var_shape = shape.isNULL() ? b.leaf_var_shape : Rcpp::as<double>(shape);
    b.leaf_var_rate = rate.isNULL() ? b.leaf_var_rate : Rcpp::as<double>(rate);
  }
  const Rcpp::RObject log_variance = optional_setting(s, "log_variance_leaves");  // for checks of the sampler, not set by R
  if (!log_variance.isNULL() && Rcpp::as<bool>(log_variance)) {
    b.log_variance_leaves = true;
    b.variance_leaf_shape = Rcpp::as<double>(s["variance_leaf_shape"]);
    b.variance_leaf_rate = Rcpp::as<double>(s["variance_leaf_rate"]);
  }
  b.dispersed_starts = Rcpp::as<bool>(s["dispersed_starts"]);
  b.cache_splits = Rcpp::as<bool>(s["mem_cache_for_speed"]);
  const Rcpp::RObject prior = optional_setting(s, "cov_split_prior");
  if (!prior.isNULL()) {
    b.cov_split_prior = Rcpp::as<std::vector<double>>(prior);
  }
  const Rcpp::RObject groups = optional_setting(s, "interaction_groups");
  if (!groups.isNULL()) {
    b.interaction_groups = Rcpp::as<std::vector<std::vector<int>>>(groups);
  }
  spec.num_chains = Rcpp::as<int>(s["num_chains"]);
  spec.num_samples = Rcpp::as<int>(s["num_samples"]);
  const Rcpp::RObject seed = optional_setting(s, "seed");
  if (!seed.isNULL()) {
    spec.has_seed = true;
    spec.seed = Rcpp::as<int>(seed);
  }
  return spec;
}

// The unpacked trees of the last models that were predicted with, so that calls one after the other unpack them once. Only R's thread comes here, and never from a parallel region.
//   Never stale: the key is the raw vector itself, not its content or the model's id. R_PreserveObject() keeps it alive while it is here, so no other vector can get its address, and
// MARK_NOT_MUTABLE() makes R copy it before any change, so a changed model has another vector. A copied model shares the vector and rightly finds its trees; one read from a file or sent to
// a worker has another vector.
//   Never freed in use: a prediction holds the trees by its own shared pointer, also when an interrupt ends it or other trees take their place here. Trees come here once they are complete.
//   The memory: MAX_UNPACKED_BYTES for all, the packed trees included; the trees used longest ago go first, and trees that need more alone are not kept. Nothing of it is in the model.
class UnpackedTrees {
 public:
  using Trees = std::shared_ptr<const bart::ForestArrays>;

  Trees get(const Rcpp::RawVector& bytes, int num_samples, int num_trees, int p) {
    const SEXP key = bytes;
    const auto is_it = [&](const Kept& k) { return k.key == key && k.num_samples == num_samples && k.num_trees == num_trees && k.p == p; };
    const auto found = std::find_if(kept_.begin(), kept_.end(), is_it);
    if (found != kept_.end()) {
      std::rotate(found, found + 1, kept_.end());  // the last is the one used last
      return kept_.back().trees;
    }
    const std::size_t packed = static_cast<std::size_t>(bytes.size());
    auto trees = std::make_shared<const bart::ForestArrays>(bart::decode_forest(bytes.begin(), packed, num_samples, num_trees, p));
    const std::size_t size = packed + trees->tree_start.capacity() * sizeof(int) + trees->split_attribute.capacity() * sizeof(int) +
                             trees->value.capacity() * sizeof(double) + trees->left_child.capacity() * sizeof(int) + trees->missing_right.capacity();
    if (size <= MAX_UNPACKED_BYTES) {
      while (total_ + size > MAX_UNPACKED_BYTES) {
        drop_first();
      }
      kept_.reserve(kept_.size() + 1);  // so that nothing below can throw
      R_PreserveObject(key);
      MARK_NOT_MUTABLE(key);
      kept_.push_back({key, num_samples, num_trees, p, size, trees});
      total_ += size;
    }
    return trees;
  }
  void clear() {
    while (!kept_.empty()) {
      drop_first();
    }
  }
  std::size_t count() const { return kept_.size(); }
  std::size_t total() const { return total_; }

 private:
  static constexpr std::size_t MAX_UNPACKED_BYTES = std::size_t{1} << 26;  // 64 MB: about 11 models of 50 trees and 1,000 draws
  struct Kept {
    SEXP key;
    int num_samples, num_trees, p;
    std::size_t size;
    Trees trees;
  };
  void drop_first() {
    R_ReleaseObject(kept_.front().key);
    total_ -= kept_.front().size;
    kept_.erase(kept_.begin());
  }
  std::vector<Kept> kept_;
  std::size_t total_ = 0;
};
UnpackedTrees unpacked_trees;

// The forest of a model. Models built since 2.3.0 keep their trees as the bytes of the model file ("bytes", decoded here); those
// built by 2.0 to 2.2 and imported ones keep the arrays, which are read where R holds them.
struct RForest {
  explicit RForest(const Rcpp::List& f) : num_trees(Rcpp::as<int>(f["num_trees"])), p(Rcpp::as<int>(f["p"])) {
    if (num_trees < 1 || p < 1) {
      Rcpp::stop("the trees of this model are damaged");
    }
    if (f.containsElementNamed("bytes")) {
      const Rcpp::RawVector bytes = f["bytes"];
      owned_ = unpacked_trees.get(bytes, Rcpp::as<int>(f["num_samples"]), num_trees, p);
      tree_start = owned_->tree_start.data();
      split_attribute = owned_->split_attribute.data();
      value = owned_->value.data();
      left_child = owned_->left_child.data();
      missing_right = owned_->missing_right.data();
      length_tree_start = owned_->tree_start.size();
      num_nodes = owned_->value.size();
      return;
    }
    r_tree_start_ = f["tree_start"];
    r_split_attribute_ = f["split_attribute"];
    r_left_child_ = f["left_child"];
    r_value_ = f["value"];
    r_missing_right_ = f["missing_right"];
    const R_xlen_t n = r_split_attribute_.size();
    if (r_tree_start_.size() < 1 || r_left_child_.size() != n || r_value_.size() != n || r_missing_right_.size() != n) {
      Rcpp::stop("the trees of this model are damaged");
    }
    tree_start = r_tree_start_.begin();
    split_attribute = r_split_attribute_.begin();
    value = r_value_.begin();
    left_child = r_left_child_.begin();
    missing_right = r_missing_right_.begin();
    length_tree_start = static_cast<std::size_t>(r_tree_start_.size());
    num_nodes = static_cast<std::size_t>(n);
    view().validate(num_nodes, length_tree_start);
  }
  RForest(const RForest&) = delete;
  RForest& operator=(const RForest&) = delete;
  RForest(RForest&&) = default;  // the buffers of the vectors move with them, so the pointers stay valid
  bart::ForestView view() const {
    return {static_cast<int>((length_tree_start - 1) / static_cast<std::size_t>(num_trees)), num_trees, p, tree_start, split_attribute, value,
            left_child, missing_right};
  }
  int num_trees, p;
  const int* tree_start = nullptr;
  const int* split_attribute = nullptr;
  const double* value = nullptr;
  const int* left_child = nullptr;
  const unsigned char* missing_right = nullptr;
  std::size_t length_tree_start = 0, num_nodes = 0;

 private:
  UnpackedTrees::Trees owned_;
  Rcpp::IntegerVector r_tree_start_, r_split_attribute_, r_left_child_;
  Rcpp::NumericVector r_value_;
  Rcpp::RawVector r_missing_right_;
};

bart::ResponseScale response_scale(const Rcpp::List& f) {
  bart::ResponseScale scale;
  scale.classification = Rcpp::as<bool>(f["classification"]);
  scale.y_min = Rcpp::as<double>(f["y_min"]);
  scale.y_max = Rcpp::as<double>(f["y_max"]);
  return scale;
}

void check_columns(const RForest& forest, const Rcpp::NumericMatrix& x) {
  if (x.ncol() != forest.p) {
    Rcpp::stop("the data have %d columns but the model was built on %d", x.ncol(), forest.p);
  }
}

// The posterior draws R computed at the rows of x. With them an interval function needs only the settings of the forest, not its trees.
Rcpp::NumericMatrix draws_at(const Rcpp::RObject& draws, const Rcpp::List& forest, const Rcpp::NumericMatrix& x) {
  const Rcpp::NumericMatrix d = Rcpp::as<Rcpp::NumericMatrix>(draws);
  const int p = Rcpp::as<int>(forest["p"]);
  if (x.ncol() != p) {
    Rcpp::stop("the data have %d columns but the model was built on %d", x.ncol(), p);
  }
  if (d.nrow() != x.nrow() || d.ncol() < 1) {
    Rcpp::stop("there must be one row of posterior draws per row of the data");
  }
  return d;
}

// s_sq_y as R names its values
bart::PriorVariance::From s_sq_y_of(const std::string& name) {
  return name == "var" ? bart::PriorVariance::From::variance : name == "mse_df" ? bart::PriorVariance::From::ols_df : bart::PriorVariance::From::ols;
}

// prior: s_sq_y ("mse", "mse_df" or "var"), impute and sig_sq_est (NULL unless the user gave it), as build_bart_machine takes them
bart::PriorVariance prior_variance(const Rcpp::List& prior) {
  bart::PriorVariance out;
  out.from = out.s_sq_y = s_sq_y_of(Rcpp::as<std::string>(prior["s_sq_y"]));
  const Rcpp::RObject given = optional_setting(prior, "sig_sq_est");
  if (!given.isNULL()) {
    out.from = bart::PriorVariance::From::given;
    out.given = Rcpp::as<double>(given);
  }
  out.impute = Rcpp::as<bool>(prior["impute"]);
  return out;
}

bart::TrainingData training_data(const Rcpp::NumericMatrix& x, const Rcpp::NumericVector& y, const Rcpp::List& prior, int num_cores) {
  bart::TrainingData data;
  data.x = predictors(x, num_cores);
  data.y = to_vector(y);
  data.prior_variance = prior_variance(prior);
  return data;
}

// Looks for an interrupt and, if verbose, prints a dot for every model that is done, 50 to a line
bart::Progress dots(bool verbose) {
  return [verbose, printed = 0](int num_done) mutable {
    Rcpp::checkUserInterrupt();
    for (; verbose && printed < num_done; printed++) {
      Rcpp::Rcout << (printed > 0 && printed % 50 == 0 ? "\n." : ".");
    }
  };
}

std::int32_t seed_or_fresh(const Rcpp::RObject& seed) { return seed.isNULL() ? bart::fresh_seed() : Rcpp::as<int>(seed); }

Rcpp::NumericMatrix matrix(const std::vector<double>& x, int rows, int cols) { return Rcpp::NumericMatrix(rows, cols, x.begin()); }

// Text between R and C++ is UTF-8 whatever the session's encoding
std::string utf8(SEXP s) { return Rf_translateCharUTF8(s); }
std::vector<std::string> utf8(const Rcpp::CharacterVector& x) {
  std::vector<std::string> out;
  for (R_xlen_t i = 0; i < x.size(); i++) {
    out.push_back(utf8(STRING_ELT(x, i)));
  }
  return out;
}
Rcpp::CharacterVector to_r(const std::vector<std::string>& x) {
  Rcpp::CharacterVector out(x.size());
  for (std::size_t i = 0; i < x.size(); i++) {
    SET_STRING_ELT(out, i, Rf_mkCharCE(x[i].c_str(), CE_UTF8));
  }
  return out;
}

// A model as the list "fit" of a bartMachine object
Rcpp::List to_r(const bart::ModelSpec& spec, int p, const bart::ModelResult& r) {
  const int num_samples = static_cast<int>((r.forest.tree_start.size() - 1) / static_cast<std::size_t>(spec.settings.num_trees));
  const std::vector<unsigned char> bytes = bart::encode_forest({num_samples, spec.settings.num_trees, p, r.forest.tree_start.data(),
                                                                r.forest.split_attribute.data(), r.forest.value.data(), r.forest.left_child.data(),
                                                                r.forest.missing_right.data()});
  Rcpp::NumericMatrix sigsqs(spec.num_iterations() + 1, spec.num_chains, r.sigsqs.begin());
  Rcpp::IntegerMatrix num_leaves(spec.num_iterations() + 1, spec.num_chains, r.num_leaves.begin());
  Rcpp::RawVector mh_record(r.mh_record.begin(), r.mh_record.end());
  mh_record.attr("dim") = Rcpp::IntegerVector::create(spec.num_iterations() + 1, spec.settings.num_trees, spec.num_chains);
  Rcpp::List out = Rcpp::List::create(
      Rcpp::Named("forest") = Rcpp::List::create(
          Rcpp::Named("num_trees") = spec.settings.num_trees, Rcpp::Named("p") = p,
          Rcpp::Named("classification") = spec.settings.classification, Rcpp::Named("y_min") = r.scale.y_min,
          Rcpp::Named("y_max") = r.scale.y_max, Rcpp::Named("num_samples") = num_samples,
          Rcpp::Named("bytes") = Rcpp::RawVector(bytes.begin(), bytes.end())),
      Rcpp::Named("sigsqs") = sigsqs, Rcpp::Named("kept_sigsqs") = r.kept_sigsqs, Rcpp::Named("num_leaves") = num_leaves,
      Rcpp::Named("mh_record") = mh_record,
      Rcpp::Named("in_sample_mean") = r.in_sample_mean);
  if (!r.ks.empty()) {
    out["ks"] = Rcpp::NumericMatrix(spec.num_iterations() + 1, spec.num_chains, r.ks.begin());
  }
  if (!r.forest.leaf_y_avg.empty()) {  // keep_leaf_y_avg
    Rcpp::List forest = out["forest"];
    forest["leaf_y_avg"] = r.forest.leaf_y_avg;
    out["forest"] = forest;
  }
  if (!r.split_probs.empty()) {
    out["split_probs"] = r.split_probs;
    out["split_concentrations"] = Rcpp::NumericMatrix(spec.num_iterations() + 1, spec.num_chains, r.concentrations.begin());
  }
  return out;
}

// The options as R's functions give them (the names of build_bart_machine), without the prior variance
bart::Options read_options(const Rcpp::List& options) {
  bart::Options o;
  o.num_trees = Rcpp::as<int>(options["num_trees"]);
  o.num_burn_in = Rcpp::as<int>(options["num_burn_in"]);
  o.alpha = Rcpp::as<double>(options["alpha"]);
  o.beta = Rcpp::as<double>(options["beta"]);
  o.k = Rcpp::as<double>(options["k"]);
  o.q = Rcpp::as<double>(options["q"]);
  o.nu = Rcpp::as<double>(options["nu"]);
  o.step_weights = Rcpp::as<std::vector<double>>(options["mh_prob_steps"]);
  const auto given = [&](const char* name) { return !optional_setting(options, name).isNULL(); };
  if (given("num_iterations_after_burn_in")) {  // else the engine's default, which depends on the model
    o.num_samples = Rcpp::as<int>(options["num_iterations_after_burn_in"]);
  }
  if (given("cov_prior_vec")) {
    o.predictor_weights = Rcpp::as<std::vector<double>>(options["cov_prior_vec"]);
  }
  if (given("interaction_constraints")) {
    o.interaction_constraints = Rcpp::as<std::vector<std::vector<int>>>(options["interaction_constraints"]);
  }
  if (given("num_chains")) {
    o.num_chains = Rcpp::as<int>(options["num_chains"]);
  }
  o.thin = Rcpp::as<int>(options["thin"]);
  if (given("num_cuts")) {
    o.num_cuts = Rcpp::as<int>(options["num_cuts"]);
  }
  o.dispersed_starts = Rcpp::as<bool>(options["dispersed_starts"]);
  o.change_any_node = Rcpp::as<bool>(options["change_any_node"]);
  o.num_warm_start = given("num_warm_start") ? Rcpp::as<int>(options["num_warm_start"]) : 0;
  if (given("keep_leaf_y_avg")) {
    o.keep_leaf_y_avg = Rcpp::as<bool>(options["keep_leaf_y_avg"]);
  }
  if (given("sparse")) {  // else the engine's default
    o.sparse = Rcpp::as<bool>(options["sparse"]) ? 1 : 0;
  }
  if (given("sample_k")) {  // else the engine's default: for binary classification only
    o.sample_k = Rcpp::as<bool>(options["sample_k"]) ? 1 : 0;
  }
  o.cache_splits = Rcpp::as<bool>(options["mem_cache_for_speed"]);
  if (given("seed")) {
    o.has_seed = true;
    o.seed = Rcpp::as<int>(options["seed"]);
  }
  return o;
}

// A data frame as the engine's columns. columns: a list per column with name, values (double, integer or logical; a factor's codes)
// and levels (NULL unless it is a factor). The values stay R's.
std::vector<bart::DataColumn> data_columns(const Rcpp::List& columns, int n) {
  std::vector<bart::DataColumn> data;
  for (R_xlen_t j = 0; j < columns.size(); j++) {
    const Rcpp::List column = columns[j];
    const SEXP values = column["values"];
    if (Rf_xlength(values) != n) {
      Rcpp::stop("a column of the data has the wrong length");
    }
    bart::DataColumn c;
    c.name = utf8(STRING_ELT(column["name"], 0));
    if (TYPEOF(values) == REALSXP) {
      c.numbers = REAL(values);
    } else if (TYPEOF(values) == INTSXP || TYPEOF(values) == LGLSXP) {
      c.integers = TYPEOF(values) == INTSXP ? INTEGER(values) : LOGICAL(values);
    } else {
      Rcpp::stop("the column \"" + c.name + "\" is neither numeric nor a factor");
    }
    const Rcpp::RObject levels = column["levels"];
    if (!levels.isNULL()) {
      const Rcpp::CharacterVector names(levels);
      c.is_factor = true;
      c.levels = utf8(names);
      for (R_xlen_t l = 0; l < names.size(); l++) {
        if (STRING_ELT(names, l) == NA_STRING) {
          c.missing_level = static_cast<int>(l) + 1;
        }
      }
    }
    data.push_back(c);
  }
  return data;
}

// The same with copies of the values, for a thread that may outlive R's
struct HeldColumns {
  HeldColumns(const Rcpp::List& columns, int n) : data(data_columns(columns, n)), numbers(data.size()), integers(data.size()) {
    for (std::size_t j = 0; j < data.size(); j++) {
      if (data[j].numbers != nullptr) {
        numbers[j].assign(data[j].numbers, data[j].numbers + n);
        data[j].numbers = numbers[j].data();
      } else {
        integers[j].assign(data[j].integers, data[j].integers + n);
        data[j].integers = integers[j].data();
      }
    }
  }
  HeldColumns(const HeldColumns&) = delete;
  HeldColumns& operator=(const HeldColumns&) = delete;
  std::vector<bart::DataColumn> data;

 private:
  std::vector<std::vector<double>> numbers;
  std::vector<std::vector<int>> integers;
};

// A fit that runs in the background (start_background(), at the end of this file), other than those of bart_background_start_cpp
struct BackgroundFit {
  // on a thread of its own, without R. Sets built (spec, unless told otherwise) if the fit was stopped, or throws NothingBuilt
  std::function<void(const std::atomic<bool>& stop, const bart::Background::Report& report, bart::ModelSpec& built)> work;
  std::function<Rcpp::RObject(const bart::ModelSpec& built)> to_r;  // the result, on R's thread once the work is done
  std::vector<int> num_iterations;                                  // of every model whose chains the progress has one after the other
  // It cross-validates first: the progress then starts with the parts per million of this that are done, and the iterations and draws of the model after it,
  // which can depend on the setting chosen
  bool cross_validates = false;
};
// Its identifier, and the chains and draws that it was asked for
Rcpp::List start_background(const bart::ModelSpec& spec, BackgroundFit fit);

// The chains and draws that the options of a wrapper ask for
bart::ModelSpec spec_of_wrapper(const bart::Options& o, int num_cores) {
  bart::ModelSpec spec;
  spec.settings.num_burn_in = o.num_burn_in;
  spec.settings.thin = o.thin;
  spec.num_samples = bart::num_samples_of(o, false);
  spec.num_chains = o.num_chains > 0 ? o.num_chains : std::max(1, num_cores);
  return spec;
}

}  // namespace

// Runs when R loads the package. Ctrl+C stops everything that the engine does: it calls the check about every 0.1 seconds, on R's
// thread and outside of parallel regions. R_forceSymbols: .Call() takes the registered routines only as objects, not by name, as
// R CMD check asks for
// [[Rcpp::init]]
void set_interrupt_check(DllInfo* dll) {
  R_forceSymbols(dll, TRUE);
  bart::interrupt_check = [] { Rcpp::checkUserInterrupt(); };
}

// [[Rcpp::export]]
Rcpp::List bart_build_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, int num_cores,
                          bool in_sample, bool verbose) {
  const bart::ModelSpec spec = model_spec(settings);
  std::vector<int> reported(spec.num_chains, 0);
  const auto between_slices = [&](const std::vector<int>& progress) {
    Rcpp::checkUserInterrupt();
    if (!verbose) {
      return;
    }
    for (int c = 0; c < spec.num_chains; c++) {
      while (progress[c] >= reported[c] + 100) {
        reported[c] += 100;
        Rcpp::Rcout << "Iteration " << reported[c] << "/" << spec.num_iterations();
        if (spec.num_chains > 1) {
          Rcpp::Rcout << "  chain: " << c + 1;
        }
        Rcpp::Rcout << "\n";
      }
    }
  };
  const bart::ModelResult r = bart::build_model(spec, std::make_shared<const bart::Predictors>(bart::Predictors::without_values(x.begin(), x.nrow(), x.ncol(), num_cores)), to_vector(y), in_sample, num_cores, between_slices);

  return to_r(spec, x.ncol(), r);
}

// How many models' unpacked trees are kept, and their memory; clear: after forgetting them
// [[Rcpp::export]]
Rcpp::NumericVector bart_unpacked_trees_cpp(bool clear) {
  if (clear) {
    unpacked_trees.clear();
  }
  return Rcpp::NumericVector::create(Rcpp::Named("models") = static_cast<double>(unpacked_trees.count()),
                                     Rcpp::Named("bytes") = static_cast<double>(unpacked_trees.total()));
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_posterior_cpp(Rcpp::List forest, Rcpp::NumericMatrix x, int num_cores) {
  const RForest f(forest);
  check_columns(f, x);
  Rcpp::NumericMatrix draws(Rcpp::no_init(x.nrow(), f.view().num_samples));
  bart::predict(f.view(), response_scale(forest), x.begin(), x.nrow(), num_cores, draws.begin(), nullptr);
  return draws;
}

// [[Rcpp::export]]
Rcpp::NumericVector bart_posterior_mean_cpp(Rcpp::List forest, Rcpp::NumericMatrix x, int num_cores) {
  const RForest f(forest);
  check_columns(f, x);
  Rcpp::NumericVector mean(x.nrow());
  bart::predict(f.view(), response_scale(forest), x.begin(), x.nrow(), num_cores, nullptr, mean.begin());
  return mean;
}

// [[Rcpp::export]]
Rcpp::NumericVector bart_average_prediction_cpp(Rcpp::List forests, Rcpp::NumericMatrix x, int num_cores) {
  std::vector<RForest> held;
  std::vector<bart::ForestView> views;
  std::vector<bart::ResponseScale> scales;
  held.reserve(forests.size());
  for (R_xlen_t m = 0; m < forests.size(); m++) {
    const Rcpp::List forest = forests[m];
    held.emplace_back(forest);
    check_columns(held.back(), x);
    views.push_back(held.back().view());
    scales.push_back(response_scale(forest));
  }
  return Rcpp::wrap(bart::average_prediction(views, scales, x.begin(), x.nrow(), num_cores));
}

// The mean of every row, adding its draws in order (as bart_posterior_mean_cpp does, so that the two agree exactly)
// [[Rcpp::export]]
Rcpp::NumericVector bart_draws_mean_cpp(Rcpp::NumericMatrix draws) {
  Rcpp::NumericVector mean(draws.nrow());
  for (int g = 0; g < draws.ncol(); g++) {
    if (g % 64 == 0) {
      bart::check_for_interrupt();
    }
    const double* col = &draws(0, g);
    for (int i = 0; i < draws.nrow(); i++) {
      mean[i] += col[i];
    }
  }
  for (double& v : mean) {
    v /= draws.ncol();
  }
  return mean;
}

// The median or the mode of every row (summarize_posterior_via), from a matrix of posterior draws or, if draws is NULL, from the trees at the rows of x
// [[Rcpp::export]]
Rcpp::NumericVector bart_summarize_draws_cpp(Rcpp::RObject draws, Rcpp::RObject forest, Rcpp::RObject x, std::string summarize_posterior_via, int num_cores) {
  const bart::PosteriorSummary summary = bart::posterior_summary_of(summarize_posterior_via);
  if (draws.isNULL()) {
    const Rcpp::List trees(forest);
    const Rcpp::NumericMatrix at(x);
    const RForest f(trees);
    check_columns(f, at);
    Rcpp::NumericVector out(at.nrow());
    bart::summarize_draws(bart::draws_of_forest(f.view(), response_scale(trees), at.begin(), at.nrow()), at.nrow(), f.view().num_samples, summary, num_cores, out.begin());
    return out;
  }
  const Rcpp::NumericMatrix d(draws);
  Rcpp::NumericVector out(d.nrow());
  bart::summarize_draws(bart::draws_in_matrix(d.begin(), d.nrow(), d.ncol()), d.nrow(), d.ncol(), summary, num_cores, out.begin());
  return out;
}

// How many rows of a matrix of draws of E(y | x) > 0 have a mean that a few draws rule, and what the user is told of them
// [[Rcpp::export]]
int bart_unreliable_means_cpp(Rcpp::NumericMatrix draws, int num_cores) {
  return bart::count_unreliable_means(draws.begin(), draws.nrow(), draws.ncol(), num_cores);
}

// [[Rcpp::export]]
std::string bart_unreliable_means_warning_cpp(int num_unreliable, int num_rows) { return bart::unreliable_means_warning(num_unreliable, num_rows); }

// The intervals from a matrix of posterior draws or, if draws is NULL, from the trees at the rows of x without holding the draws
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_credible_intervals_cpp(Rcpp::RObject draws, Rcpp::List forest, Rcpp::NumericMatrix x, double coverage,
                                                int num_cores) {
  const int n = x.nrow();
  Rcpp::NumericMatrix intervals(n, 2);
  if (draws.isNULL()) {
    const RForest f(forest);
    check_columns(f, x);
    bart::forest_credible_intervals(f.view(), response_scale(forest), x.begin(), n, coverage, num_cores, intervals.begin());
    return intervals;
  }
  const Rcpp::NumericMatrix d = draws_at(draws, forest, x);
  bart::credible_intervals(bart::draws_in_matrix(d.begin(), n, d.ncol()), n, d.ncol(), coverage, num_cores, intervals.begin());
  return intervals;
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_prediction_intervals_cpp(Rcpp::RObject draws, Rcpp::List forest, Rcpp::NumericMatrix x,
                                                  Rcpp::NumericVector sigsqs, double coverage, int num_samples,
                                                  Rcpp::RObject seed, int num_cores) {
  const int n = x.nrow();
  Rcpp::NumericMatrix intervals(n, 2);
  if (draws.isNULL()) {
    const RForest f(forest);
    check_columns(f, x);
    if (sigsqs.size() != f.view().num_samples) {
      Rcpp::stop("there must be one sigma^2 draw per posterior draw");
    }
    bart::forest_prediction_intervals(f.view(), response_scale(forest), x.begin(), n, sigsqs.begin(), coverage, num_samples, seed_or_fresh(seed), num_cores, intervals.begin());
    return intervals;
  }
  const Rcpp::NumericMatrix d = draws_at(draws, forest, x);
  if (sigsqs.size() != d.ncol()) {
    Rcpp::stop("there must be one sigma^2 draw per posterior draw");
  }
  bart::prediction_intervals(bart::draws_in_matrix(d.begin(), n, d.ncol()), n, d.ncol(), sigsqs.begin(), coverage, num_samples, seed_or_fresh(seed), num_cores,
                             intervals.begin());
  return intervals;
}

// The average over a random share of the rows, drawn anew for every value. column and zeroed are 0-based.
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_partial_dependence_cpp(Rcpp::List forest, Rcpp::NumericMatrix x, int column, std::vector<int> zeroed,
                                                std::vector<double> values, double share_of_rows, Rcpp::RObject seed,
                                                int num_cores) {
  const RForest f(forest);
  check_columns(f, x);
  const int n = x.nrow(), m = static_cast<int>(std::nearbyint(n * share_of_rows));
  if (column < 0 || column >= f.p || m < 1) {
    Rcpp::stop("there is no such column, or no rows to average over");
  }
  std::vector<double> order(n);
  std::iota(order.begin(), order.end(), 0.0);
  bart::Rng rng(bart::derive_seed(seed_or_fresh(seed), 1LL << 41));
  std::vector<std::vector<int>> rows;
  for (std::size_t v = 0; v < values.size(); v++) {
    if (m < n) {
      rng.shuffle(order);
    }
    rows.emplace_back(order.begin(), order.begin() + m);
  }
  return matrix(bart::partial_dependence(f.view(), response_scale(forest), x.begin(), n, column, zeroed, values, rows, num_cores),
                static_cast<int>(values.size()), f.view().num_samples);
}

// [[Rcpp::export]]
Rcpp::IntegerMatrix bart_count_splits_cpp(Rcpp::List forest, bool count_trees) {
  const RForest f(forest);
  Rcpp::IntegerMatrix counts(f.view().num_samples, f.p);
  bart::count_splits(f.view(), count_trees, counts.begin());
  return counts;
}

// [[Rcpp::export]]
Rcpp::IntegerMatrix bart_count_interactions_cpp(Rcpp::List forest) {
  const RForest f(forest);
  Rcpp::IntegerMatrix counts(f.p, f.p);
  bart::count_interactions(f.view(), counts.begin());
  return counts;
}

// [[Rcpp::export]]
Rcpp::List bart_tree_shapes_cpp(Rcpp::List forest) {
  const RForest f(forest);
  Rcpp::IntegerMatrix depths(f.view().num_samples, f.num_trees), num_nodes(f.view().num_samples, f.num_trees);
  bart::tree_shapes(f.view(), depths.begin(), num_nodes.begin());
  return Rcpp::List::create(Rcpp::Named("depths") = depths, Rcpp::Named("num_nodes") = num_nodes);
}

// The leaf (0-based position counted from the root) that every row of x reaches in the trees of kept sample g (0-based)
// [[Rcpp::export]]
Rcpp::IntegerMatrix bart_find_leaves_cpp(Rcpp::List forest, Rcpp::NumericMatrix x, int g) {
  const RForest f(forest);
  check_columns(f, x);
  if (g < 0 || g >= f.view().num_samples) {
    Rcpp::stop("there is no such sample");
  }
  Rcpp::IntegerMatrix leaves(x.nrow(), f.num_trees);
  for (int m = 0; m < f.num_trees; m++) {
    bart::check_for_interrupt();
    bart::find_leaves(f.view(), g * f.num_trees + m, x.begin(), x.nrow(), &leaves(0, m));
  }
  return leaves;
}

// For each row of x_star, kept sample, tree and training record: are the two in the same leaf?
// [[Rcpp::export]]
Rcpp::LogicalVector bart_same_leaf_cpp(Rcpp::List forest, Rcpp::NumericMatrix x, Rcpp::NumericMatrix x_star) {
  const RForest f(forest);
  check_columns(f, x);
  check_columns(f, x_star);
  const bart::ForestView view = f.view();
  const R_xlen_t n = x.nrow(), n_star = x_star.nrow(), G = view.num_samples, M = view.num_trees;
  Rcpp::LogicalVector same(Rcpp::no_init(n_star * G * M * n));
  bart::same_leaf_indicators(view, x.begin(), x.nrow(), x_star.begin(), x_star.nrow(), same.begin());
  same.attr("dim") = Rcpp::IntegerVector::create(n_star, G, M, n);
  return same;
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_projection_weights_cpp(Rcpp::List forest, Rcpp::NumericMatrix x, Rcpp::NumericMatrix x_star, int num_cores) {
  const RForest f(forest);
  check_columns(f, x);
  check_columns(f, x_star);
  return matrix(bart::projection_weights(f.view(), x.begin(), x.nrow(), x_star.begin(), x_star.nrow(), num_cores),
                x_star.nrow(), x.nrow());
}

// The share of every predictor among the splits, or the uses by trees, of all samples
// [[Rcpp::export]]
Rcpp::NumericVector bart_inclusion_shares_cpp(Rcpp::List forest, bool count_trees) {
  const RForest f(forest);
  const int G = f.view().num_samples;
  std::vector<int> counts(static_cast<std::size_t>(G) * f.p);
  bart::count_splits(f.view(), count_trees, counts.data());
  Rcpp::NumericVector share(f.p);
  for (int j = 0; j < f.p; j++) {
    for (int g = 0; g < G; g++) {
      share[j] += counts[static_cast<std::size_t>(j) * G + g];
    }
  }
  const double total = Rcpp::sum(share);
  for (double& v : share) {
    v /= total;
  }
  return share;
}

// Which proposals were accepted: in the burn-in of the first chain and, for every chain, in the iterations after it
// but the last, as matrices of 0 and 1 with a row per iteration and a column per tree
// [[Rcpp::export]]
Rcpp::List bart_acceptances_cpp(Rcpp::RawVector mh_record, int num_burn_in) {
  const Rcpp::IntegerVector dim = mh_record.attr("dim");
  const int num_rows = dim[0], num_trees = dim[1], num_chains = dim[2];
  const auto accepted = [&](int chain, int first, int count) {
    Rcpp::NumericMatrix out(count, num_trees);
    for (int m = 0; m < num_trees; m++) {
      bart::check_for_interrupt();
      const Rbyte* col = mh_record.begin() + static_cast<R_xlen_t>(num_rows) * (m + static_cast<R_xlen_t>(num_trees) * chain);
      for (int i = 0; i < count; i++) {
        out(i, m) = col[first + i] % 2;
      }
    }
    return out;
  };
  Rcpp::List after(num_chains);
  for (int c = 0; c < num_chains; c++) {
    after[c] = accepted(c, num_burn_in, num_rows - 1 - num_burn_in);
  }
  return Rcpp::List::create(Rcpp::Named("a_r_before_burn_in") = accepted(0, 1, num_burn_in), Rcpp::Named("a_r_after_burn_in") = after);
}

// [[Rcpp::export]]
Rcpp::List bart_interaction_summary_cpp(Rcpp::IntegerVector counts) {
  const Rcpp::IntegerVector dim = counts.attr("dim");
  const bart::InteractionSummary s = bart::summarize_interactions(counts.begin(), dim[0], dim[2]);
  return Rcpp::List::create(Rcpp::Named("mean") = matrix(s.mean, dim[0], dim[0]), Rcpp::Named("sd") = matrix(s.sd, dim[0], dim[0]));
}

// A data frame as a numeric matrix. columns: a list per column with name, values (double, integer or logical; a factor's codes)
// and levels (NULL unless it is a factor). features: NULL, or the names of the columns to make.
// [[Rcpp::export]]
Rcpp::List bart_model_matrix_cpp(Rcpp::List columns, int n, bool missing_indicators, Rcpp::Nullable<Rcpp::CharacterVector> features,
                                 int factor_orders) {
  const std::vector<bart::DataColumn> data = data_columns(columns, n);
  std::vector<std::string> wanted;
  if (features.isNotNull()) {
    wanted = utf8(Rcpp::CharacterVector(features));
  }
  const bart::ModelMatrix m = bart::model_matrix(data, n, missing_indicators, features.isNotNull() ? &wanted : nullptr, factor_orders);
  Rcpp::NumericMatrix x = matrix(m.x, n, static_cast<int>(m.names.size()));
  for (double& v : x) {
    if (std::isnan(v)) {
      v = NA_REAL;
    }
  }
  return Rcpp::List::create(Rcpp::Named("data") = x, Rcpp::Named("names") = to_r(m.names),
                            Rcpp::Named("factor_lengths") = m.factor_lengths, Rcpp::Named("ignored") = to_r(m.ignored),
                            Rcpp::Named("data_column") = m.data_column, Rcpp::Named("num_levels") = m.num_levels);
}

// The nodes of the trees of kept sample g (0-based) as nested lists, one per tree. x: the training data, or NULL. sigsqs: the record of
// sigma^2 (the fit's sigsqs), or NULL; with the other numbers for the iteration before kept sample g. k: NA if unknown.
// [[Rcpp::export]]
Rcpp::List bart_nodes_cpp(Rcpp::List forest, int g, Rcpp::Nullable<Rcpp::NumericMatrix> x, bool classification, Rcpp::Nullable<Rcpp::NumericMatrix> sigsqs,
                          int num_samples, int num_chains, int num_burn_in, int thin, double k) {
  const RForest f(forest);
  // the leaves' average responses: kept by models of 2.0 to 2.2 only (since 2.3.0 a fit does not collect them, to make models smaller)
  const Rcpp::NumericVector leaf_y_avg = forest.containsElementNamed("leaf_y_avg") ? Rcpp::NumericVector(forest["leaf_y_avg"]) : Rcpp::NumericVector(0);
  Rcpp::NumericMatrix training(0, 0);
  if (x.isNotNull()) {
    training = Rcpp::NumericMatrix(x);
    check_columns(f, training);
  }
  Rcpp::NumericMatrix record(0, 0);
  if (sigsqs.isNotNull()) {
    record = Rcpp::NumericMatrix(sigsqs);
    if (num_chains < 1 || num_samples < 1 || record.ncol() != num_chains ||
        record.nrow() != num_burn_in + thin * ((num_samples - 1) / num_chains + 1) + 1) {
      Rcpp::stop("the record of sigma^2 does not fit the model");
    }
  }
  if (g < 0 || g >= f.view().num_samples) {
    Rcpp::stop("there is no such sample");
  }
  const double y_range = Rcpp::as<double>(forest["y_max"]) - Rcpp::as<double>(forest["y_min"]);
  const double sigsq = bart::sigsq_before_kept_sample(classification, sigsqs.isNotNull() ? record.begin() : nullptr, num_samples, num_chains,
                                                      num_burn_in, thin, g, y_range);
  const std::vector<std::vector<bart::NodeDescription>> described =
      bart::describe_sample(f.view(), g, x.isNotNull() ? training.begin() : nullptr, x.isNotNull() ? training.nrow() : 0,
                            leaf_y_avg.size() > 0 ? leaf_y_avg.begin() : nullptr, sigsq, bart::leaf_prior_variance(classification, k, f.num_trees));
  const Rcpp::LogicalVector na(1, NA_LOGICAL);
  const auto number = [&](double v) { return std::isnan(v) ? Rcpp::RObject(na) : Rcpp::RObject(Rcpp::wrap(v)); };
  Rcpp::List trees(f.num_trees);
  for (int m = 0; m < f.num_trees; m++) {
    const std::vector<bart::NodeDescription>& nodes = described[m];
    std::vector<Rcpp::List> lists(nodes.size());
    for (int i = static_cast<int>(nodes.size()) - 1; i >= 0; i--) {
      const bart::NodeDescription& node = nodes[i];
      lists[i] = Rcpp::List::create(
          Rcpp::Named("depth") = node.depth, Rcpp::Named("isLeaf") = node.is_leaf, Rcpp::Named("sendMissingDataRight") = node.missing_right,
          Rcpp::Named("n_eta") = node.num_records < 0 ? NA_INTEGER : node.num_records,
          Rcpp::Named("string_id") = "tree" + std::to_string(m + 1) + "_node" + std::to_string(i),
          Rcpp::Named("is_stump") = node.is_leaf && i == 0, Rcpp::Named("string_location") = node.location,
          Rcpp::Named("splitAttributeM") = node.is_leaf ? Rcpp::RObject(na) : Rcpp::RObject(Rcpp::wrap(node.split_attribute)),
          Rcpp::Named("splitValue") = node.is_leaf ? Rcpp::RObject(na) : Rcpp::RObject(Rcpp::wrap(node.value)),
          Rcpp::Named("y_pred") = node.is_leaf ? Rcpp::RObject(Rcpp::wrap(node.value)) : Rcpp::RObject(na),
          Rcpp::Named("y_avg") = number(node.y_avg), Rcpp::Named("posterior_var") = number(node.posterior_variance),
          Rcpp::Named("posterior_mean") = number(node.posterior_mean),
          Rcpp::Named("left") = node.is_leaf ? Rcpp::RObject(na) : Rcpp::RObject(lists[node.left]),
          Rcpp::Named("right") = node.is_leaf ? Rcpp::RObject(na) : Rcpp::RObject(lists[node.left + 1]));
    }
    trees[m] = lists[0];
  }
  return trees;
}

// ---------------------------------------------------------------------------------------------------------------------
// Models built many times (bart_refits.h). prior: see training_data

// [[Rcpp::export]]
Rcpp::IntegerVector bart_random_folds_cpp(int n, int num_folds, Rcpp::RObject seed) {
  return Rcpp::wrap(bart::random_folds(n, num_folds, seed_or_fresh(seed)));
}

// [[Rcpp::export]]
Rcpp::List bart_replicates_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::List prior, int num_models,
                               int num_cores, bool verbose) {
  const bart::ModelSpec spec = model_spec(settings);
  const std::vector<bart::ModelResult> models =
      bart::replicates(spec, training_data(x, y, prior, num_cores), num_models, num_cores, dots(verbose));
  Rcpp::List out(num_models);
  for (int b = 0; b < num_models; b++) {
    out[b] = to_r(spec, x.ncol(), models[b]);
  }
  return out;
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_replicate_inclusion_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::List prior,
                                                 int num_models, bool count_trees, int num_cores, bool verbose) {
  return matrix(bart::replicate_inclusion(model_spec(settings), training_data(x, y, prior, num_cores), num_models, count_trees, num_cores,
                                          dots(verbose)), num_models, x.ncol());
}

// [[Rcpp::export]]
Rcpp::IntegerVector bart_replicate_interactions_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings,
                                                    Rcpp::List prior, int num_models, int num_cores, bool verbose) {
  Rcpp::IntegerVector counts = Rcpp::wrap(
      bart::replicate_interactions(model_spec(settings), training_data(x, y, prior, num_cores), num_models, num_cores, dots(verbose)));
  counts.attr("dim") = Rcpp::IntegerVector::create(x.ncol(), x.ncol(), num_models);
  return counts;
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_rmse_by_num_trees_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::List prior,
                                               std::vector<int> num_trees, int num_replicates, bool in_sample, double held_out,
                                               int num_cores, bool verbose) {
  return matrix(bart::rmse_by_num_trees(model_spec(settings), training_data(x, y, prior, num_cores), num_trees, num_replicates, in_sample,
                                        held_out, num_cores, dots(verbose)), num_replicates, static_cast<int>(num_trees.size()));
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_permuted_inclusion_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::List prior,
                                                int num_for_average, int num_permuted, int num_cores, bool verbose) {
  return matrix(bart::permuted_inclusion_proportions(model_spec(settings), training_data(x, y, prior, num_cores), num_for_average, num_permuted,
                                                     num_cores, dots(verbose)), num_permuted + 1, x.ncol());
}

// columns (0-based): their rows are permuted together; without any the response is permuted. sign_flip_design (linearity_test): the design whose
// least-squares residuals y is, for the sign-flip null of permuted_fit (bart_refits.h)
// [[Rcpp::export]]
Rcpp::NumericVector bart_permuted_fit_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::List prior,
                                          std::vector<int> columns, int num_permuted, double prob_rule, int num_cores,
                                          bool verbose, double stop_alpha, double limit,
                                          Rcpp::Nullable<Rcpp::NumericMatrix> sign_flip_design = R_NilValue) {
  for (int j : columns) {
    if (j < 0 || j >= x.ncol()) {
      Rcpp::stop("there is no such predictor to permute");
    }
  }
  std::unique_ptr<Rcpp::NumericMatrix> design_matrix;
  std::unique_ptr<bart::Columns> design;
  if (sign_flip_design.isNotNull()) {
    design_matrix = std::make_unique<Rcpp::NumericMatrix>(sign_flip_design.get());
    design = std::make_unique<bart::Columns>(design_matrix->begin(), design_matrix->nrow(), design_matrix->ncol());
  }
  return Rcpp::wrap(bart::permuted_fit(model_spec(settings), training_data(x, y, prior, num_cores), columns, num_permuted, prob_rule, num_cores,
                                       dots(verbose), bart::permutation_stop_after(stop_alpha, num_permuted), limit, design.get()));
}

// The leverages of the least-squares regression on x and an intercept (for the tests of linearity_test's null)
// [[Rcpp::export]]
Rcpp::NumericVector bart_ols_leverages_cpp(Rcpp::NumericMatrix x) {
  return Rcpp::wrap(bart::LeastSquares({x.begin(), x.nrow(), x.ncol()}, false).leverages());
}

namespace {

std::vector<bart::GridPoint> grid_points(const Rcpp::NumericMatrix& grid) {
  std::vector<bart::GridPoint> points;
  for (int g = 0; g < grid.nrow(); g++) {
    points.push_back({grid(g, 0), grid(g, 1), grid(g, 2), grid(g, 3), static_cast<int>(grid(g, 4))});
  }
  return points;
}

bart::Loss loss_named(const std::string& loss) {
  return loss == "rmse" ? bart::Loss::rmse : loss == "log_density" ? bart::Loss::log_density : loss == "Brier" ? bart::Loss::brier
         : loss == "Log" ? bart::Loss::log : bart::Loss::misclassified;
}

// What bart_cross_validate_cpp returns
Rcpp::NumericMatrix out_of_fold_to_r(const std::vector<double>& y_hat, const std::vector<double>* ln_density, int n, int num_points) {
  Rcpp::NumericMatrix out = matrix(y_hat, n, num_points);
  if (ln_density != nullptr) {
    out.attr("ln_density") = matrix(*ln_density, n, num_points);
  }
  return out;
}

}  // namespace

// grid: a matrix with the columns k, nu, the quantile of the prior of sigma^2, alpha and the number of trees. variance_trees: 0, or of heteroskedastic models,
// variance_prior_sd: then the prior of their variance forest.
// density: the result has the log predictive densities too, as its attribute ln_density; log_response: y is the logarithm of the response, whose density they are of.
// summarize_posterior_via: what the predictions are of the draws
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_cross_validate_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::List prior,
                                            std::vector<int> fold, int num_folds, Rcpp::NumericMatrix grid, bool share_models,
                                            int num_cores, bool verbose, int variance_trees = 0, bool log_response = false, bool density = false,
                                            double variance_prior_sd = 1.5, std::string summarize_posterior_via = "mean") {
  std::vector<double> ln_density;
  const std::vector<double> y_hat = bart::cross_validate(model_spec(settings), training_data(x, y, prior, num_cores), fold, num_folds, grid_points(grid), num_cores,
                                                         dots(verbose), share_models ? bart::LEAST_SHARE : 2, {variance_trees, log_response, variance_prior_sd},
                                                         density ? &ln_density : nullptr, bart::posterior_summary_of(summarize_posterior_via));
  return out_of_fold_to_r(y_hat, density ? &ln_density : nullptr, x.nrow(), grid.nrow());
}

namespace {

// from a matrix with the columns k, nu, q, alpha and the number of trees and two rows, the smallest and the largest value
bart::HyperparameterRanges hyperparameter_ranges(const Rcpp::NumericMatrix& ranges) {
  using Scale = bart::SearchRange::Scale;
  const auto range = [&](int j, Scale scale, bool whole) { return bart::SearchRange{ranges(0, j), ranges(1, j), scale, whole}; };
  return {range(0, Scale::log, false), range(1, Scale::log, false), range(2, Scale::log_complement, false), range(3, Scale::linear, false),
          range(4, Scale::log, true)};
}

bart::SearchMethod search_method(const std::string& name) {
  return name == "random" ? bart::SearchMethod::random : name == "halving" ? bart::SearchMethod::halving : bart::SearchMethod::bayesian;
}

// a row per trial: k, nu, q, alpha, the number of trees, the share of the chain length, the error and the round
Rcpp::NumericMatrix trials_to_r(const std::vector<bart::Trial>& trials) {
  Rcpp::NumericMatrix out(trials.size(), 8);
  for (std::size_t i = 0; i < trials.size(); i++) {
    for (int j = 0; j < 5; j++) {
      out(i, j) = trials[i].point[j];
    }
    out(i, 5) = trials[i].share;
    out(i, 6) = trials[i].error;
    out(i, 7) = trials[i].round;
  }
  return out;
}

}  // namespace

// ranges: a matrix with the columns k, nu, q, alpha and the number of trees and two rows, the smallest and the largest value. Returns a matrix with
// a row per trial: those five, the share of the chain length, the error and the round
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_search_hyperparameters_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::List prior,
                                                    std::vector<int> fold, int num_folds, Rcpp::NumericMatrix ranges, std::string method,
                                                    int budget, std::string loss, double prob_rule, int seed, bool share_models, int num_cores,
                                                    bool verbose, int variance_trees = 0, bool log_response = false, double variance_prior_sd = 1.5) {
  return trials_to_r(bart::search_hyperparameters(model_spec(settings), training_data(x, y, prior, num_cores), fold, num_folds, hyperparameter_ranges(ranges),
                                                  search_method(method), budget, loss_named(loss), prob_rule, seed, num_cores, dots(verbose),
                                                  share_models ? bart::LEAST_SHARE : 2, {variance_trees, log_response, variance_prior_sd}));
}

// [[Rcpp::export]]
Rcpp::List bart_select_variables_cpp(Rcpp::NumericMatrix proportions, double alpha) {
  const bart::Selection s = bart::select_variables(to_vector(proportions), proportions.ncol(), alpha);
  return Rcpp::List::create(
      Rcpp::Named("local_cutoff") = s.local_cutoff, Rcpp::Named("global_max_cutoff") = s.global_max_cutoff,
      Rcpp::Named("permuted_mean") = s.permuted_mean, Rcpp::Named("permuted_se") = s.permuted_se,
      Rcpp::Named("global_se_constant") = s.global_se_constant, Rcpp::Named("se_floor") = s.se_floor, Rcpp::Named("local") = s.chosen[0],
      Rcpp::Named("global_max") = s.chosen[1], Rcpp::Named("global_se") = s.chosen[2]);
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_cross_validate_selection_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings_permuted,
                                                      Rcpp::List settings_final, Rcpp::List prior, std::vector<int> fold,
                                                      int num_folds, int num_for_average, int num_permuted, double alpha,
                                                      double prob_rule, int num_cores, bool verbose) {
  bart::SelectionCvSettings s;
  s.permuted = model_spec(settings_permuted);
  s.final = model_spec(settings_final);
  s.num_for_average = num_for_average;
  s.num_permuted = num_permuted;
  s.alpha = alpha;
  s.prob_rule = prob_rule;
  return matrix(bart::cross_validate_selection(s, training_data(x, y, prior, num_cores), fold, num_folds, num_cores, dots(verbose)), num_folds, 3);
}

// The estimate of sigma^2 behind its prior, on the scale of the transformed response
// [[Rcpp::export]]
double bart_prior_variance_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List prior, int num_cores) {
  return prior_variance(prior).estimate({x.begin(), x.nrow(), x.ncol()}, to_vector(y), num_cores);
}

// What the regression of y on the predictors leaves unexplained
// [[Rcpp::export]]
Rcpp::NumericVector bart_ols_residuals_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y) {
  return Rcpp::wrap(bart::ols_residuals({x.begin(), x.nrow(), x.ncol()}, to_vector(y), false));
}

// The largest absolute residual for the prior of nonparametric errors (see bart::largest_residual)
// [[Rcpp::export]]
double bart_largest_residual_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, bool impute, std::string s_sq_y) {
  return bart::largest_residual({x.begin(), x.nrow(), x.ncol()}, to_vector(y), impute, s_sq_y_of(s_sq_y));
}

// The settings of the engine from the options as a user gives them. matrix: the result of bart_model_matrix_cpp. interaction_constraints:
// groups of columns of the data (0-based).
// [[Rcpp::export]]
Rcpp::List bart_settings_cpp(Rcpp::List options, Rcpp::List matrix, bool classification, double sample_var_y, int num_cores) {
  const bart::Options o = read_options(options);
  bart::ModelMatrix m;
  m.names = utf8(Rcpp::CharacterVector(Rcpp::as<Rcpp::RObject>(matrix["names"])));
  m.factor_lengths = Rcpp::as<std::vector<int>>(matrix["factor_lengths"]);
  m.data_column = Rcpp::as<std::vector<int>>(matrix["data_column"]);
  m.num_levels = Rcpp::as<std::vector<int>>(matrix["num_levels"]);
  const bart::ModelSpec spec = bart::model_spec(o, m, classification, num_cores);
  const bart::Settings& s = spec.settings;
  const auto or_null = [](const auto& x) { return x.empty() ? Rcpp::RObject(R_NilValue) : Rcpp::RObject(Rcpp::wrap(x)); };
  Rcpp::List out = Rcpp::List::create(
      Rcpp::Named("classification") = s.classification, Rcpp::Named("num_trees") = s.num_trees, Rcpp::Named("num_burn_in") = s.num_burn_in,
      Rcpp::Named("num_samples") = spec.num_samples, Rcpp::Named("num_chains") = spec.num_chains, Rcpp::Named("thin") = s.thin,
      Rcpp::Named("num_cuts") = s.num_cuts, Rcpp::Named("alpha") = s.alpha, Rcpp::Named("beta") = s.beta, Rcpp::Named("k") = s.k,
      Rcpp::Named("nu") = s.nu, Rcpp::Named("chisq_quantile") = s.chisq_quantile,
      Rcpp::Named("sample_var_y") = classification ? NA_REAL : sample_var_y, Rcpp::Named("prob_grow") = s.prob_grow,
      Rcpp::Named("prob_prune") = s.prob_prune, Rcpp::Named("change_any_node") = s.change_any_node,
      Rcpp::Named("dispersed_starts") = s.dispersed_starts, Rcpp::Named("mem_cache_for_speed") = s.cache_splits,
      Rcpp::Named("cov_split_prior") = or_null(s.cov_split_prior), Rcpp::Named("interaction_groups") = or_null(s.interaction_groups));
  out.push_back(s.sample_k, "sample_k");
  out.push_back(s.sparse, "sparse");
  if (!s.fixed_split_probs.empty()) {  // absent when none is exempt from the sparse prior
    out.push_back(Rcpp::wrap(s.fixed_split_probs), "fixed_split_probs");
  }
  if (s.keep_leaf_y_avg) {  // absent when off, so that the settings of a model are as before
    out.push_back(true, "keep_leaf_y_avg");
  }
  out.push_back(s.num_warm_start, "num_warm_start");
  out.push_back(spec.has_seed ? Rcpp::RObject(Rcpp::wrap(spec.seed)) : Rcpp::RObject(R_NilValue), "seed");
  return out;
}

// [[Rcpp::export]]
Rcpp::NumericVector bart_sigsq_prior_quantiles_cpp(std::vector<double> nu, std::vector<double> q) {
  Rcpp::NumericVector out(nu.size());
  for (std::size_t i = 0; i < nu.size(); i++) {
    out[i] = bart::sigsq_prior_quantile(nu[i], q[i]);
  }
  return out;
}

// The convergence of the draws of several quantities, each a matrix of draws x chains: R-hat, the bulk and tail effective sample sizes and
// Geweke's z-score of every chain, in the rows of a matrix with a column per quantity. probit: the draws are probabilities, taken on the probit
// scale (bart::probit_scale)
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_convergence_cpp(Rcpp::List draws, double geweke_first, double geweke_last, bool probit = false, int num_threads = 1) {
  std::vector<Rcpp::NumericMatrix> given;
  std::vector<const double*> values;
  for (R_xlen_t q = 0; q < draws.size(); q++) {
    given.push_back(draws[q]);
    values.push_back(given.back().begin());
    if (given.back().ncol() != given[0].ncol()) {
      Rcpp::stop("the quantities must have the same chains");
    }
  }
  if (given.empty()) {
    return Rcpp::NumericMatrix();
  }
  const int num_chains = given[0].ncol();
  std::vector<int> num_draws;
  for (const Rcpp::NumericMatrix& d : given) {
    num_draws.push_back(d.nrow());
  }
  Rcpp::NumericMatrix out(3 + num_chains, draws.size());
  double* results = out.begin();
  bart::parallel_blocks(static_cast<int>(values.size()), num_threads, [&]() {
    return [&](int q) {
      const int n = num_draws[q];
      std::vector<double> d(values[q], values[q] + static_cast<std::size_t>(n) * num_chains);
      if (probit) {
        std::transform(d.begin(), d.end(), d.begin(), bart::probit_scale);
      }
      double* result = results + static_cast<std::size_t>(q) * (3 + num_chains);
      const bart::Convergence c = bart::convergence(d.data(), n, num_chains);
      result[0] = c.rhat;
      result[1] = c.ess_bulk;
      result[2] = c.ess_tail;
      for (int chain = 0; chain < num_chains; chain++) {
        result[3 + chain] = bart::geweke_z(d.data() + static_cast<std::size_t>(chain) * n, n, geweke_first, geweke_last);
      }
    };
  });
  for (double& v : out) {
    v = std::isnan(v) ? NA_REAL : v;
  }
  return out;
}

// The sampling error of the mean prediction (bart::sampling_error_of_mean) from draws of it, rows x pooled samples, share of them per chain: of the first num_draws
// of the given chains (1-based). y: the response as the engine had it
// [[Rcpp::export]]
double bart_sampling_error_cpp(Rcpp::NumericMatrix draws, std::vector<int> chains, int share, int num_draws, Rcpp::NumericVector y) {
  std::vector<const double*> of_chains;
  for (int c : chains) {
    if (c < 1 || (c - 1.0) * share + num_draws > draws.ncol()) {
      Rcpp::stop("there are no such draws");
    }
    of_chains.push_back(draws.begin() + (static_cast<R_xlen_t>(c) - 1) * share * draws.nrow());
  }
  const double e = bart::sampling_error_of_mean(of_chains, num_draws, draws.nrow(), bart::sample_variance(y.begin(), static_cast<int>(y.size())));
  return std::isnan(e) ? NA_REAL : e;
}

// The score tests of constant noise variance: Koenker's studentized Breusch-Pagan test on the columns of z (none: not computed) and the
// special form of White's test on the fitted values; each as (statistic, df, p_value, r_squared, n)
// [[Rcpp::export]]
Rcpp::List bart_heteroskedasticity_cpp(Rcpp::NumericMatrix z, Rcpp::NumericVector residuals, Rcpp::NumericVector fitted, int num_threads) {
  const int n = static_cast<int>(residuals.size());
  if (fitted.size() != n || (z.ncol() > 0 && z.nrow() != n)) {
    Rcpp::stop("there must be one residual, one fitted value and one row of the predictors per record");
  }
  const std::vector<double> e(residuals.begin(), residuals.end()), yhat(fitted.begin(), fitted.end());
  auto as_vector = [](const bart::ScoreTest& t) {
    return Rcpp::NumericVector::create(Rcpp::Named("statistic") = t.statistic, Rcpp::Named("df") = t.df, Rcpp::Named("p_value") = t.p_value,
                                       Rcpp::Named("r_squared") = t.r_squared, Rcpp::Named("n") = t.n);
  };
  Rcpp::List out;
  try {
    out["white"] = as_vector(bart::white_special_test(yhat, e));
    if (z.ncol() > 0) {
      out["breusch_pagan"] = as_vector(bart::heteroskedasticity_score_test(bart::Columns(z.begin(), n, z.ncol()), e, num_threads));
    }
  } catch (const std::exception& ex) {
    Rcpp::stop(ex.what());
  }
  return out;
}

// The tests of independent noise that the given structure allows, each as (statistic, df, p_value, n): Ljung-Box (max_lag > 0) and
// Durbin-Watson on residuals_in_order (empty: no order), the group test (group: 0-based, empty: none), Moran's I (coordinates with
// columns: n x d)
// [[Rcpp::export]]
Rcpp::List bart_independence_cpp(Rcpp::NumericVector residuals_in_order, int max_lag, Rcpp::NumericVector residuals,
                                 Rcpp::IntegerVector group, Rcpp::NumericMatrix coordinates, int k, int num_permutations, int seed) {
  auto as_vector = [](const bart::IndependenceTest& t) {
    return Rcpp::NumericVector::create(Rcpp::Named("statistic") = t.statistic, Rcpp::Named("df") = t.df, Rcpp::Named("p_value") = t.p_value,
                                       Rcpp::Named("n") = t.n);
  };
  Rcpp::List out;
  try {
    if (residuals_in_order.size() > 0) {
      const std::vector<double> e(residuals_in_order.begin(), residuals_in_order.end());
      out["ljung_box"] = as_vector(bart::ljung_box(e, max_lag));
      out["durbin_watson"] = as_vector(bart::durbin_watson(e, num_permutations, bart::derive_seed(seed, 1)));
    }
    const std::vector<double> e(residuals.begin(), residuals.end());
    if (group.size() > 0) {
      if (group.size() != residuals.size()) {
        Rcpp::stop("there must be one group per residual");
      }
      out["groups"] = as_vector(bart::group_test(e, std::vector<int>(group.begin(), group.end()), num_permutations, bart::derive_seed(seed, 2)));
    }
    if (coordinates.ncol() > 0) {
      if (coordinates.nrow() != residuals.size()) {
        Rcpp::stop("there must be one row of coordinates per residual");
      }
      out["morans_i"] = as_vector(bart::morans_i(e, coordinates.begin(), coordinates.ncol(), k, num_permutations, bart::derive_seed(seed, 3)));
    }
  } catch (const std::invalid_argument& ex) {
    Rcpp::stop(ex.what());
  }
  return out;
}

// The errors of predictions (for classification probabilities) of y
// [[Rcpp::export]]
Rcpp::List bart_errors_cpp(Rcpp::NumericVector y, Rcpp::NumericVector prediction, bool classification, double prob_rule) {
  if (y.size() != prediction.size()) {
    Rcpp::stop("there must be one prediction per response");
  }
  const int n = static_cast<int>(y.size());
  if (classification) {
    const bart::ClassificationErrors e = bart::classification_errors(y.begin(), prediction.begin(), n, prob_rule);
    return Rcpp::List::create(Rcpp::Named("counts") = Rcpp::IntegerVector::create(e.counts[0][0], e.counts[1][0], e.counts[0][1], e.counts[1][1]),
                              Rcpp::Named("brier_score") = e.brier, Rcpp::Named("log_loss") = e.log_loss);
  }
  const bart::RegressionErrors e = bart::regression_errors(y.begin(), prediction.begin(), n);
  return Rcpp::List::create(Rcpp::Named("L1_err") = e.l1, Rcpp::Named("L2_err") = e.l2, Rcpp::Named("rmse") = e.rmse,
                            Rcpp::Named("PseudoRsq") = e.pseudo_rsq);
}

// The arrays of a forest, whichever way R holds it
// [[Rcpp::export]]
Rcpp::List bart_forest_arrays_cpp(Rcpp::List forest) {
  const RForest f(forest);
  return Rcpp::List::create(
      Rcpp::Named("tree_start") = Rcpp::IntegerVector(f.tree_start, f.tree_start + f.length_tree_start),
      Rcpp::Named("split_attribute") = Rcpp::IntegerVector(f.split_attribute, f.split_attribute + f.num_nodes),
      Rcpp::Named("value") = Rcpp::NumericVector(f.value, f.value + f.num_nodes),
      Rcpp::Named("left_child") = Rcpp::IntegerVector(f.left_child, f.left_child + f.num_nodes),
      Rcpp::Named("missing_right") = Rcpp::RawVector(f.missing_right, f.missing_right + f.num_nodes));
}

// A forest as models since 2.3.0 keep it: the arrays replaced by the bytes of the model file
// [[Rcpp::export]]
Rcpp::List bart_compact_forest_cpp(Rcpp::List forest) {
  const RForest f(forest);
  const std::vector<unsigned char> bytes = bart::encode_forest(f.view());
  Rcpp::List out;
  const Rcpp::CharacterVector names = forest.names();
  for (R_xlen_t i = 0; i < forest.size(); i++) {
    const std::string name = Rcpp::as<std::string>(names[i]);
    if (name != "tree_start" && name != "split_attribute" && name != "value" && name != "left_child" && name != "missing_right" &&
        name != "bytes" && name != "num_samples") {
      out[name] = forest[i];
    }
  }
  out["num_samples"] = f.view().num_samples;
  out["bytes"] = Rcpp::RawVector(bytes.begin(), bytes.end());
  return out;
}

// An identifier for a fit, different in every call on every machine
// [[Rcpp::export]]
std::string bart_fresh_id_cpp() {
  char id[17];
  std::snprintf(id, sizeof id, "%08x%08x", static_cast<unsigned>(bart::fresh_seed()), static_cast<unsigned>(bart::fresh_seed()));
  return id;
}

// The versions of the engine's inner loops that this processor can run, the one in use first; use: switch to that one
// [[Rcpp::export]]
std::vector<std::string> bart_kernels_cpp(std::string use) {
  if (!use.empty() && !bart::use_kernels(use)) {
    Rcpp::stop("this processor cannot run the kernels \"" + use + "\"");
  }
  std::vector<std::string> names = bart::kernel_names();
  std::stable_partition(names.begin(), names.end(), [](const std::string& name) { return name == bart::kernels().name; });
  return names;
}

// ---------------------------------------------------------------------------------------------------------------------
// Models built on the existing fits (bart_wrappers.h): causal effects, survival, competing risks, recurrent events, hurdle. Each
// takes the covariates as data_columns(), the options as for bart_settings_cpp (with use_missing_data and missing_indicators, and
// interaction_constraints whose numbers from the number of covariates on name the columns the wrapper adds: see bart_wrappers.h)
// plus the prior (s_sq_y, impute, sig_sq_est), and returns
// its models as lists like the "fit" of a bartMachine object.

namespace {

template <class O>
O wrapper_options(const Rcpp::List& options, const Rcpp::List& prior) {
  O o;
  static_cast<bart::Options&>(o) = read_options(options);
  o.prior_variance = prior_variance(prior);
  const Rcpp::RObject use_missing_data = optional_setting(options, "use_missing_data"), missing_indicators = optional_setting(options, "missing_indicators");
  o.use_missing_data = !use_missing_data.isNULL() && Rcpp::as<bool>(use_missing_data);
  o.missing_indicators = !missing_indicators.isNULL() && Rcpp::as<bool>(missing_indicators);
  return o;
}

const auto stop_on_interrupt = [](const std::vector<int>&) { Rcpp::checkUserInterrupt(); };

// as to_r, with what the model file stores besides the trees: the chains and the seed
Rcpp::List model_to_r(const bart::FittedModel& m) {
  Rcpp::List out = to_r(m.spec, m.p, m.result);
  out["num_chains"] = m.spec.num_chains;
  out["seed"] = m.spec.has_seed ? Rcpp::RObject(Rcpp::wrap(m.spec.seed)) : Rcpp::RObject(R_NilValue);
  return out;
}

// A model of a wrapper as R holds it: the list of model_to_r()
struct RModel {
  explicit RModel(const Rcpp::List& fit) : forest(Rcpp::as<Rcpp::List>(fit["forest"])), kept_sigsqs(Rcpp::as<Rcpp::NumericVector>(fit["kept_sigsqs"])) {
    view.forest = forest.view();
    view.scale = response_scale(Rcpp::as<Rcpp::List>(fit["forest"]));
    view.kept_sigsqs = kept_sigsqs.size() > 0 ? kept_sigsqs.begin() : nullptr;
  }
  RForest forest;
  Rcpp::NumericVector kept_sigsqs;
  bart::ModelView view;
};

Rcpp::List summary_to_r(const bart::DrawSummary& s) {
  return Rcpp::List::create(Rcpp::Named("mean") = s.mean, Rcpp::Named("sd") = s.sd, Rcpp::Named("lower") = s.lower, Rcpp::Named("upper") = s.upper);
}

Rcpp::List effects_to_r(const bart::CausalEffects& e, int n) {
  const int G = n > 0 ? static_cast<int>(e.cate_draws.size() / n) : 0;
  return Rcpp::List::create(Rcpp::Named("cate_draws") = matrix(e.cate_draws, n, G), Rcpp::Named("cate") = summary_to_r(e.cate),
                            Rcpp::Named("mu_0") = e.mu_0, Rcpp::Named("mu_1") = e.mu_1, Rcpp::Named("sd_0") = e.sd_0, Rcpp::Named("sd_1") = e.sd_1);
}

Rcpp::List records_to_r(const bart::PersonTime& p) {
  Rcpp::List out = Rcpp::List::create(Rcpp::Named("subject") = p.subject, Rcpp::Named("time_position") = p.time, Rcpp::Named("y") = p.y);
  if (!p.num_previous.empty()) {
    out["num_previous"] = p.num_previous;
    out["time_since"] = p.time_since;
  }
  return out;
}

std::vector<bart::ModelView> views_of(const std::vector<RModel>& models) {
  std::vector<bart::ModelView> out;
  for (const RModel& m : models) {
    out.push_back(m.view);
  }
  return out;
}

std::vector<RModel> models_of(const Rcpp::List& fits) {
  std::vector<RModel> out;
  for (R_xlen_t c = 0; c < fits.size(); c++) {
    out.emplace_back(Rcpp::as<Rcpp::List>(fits[c]));
  }
  return out;
}

Rcpp::List curves_to_r(const bart::EventCurves& e, int n, int K, int C) {
  const int G = n > 0 ? static_cast<int>(e.rmst.size() / n) : 0;
  Rcpp::List out = Rcpp::List::create(
      Rcpp::Named("survival_mean") = matrix(e.survival_mean, K, n), Rcpp::Named("survival_lower") = matrix(e.survival_lower, K, n),
      Rcpp::Named("survival_upper") = matrix(e.survival_upper, K, n), Rcpp::Named("rmst") = matrix(e.rmst, n, G),
      Rcpp::Named("median") = matrix(e.median, n, G), Rcpp::Named("median_estimate") = e.median_estimate,
      Rcpp::Named("median_lower") = e.median_lower, Rcpp::Named("median_upper") = e.median_upper,
      Rcpp::Named("average_survival") = matrix(e.average_survival, K, G),
      Rcpp::Named("average_incidence") = matrix(e.average_incidence, K, G * C), Rcpp::Named("average_hazard") = matrix(e.average_hazard, K, G * C));
  out["average_rmst"] = matrix(e.average_rmst, 1, G);
  if (C > 1) {
    out["incidence_mean"] = matrix(e.incidence_mean, K, n * C);
    out["incidence_lower"] = matrix(e.incidence_lower, K, n * C);
    out["incidence_upper"] = matrix(e.incidence_upper, K, n * C);
  }
  return out;
}

bart::Histories histories(const Rcpp::IntegerVector& offsets, const Rcpp::NumericVector& event_times, const Rcpp::NumericVector& end_time) {
  if (offsets.size() != end_time.size() + 1 || offsets[0] != 0 || offsets[end_time.size()] != event_times.size()) {
    Rcpp::stop("offsets must have a number per subject and one more, from 0 to the number of events");
  }
  return {offsets.begin(), event_times.begin(), end_time.begin()};
}

Rcpp::List causal_fit_to_r(const bart::CausalFit& f, int n) {
  const int G = f.outcome.spec.num_samples;
  return Rcpp::List::create(
      Rcpp::Named("features") = to_r(f.features), Rcpp::Named("outcome") = model_to_r(f.outcome),
      Rcpp::Named("propensity_model") = f.has_propensity_model ? Rcpp::RObject(model_to_r(f.propensity_model)) : Rcpp::RObject(R_NilValue),
      Rcpp::Named("propensity") = f.propensity.empty() ? Rcpp::RObject(R_NilValue) : Rcpp::RObject(Rcpp::wrap(f.propensity)),
      Rcpp::Named("effects") = effects_to_r(f.effects, n), Rcpp::Named("sd_factual") = f.sd_factual,
      Rcpp::Named("sd_counterfactual") = f.sd_counterfactual, Rcpp::Named("flagged") = Rcpp::LogicalVector(f.flagged.begin(), f.flagged.end()),
      Rcpp::Named("num_flagged") = f.num_flagged, Rcpp::Named("average_draws") = matrix([&] {
        std::vector<double> d(f.ate_draws);
        d.insert(d.end(), f.att_draws.begin(), f.att_draws.end());
        d.insert(d.end(), f.atc_draws.begin(), f.atc_draws.end());
        return d;
      }(), G, 3),
      Rcpp::Named("estimates") = matrix(f.estimates, 3, 4), Rcpp::Named("num_averaged") = f.num_averaged);
}

Rcpp::List events_fit_to_r(const bart::EventFit& f) {
  Rcpp::List models(f.models.size());
  for (std::size_t c = 0; c < f.models.size(); c++) {
    models[c] = model_to_r(f.models[c]);
  }
  return Rcpp::List::create(Rcpp::Named("features") = to_r(f.features), Rcpp::Named("times") = f.times,
                            Rcpp::Named("records") = records_to_r(f.records), Rcpp::Named("models") = models);
}

Rcpp::List recurrent_fit_to_r(const bart::RecurrentFit& f) {
  return Rcpp::List::create(Rcpp::Named("features") = to_r(f.features), Rcpp::Named("times") = f.times,
                            Rcpp::Named("records") = records_to_r(f.records), Rcpp::Named("models") = Rcpp::List::create(model_to_r(f.model)));
}

Rcpp::List hurdle_fit_to_r(const bart::HurdleFit& f) {
  return Rcpp::List::create(Rcpp::Named("features") = to_r(f.features), Rcpp::Named("zero_model") = model_to_r(f.zero_model),
                            Rcpp::Named("positive_model") = model_to_r(f.positive_model));
}

Rcpp::List count_fit_to_r(const bart::CountFit& f, bool negative_binomial) {
  Rcpp::RObject trace = R_NilValue;
  if (negative_binomial) {
    trace = Rcpp::NumericMatrix(f.model.spec.num_iterations() + 1, f.model.spec.num_chains, f.dispersion_trace.begin());
  }
  return Rcpp::List::create(Rcpp::Named("features") = to_r(f.features), Rcpp::Named("model") = model_to_r(f.model),
                            Rcpp::Named("ln_base_rate") = f.ln_base_rate, Rcpp::Named("prior_sd") = f.prior_sd,
                            Rcpp::Named("dispersion") = f.dispersion, Rcpp::Named("dispersion_trace") = trace);
}

}  // namespace

// The fits below run at once, or with background = TRUE on a thread of their own: then they return what start_background() does, and
// bart_background_result_cpp() has the result.

// causal: binary, estimate_propensity, propensity (NULL or scores), overlap_rule ("sd" or "chisq"), overlap_cut (NA: the default),
// exclude_flagged, coverage, sparse_covariates_only
// [[Rcpp::export]]
Rcpp::List bart_causal_fit_cpp(Rcpp::List columns, int n, Rcpp::NumericVector treatment, Rcpp::NumericVector y, Rcpp::List options,
                               Rcpp::List prior, Rcpp::List causal, int num_cores, bool background = false) {
  if (treatment.size() != n || y.size() != n) {
    Rcpp::stop("treatment and y must have a value per unit");
  }
  bart::CausalOptions o = wrapper_options<bart::CausalOptions>(options, prior);
  o.binary = Rcpp::as<bool>(causal["binary"]);
  o.estimate_propensity = Rcpp::as<bool>(causal["estimate_propensity"]);
  if (!optional_setting(causal, "propensity").isNULL()) {
    o.propensity = Rcpp::as<std::vector<double>>(causal["propensity"]);
  }
  o.overlap_rule = Rcpp::as<std::string>(causal["overlap_rule"]) == "chisq" ? bart::OverlapRule::chisq : bart::OverlapRule::sd;
  o.overlap_cut = Rcpp::as<double>(causal["overlap_cut"]);
  o.exclude_flagged = Rcpp::as<bool>(causal["exclude_flagged"]);
  o.coverage = Rcpp::as<double>(causal["coverage"]);
  o.sparse_covariates_only = Rcpp::as<bool>(causal["sparse_covariates_only"]);
  if (background) {
    const auto held = std::make_shared<const HeldColumns>(columns, n);
    const auto f = std::make_shared<bart::CausalFit>();
    const bart::ModelSpec spec = spec_of_wrapper(o, num_cores);
    BackgroundFit fit;
    fit.work = [=, z = to_vector(treatment), response = to_vector(y)](const std::atomic<bool>& stop, const bart::Background::Report& report,
                                                                      bart::ModelSpec& built) {
      *f = bart::fit_causal(held->data, n, z.data(), response.data(), o, num_cores, report, &stop);
      built = f->outcome.spec;
    };
    fit.to_r = [=](const bart::ModelSpec&) { return causal_fit_to_r(*f, n); };
    fit.num_iterations.assign(o.propensity.empty() && o.estimate_propensity ? 2 : 1, spec.num_iterations());
    return start_background(spec, fit);
  }
  return causal_fit_to_r(bart::fit_causal(data_columns(columns, n), n, treatment.begin(), y.begin(), o, num_cores, stop_on_interrupt), n);
}

// propensity_model: NULL or the fit's; propensity: NULL or the scores of the rows
// [[Rcpp::export]]
Rcpp::List bart_causal_effects_cpp(Rcpp::List outcome, Rcpp::RObject propensity_model, Rcpp::RObject propensity, Rcpp::CharacterVector features,
                                   Rcpp::List columns, int n, double coverage, int num_cores) {
  const RModel model(outcome);
  std::unique_ptr<RModel> scores_model;
  if (!propensity_model.isNULL()) {
    scores_model = std::make_unique<RModel>(Rcpp::as<Rcpp::List>(propensity_model));
  }
  Rcpp::NumericVector scores;
  if (!propensity.isNULL()) {
    scores = Rcpp::as<Rcpp::NumericVector>(propensity);
    if (scores.size() != n) {
      Rcpp::stop("there must be a propensity score per row");
    }
  }
  return effects_to_r(bart::causal_effects(model.view, scores_model ? &scores_model->view : nullptr, propensity.isNULL() ? nullptr : scores.begin(),
                                           utf8(features), data_columns(columns, n), n, coverage, num_cores), n);
}

// event: 0 censored, 1, ..., C
// [[Rcpp::export]]
Rcpp::List bart_events_fit_cpp(Rcpp::List columns, int n, Rcpp::NumericVector time, Rcpp::IntegerVector event, Rcpp::List options, Rcpp::List prior,
                               int num_time_points, int num_cores, bool background = false) {
  if (time.size() != n || event.size() != n) {
    Rcpp::stop("time and event must have a value per subject");
  }
  bart::EventOptions o = wrapper_options<bart::EventOptions>(options, prior);
  o.num_time_points = num_time_points;
  if (background) {
    const auto held = std::make_shared<const HeldColumns>(columns, n);
    const auto f = std::make_shared<bart::EventFit>();
    const bart::ModelSpec spec = spec_of_wrapper(o, num_cores);
    BackgroundFit fit;
    fit.work = [=, times = to_vector(time), events = std::vector<int>(event.begin(), event.end())](
                   const std::atomic<bool>& stop, const bart::Background::Report& report, bart::ModelSpec& built) {
      *f = bart::fit_events(held->data, n, times.data(), events.data(), o, num_cores, report, &stop);
      built = f->models[0].spec;
    };
    fit.to_r = [=](const bart::ModelSpec&) { return events_fit_to_r(*f); };
    fit.num_iterations.assign(std::max(1, n > 0 ? *std::max_element(event.begin(), event.end()) : 1), spec.num_iterations());
    return start_background(spec, fit);
  }
  return events_fit_to_r(bart::fit_events(data_columns(columns, n), n, time.begin(), event.begin(), o, num_cores, stop_on_interrupt));
}

// horizon: NA for the last grid time
// [[Rcpp::export]]
Rcpp::List bart_event_curves_cpp(Rcpp::List models, Rcpp::CharacterVector features, Rcpp::NumericVector times, Rcpp::List columns, int n,
                                 double horizon, double coverage, int num_cores) {
  const std::vector<RModel> held = models_of(models);
  const std::vector<double> grid(times.begin(), times.end());
  return curves_to_r(bart::event_curves_at(views_of(held), utf8(features), grid, data_columns(columns, n), n, std::isnan(horizon) ? bart::NaN : horizon,
                                           coverage, num_cores),
                     n, static_cast<int>(grid.size()), static_cast<int>(held.size()));
}

// [[Rcpp::export]]
Rcpp::List bart_hazard_ratio_cpp(Rcpp::List models, Rcpp::CharacterVector features, Rcpp::NumericVector times, Rcpp::List columns_1, int n_1,
                                 Rcpp::List columns_0, int n_0, int event, double coverage, int num_cores) {
  const std::vector<RModel> held = models_of(models);
  const bart::HazardRatio h = bart::hazard_ratio(views_of(held), utf8(features), std::vector<double>(times.begin(), times.end()),
                                                 data_columns(columns_1, n_1), n_1, data_columns(columns_0, n_0), n_0, event, coverage, num_cores);
  return Rcpp::List::create(Rcpp::Named("mean") = h.mean, Rcpp::Named("median") = h.median, Rcpp::Named("lower") = h.lower,
                            Rcpp::Named("upper") = h.upper);
}

// offsets: n + 1 numbers from 0; subject i's event times are event_times[offsets[i] + 1, ..., offsets[i + 1]] (in R's counting)
// [[Rcpp::export]]
Rcpp::List bart_recurrent_fit_cpp(Rcpp::List columns, int n, Rcpp::IntegerVector offsets, Rcpp::NumericVector event_times, Rcpp::NumericVector end_time,
                                  Rcpp::List options, Rcpp::List prior, int num_time_points, int num_cores, bool background = false) {
  if (end_time.size() != n) {
    Rcpp::stop("end_time must have a value per subject");
  }
  bart::EventOptions o = wrapper_options<bart::EventOptions>(options, prior);
  o.num_time_points = num_time_points;
  const bart::Histories h = histories(offsets, event_times, end_time);
  if (background) {
    const auto held = std::make_shared<const HeldColumns>(columns, n);
    const auto f = std::make_shared<bart::RecurrentFit>();
    const bart::ModelSpec spec = spec_of_wrapper(o, num_cores);
    BackgroundFit fit;
    fit.work = [=, from = std::vector<int>(offsets.begin(), offsets.end()), times = to_vector(event_times), ends = to_vector(end_time)](
                   const std::atomic<bool>& stop, const bart::Background::Report& report, bart::ModelSpec& built) {
      *f = bart::fit_recurrent(held->data, n, {from.data(), times.data(), ends.data()}, o, num_cores, report, &stop);
      built = f->model.spec;
    };
    fit.to_r = [=](const bart::ModelSpec&) { return recurrent_fit_to_r(*f); };
    fit.num_iterations = {spec.num_iterations()};
    return start_background(spec, fit);
  }
  return recurrent_fit_to_r(bart::fit_recurrent(data_columns(columns, n), n, h, o, num_cores, stop_on_interrupt));
}

// [[Rcpp::export]]
Rcpp::List bart_recurrent_predict_cpp(Rcpp::List model, Rcpp::CharacterVector features, Rcpp::NumericVector times, Rcpp::List columns, int n,
                                      Rcpp::IntegerVector offsets, Rcpp::NumericVector event_times, Rcpp::NumericVector end_time, double coverage,
                                      int num_cores) {
  if (end_time.size() != n) {
    Rcpp::stop("end_time must have a value per subject");
  }
  const RModel m(model);
  const bart::RecurrentPrediction r = bart::recurrent_at(m.view, utf8(features), std::vector<double>(times.begin(), times.end()), data_columns(columns, n), n,
                                                         histories(offsets, event_times, end_time), coverage, num_cores);
  return Rcpp::List::create(Rcpp::Named("records") = records_to_r(r.records), Rcpp::Named("intensity") = summary_to_r(r.intensity),
                            Rcpp::Named("cumulative") = Rcpp::List::create(Rcpp::Named("mean") = r.cumulative.mean, Rcpp::Named("lower") = r.cumulative.lower,
                                                                           Rcpp::Named("upper") = r.cumulative.upper),
                            Rcpp::Named("expected_events") = summary_to_r(r.expected_events));
}

// [[Rcpp::export]]
Rcpp::List bart_hurdle_fit_cpp(Rcpp::List columns, int n, Rcpp::NumericVector y, Rcpp::List options, Rcpp::List prior, bool log_transform, int num_cores,
                               bool background = false) {
  if (y.size() != n) {
    Rcpp::stop("y must have a value per row");
  }
  bart::HurdleOptions o = wrapper_options<bart::HurdleOptions>(options, prior);
  o.log_transform = log_transform;
  if (background) {
    const auto held = std::make_shared<const HeldColumns>(columns, n);
    const auto f = std::make_shared<bart::HurdleFit>();
    const bart::ModelSpec spec = spec_of_wrapper(o, num_cores);
    BackgroundFit fit;
    fit.work = [=, response = to_vector(y)](const std::atomic<bool>& stop, const bart::Background::Report& report, bart::ModelSpec& built) {
      *f = bart::fit_hurdle(held->data, n, response.data(), o, num_cores, report, &stop);
      built = f->zero_model.spec;
    };
    fit.to_r = [=](const bart::ModelSpec&) { return hurdle_fit_to_r(*f); };
    fit.num_iterations.assign(2, spec.num_iterations());
    return start_background(spec, fit);
  }
  return hurdle_fit_to_r(bart::fit_hurdle(data_columns(columns, n), n, y.begin(), o, num_cores, stop_on_interrupt));
}

// seed: NULL for a fresh one
// [[Rcpp::export]]
Rcpp::List bart_hurdle_predict_cpp(Rcpp::List zero_model, Rcpp::List positive_model, bool log_transform, Rcpp::CharacterVector features, Rcpp::List columns,
                                   int n, double coverage, Rcpp::RObject seed, bool keep_draws, int num_cores) {
  const RModel zero(zero_model), positive(positive_model);
  const bart::HurdlePrediction h = bart::hurdle_at(zero.view, positive.view, log_transform, utf8(features), data_columns(columns, n), n, coverage,
                                                   seed_or_fresh(seed), keep_draws, num_cores);
  const int G = zero.view.forest.num_samples;
  Rcpp::List out = Rcpp::List::create(Rcpp::Named("mean") = summary_to_r(h.mean), Rcpp::Named("pi_lower") = h.pi_lower, Rcpp::Named("pi_upper") = h.pi_upper,
                                      Rcpp::Named("prob_zero") = h.prob_zero, Rcpp::Named("positive_mean") = h.positive_mean);
  if (keep_draws) {
    out["mean_draws"] = matrix(h.draws.mean, n, G);
    out["predictive_draws"] = matrix(h.draws.predictive, n, G);
  }
  return out;
}

// Count regression (bart_log_linear.h). exposure: a number per row, or none; prior_sd: NaN for the default
// [[Rcpp::export]]
Rcpp::List bart_count_fit_cpp(Rcpp::List columns, int n, Rcpp::NumericVector y, std::vector<double> exposure, Rcpp::List options, bool negative_binomial,
                              double prior_sd, std::vector<double> dispersion_prior, int num_cores, bool background = false) {
  if (y.size() != n || dispersion_prior.size() != 2) {
    Rcpp::stop("y must have a value per row, and the prior of the dispersion two");
  }
  bart::CountOptions o = wrapper_options<bart::CountOptions>(
      options, Rcpp::List::create(Rcpp::Named("s_sq_y") = "var", Rcpp::Named("impute") = true));  // no prior of sigma^2 here
  o.negative_binomial = negative_binomial;
  o.exposure = exposure;
  o.prior_sd = prior_sd;
  o.dispersion_a = dispersion_prior[0];
  o.dispersion_b = dispersion_prior[1];
  if (background) {
    const auto held = std::make_shared<const HeldColumns>(columns, n);
    const auto f = std::make_shared<bart::CountFit>();
    const bart::ModelSpec spec = spec_of_wrapper(o, num_cores);
    BackgroundFit fit;
    fit.work = [=, response = to_vector(y)](const std::atomic<bool>& stop, const bart::Background::Report& report, bart::ModelSpec& built) {
      *f = bart::fit_count(held->data, n, response.data(), o, num_cores, report, &stop);
      built = f->model.spec;
    };
    fit.to_r = [=](const bart::ModelSpec&) { return count_fit_to_r(*f, negative_binomial); };
    fit.num_iterations = {spec.num_iterations()};
    return start_background(spec, fit);
  }
  return count_fit_to_r(bart::fit_count(data_columns(columns, n), n, y.begin(), o, num_cores, stop_on_interrupt), negative_binomial);
}

// dispersion: a number per posterior sample, or none for Poisson; exposure: a number per row, or none
// [[Rcpp::export]]
Rcpp::List bart_count_predict_cpp(Rcpp::List model, double ln_base_rate, std::vector<double> dispersion, Rcpp::CharacterVector features, Rcpp::List columns,
                                  int n, std::vector<double> exposure, double coverage, bool keep_draws, int num_cores) {
  const RModel m(model);
  const int G = m.view.forest.num_samples;
  if ((!dispersion.empty() && static_cast<int>(dispersion.size()) != G) || (!exposure.empty() && static_cast<int>(exposure.size()) != n)) {
    Rcpp::stop("there must be a dispersion per posterior sample and an exposure per row");
  }
  const bart::CountPrediction p =
      bart::count_at(m.view, ln_base_rate, dispersion.empty() ? nullptr : dispersion.data(), utf8(features), data_columns(columns, n), n,
                     exposure.empty() ? nullptr : exposure.data(), coverage, keep_draws, num_cores);
  Rcpp::List out = Rcpp::List::create(Rcpp::Named("mean") = summary_to_r(p.mean), Rcpp::Named("pi_lower") = p.pi_lower,
                                      Rcpp::Named("pi_upper") = p.pi_upper, Rcpp::Named("prob_zero") = p.prob_zero);
  if (keep_draws) {
    out["mean_draws"] = matrix(p.mean_draws, n, G);
  }
  return out;
}

// Sums or means of the rows or columns of a matrix (a vector: one column) in plain double arithmetic, the same bits on every platform (bart_summaries.h)
// [[Rcpp::export]]
Rcpp::NumericVector bart_reduce_cpp(Rcpp::NumericMatrix x, bool of_rows, bool mean, bool na_rm) {
  const std::vector<double> out = bart::reduce_matrix(x.begin(), x.nrow(), x.ncol(), of_rows, mean, na_rm);
  return Rcpp::NumericVector(out.begin(), out.end());
}

// The posterior mean, standard deviation and central interval of each row of a matrix of draws
// [[Rcpp::export]]
Rcpp::List bart_summarize_rows_cpp(Rcpp::NumericMatrix draws, double coverage, int num_cores) {
  if (!(coverage > 0 && coverage < 1)) {
    Rcpp::stop("the coverage must be in (0, 1)");
  }
  return summary_to_r(bart::summarize_rows(std::vector<double>(draws.begin(), draws.end()), draws.nrow(), draws.ncol(), coverage, num_cores));
}

// ---------------------------------------------------------------------------------------------------------------------
// The additions to the sampler of 2.3.0 (bart_augment.h): a model as bart_build_cpp builds it, with the parts that augmentation lists

namespace {

std::vector<int> optional_ints(const Rcpp::List& s, const char* name) {
  const Rcpp::RObject v = optional_setting(s, name);
  return v.isNULL() ? std::vector<int>() : Rcpp::as<std::vector<int>>(v);
}
std::vector<double> optional_doubles(const Rcpp::List& s, const char* name) {
  const Rcpp::RObject v = optional_setting(s, name);
  return v.isNULL() ? std::vector<double>() : Rcpp::as<std::vector<double>>(v);
}
double optional_double(const Rcpp::List& s, const char* name, double otherwise) {
  const Rcpp::RObject v = optional_setting(s, name);
  return v.isNULL() ? otherwise : Rcpp::as<double>(v);
}

// The prior of nonparametric errors from a list with some of its parts
bart::ErrorPrior error_prior(const Rcpp::List& l) {
  bart::ErrorPrior e;
  e.on = true;
  e.nu = optional_double(l, "nu", e.nu);
  e.q = optional_double(l, "q", e.q);
  e.mean_scale = optional_double(l, "mean_scale", e.mean_scale);
  e.largest_residual = optional_double(l, "largest_residual", e.largest_residual);
  e.lambda = optional_double(l, "lambda", e.lambda);
  e.kappa = optional_double(l, "kappa", e.kappa);
  e.concentration = optional_double(l, "concentration", e.concentration);
  e.most_clusters = optional_double(l, "most_clusters", e.most_clusters);
  e.power = optional_double(l, "power", e.power);
  e.keep_labels = optional_double(l, "keep_labels", 0) != 0;
  return e;
}

std::shared_ptr<const bart::Augmentation> augmentation(const Rcpp::List& l) {
  auto a = std::make_shared<bart::Augmentation>();
  const Rcpp::RObject linear = optional_setting(l, "linear_x");
  if (!linear.isNULL()) {
    const Rcpp::NumericMatrix m(linear);
    a->num_linear = m.ncol();
    a->linear_x.assign(m.begin(), m.end());
  }
  a->linear_prior_var = optional_double(l, "linear_prior_var", a->linear_prior_var);
  a->group = optional_ints(l, "group");
  a->num_groups = static_cast<int>(optional_double(l, "num_groups", 0));
  a->group_scale_sq = optional_double(l, "group_scale_sq", a->group_scale_sq);
  a->group_rescaling = optional_double(l, "group_rescaling", 1) != 0;
  a->upper = optional_doubles(l, "upper");
  a->level = optional_ints(l, "level");
  a->num_levels = static_cast<int>(optional_double(l, "num_levels", 0));
  a->ordinal_link = static_cast<int>(optional_double(l, "ordinal_link", 0));
  a->cloglog_prior_sd = optional_double(l, "cloglog_prior_sd", a->cloglog_prior_sd);
  a->cut_prior_var = optional_double(l, "cut_prior_var", a->cut_prior_var);
  a->variance_trees = static_cast<int>(optional_double(l, "variance_trees", 0));
  a->variance_prior_sd = optional_double(l, "variance_prior_sd", a->variance_prior_sd);
  a->variance_base = optional_double(l, "variance_base", a->variance_base);
  a->treatment = optional_doubles(l, "treatment");
  a->effect_trees = static_cast<int>(optional_double(l, "effect_trees", a->effect_trees));
  a->effect_alpha = optional_double(l, "effect_alpha", a->effect_alpha);
  a->effect_beta = optional_double(l, "effect_beta", a->effect_beta);
  a->effect_k = optional_double(l, "effect_k", a->effect_k);
  a->weights = optional_doubles(l, "weights");
  a->fixed_sigsq = optional_double(l, "fixed_sigsq", a->fixed_sigsq);
  a->quantile = optional_double(l, "quantile", a->quantile);
  const Rcpp::RObject errors = optional_setting(l, "errors");
  if (!errors.isNULL()) {
    a->errors = error_prior(Rcpp::List(errors));
  }
  return a;
}

Rcpp::List forest_to_r(const bart::ForestArrays& f, int num_trees, int p, bool classification, double y_min, double y_max) {
  Rcpp::List out = Rcpp::List::create(Rcpp::Named("num_trees") = num_trees, Rcpp::Named("p") = p, Rcpp::Named("classification") = classification,
                                      Rcpp::Named("y_min") = y_min, Rcpp::Named("y_max") = y_max, Rcpp::Named("tree_start") = f.tree_start,
                                      Rcpp::Named("split_attribute") = f.split_attribute, Rcpp::Named("value") = f.value,
                                      Rcpp::Named("left_child") = f.left_child,
                                      Rcpp::Named("missing_right") = Rcpp::RawVector(f.missing_right.begin(), f.missing_right.end()));
  if (!f.leaf_y_avg.empty()) {  // keep_leaf_y_avg
    out["leaf_y_avg"] = f.leaf_y_avg;
  }
  return out;
}


Rcpp::List augmented_fit_to_r(const bart::AugmentedFit& f) {
  Rcpp::List out = Rcpp::List::create(Rcpp::Named("num_samples") = f.num_samples, Rcpp::Named("num_linear") = f.num_linear,
                            Rcpp::Named("linear_center") = f.linear_center, Rcpp::Named("linear_scale") = f.linear_scale,
                            Rcpp::Named("num_groups") = f.num_groups, Rcpp::Named("num_levels") = f.num_levels,
                            Rcpp::Named("heteroskedastic") = f.heteroskedastic, Rcpp::Named("variance_base") = f.variance_base,
                            Rcpp::Named("has_effect_forest") = f.has_effect_forest, Rcpp::Named("draws") = f.draws,
                            Rcpp::Named("kept_sigsqs") = f.kept_sigsqs);
  if (f.ordinal_link != 0) {  // only for the cloglog link, so that the lists (and exported files) of other models stay as in 2.3.0
    out["ordinal_link"] = f.ordinal_link;
  }
  if (!std::isnan(f.quantile)) {  // likewise only for quantile models
    out["quantile"] = f.quantile;
  }
  if (f.errors.any()) {  // the same numbers as in the model file, only for nonparametric errors
    std::map<std::string, std::vector<double>> numbers;
    bart::store_error_draws(f.errors, numbers);
    out["errors"] = numbers;
  }
  return out;
}

// the AugmentedFit of a model: its forest's scale and the list augmented_fit_to_r made
bart::AugmentedFit augmented_fit(const Rcpp::List& forest, const Rcpp::List& a) {
  bart::AugmentedFit f;
  f.scale = response_scale(forest);
  f.num_samples = Rcpp::as<int>(a["num_samples"]);
  f.num_linear = Rcpp::as<int>(a["num_linear"]);
  f.linear_center = Rcpp::as<std::vector<double>>(a["linear_center"]);
  f.linear_scale = Rcpp::as<std::vector<double>>(a["linear_scale"]);
  f.num_groups = Rcpp::as<int>(a["num_groups"]);
  f.num_levels = Rcpp::as<int>(a["num_levels"]);
  f.ordinal_link = a.containsElementNamed("ordinal_link") ? Rcpp::as<int>(a["ordinal_link"]) : 0;  // absent in models of 2.3.0
  f.quantile = a.containsElementNamed("quantile") ? Rcpp::as<double>(a["quantile"]) : bart::NaN;
  f.heteroskedastic = Rcpp::as<bool>(a["heteroskedastic"]);
  f.variance_base = Rcpp::as<double>(a["variance_base"]);
  f.has_effect_forest = Rcpp::as<bool>(a["has_effect_forest"]);
  f.draws = Rcpp::as<std::vector<double>>(a["draws"]);
  f.kept_sigsqs = Rcpp::as<std::vector<double>>(a["kept_sigsqs"]);
  if (a.containsElementNamed("errors")) {
    const Rcpp::List errors(a["errors"]);
    std::map<std::string, std::vector<double>> numbers;
    for (const char* name : {"error_base", "error_concentration", "error_num_clusters", "error_clusters"}) {
      if (errors.containsElementNamed(name)) {
        numbers[name] = Rcpp::as<std::vector<double>>(errors[name]);
      }
    }
    f.errors = bart::error_draws_of(numbers, f.num_samples);
  }
  return f;
}

Rcpp::NumericVector noise_range_to_r(const bart::NoiseRange& r) {
  return Rcpp::NumericVector::create(Rcpp::Named("num_rows") = r.num_rows, Rcpp::Named("min") = r.min, Rcpp::Named("median") = r.median, Rcpp::Named("max") = r.max);
}

Rcpp::List augmented_to_r(const bart::ModelSpec& spec, int p, const bart::Augmentation& a, const bart::AugmentedModel& m) {
  bart::ModelSpec used = spec;
  used.settings.classification = m.fit.scale.classification;
  Rcpp::List out = to_r(used, p, m.result);
  out["augmented"] = augmented_fit_to_r(m.fit);
  if (m.noise_sd.num_rows > 0) {  // only of a heteroskedastic model with in_sample
    out["noise_sd"] = noise_range_to_r(m.noise_sd);
  }
  if (a.errors.keep_labels) {
    out["error_labels"] = m.fit.errors.labels;
  }
  if (a.has_second_forest()) {
    const int trees = a.variance_trees > 0 ? a.variance_trees : a.effect_trees;
    out["second_forest"] = forest_to_r(m.result.second_forest, trees, p, false, -0.5, 0.5);
  }
  return out;
}

}  // namespace

// augmentation: a list with the parts of bart::Augmentation (see bart_augment.h), on the scales given there (the linear covariates raw). The result is
// that of bart_build_cpp with "augmented" (bart::AugmentedFit) and, for a second forest, second_forest, whose predictions are the sums of its trees
// [[Rcpp::export]]
Rcpp::List bart_build_augmented_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::List augment, int num_cores,
                                    bool in_sample, bool verbose) {
  bart::ModelSpec spec = model_spec(settings);
  std::vector<int> reported(spec.num_chains, 0);
  const auto between_slices = [&](const std::vector<int>& progress) {
    Rcpp::checkUserInterrupt();
    if (!verbose) {
      return;
    }
    for (int c = 0; c < spec.num_chains; c++) {
      while (progress[c] >= reported[c] + 100) {
        reported[c] += 100;
        Rcpp::Rcout << "Iteration " << reported[c] << "/" << spec.num_iterations();
        if (spec.num_chains > 1) {
          Rcpp::Rcout << "  chain: " << c + 1;
        }
        Rcpp::Rcout << "\n";
      }
    }
  };
  const std::shared_ptr<const bart::Augmentation> a = augmentation(augment);
  const bart::AugmentedModel m = bart::build_augmented_model(
      spec, *a, std::make_shared<const bart::Predictors>(bart::Predictors::without_values(x.begin(), x.nrow(), x.ncol(), num_cores)), to_vector(y),
      in_sample ? x.begin() : nullptr, num_cores, between_slices);
  return augmented_to_r(spec, x.ncol(), *a, m);
}

// Of the posterior means of s(x) of a heteroskedastic model at some rows: num_rows, min, median and max (bart::noise_range), for summary()
// [[Rcpp::export]]
Rcpp::NumericVector bart_noise_range_cpp(Rcpp::NumericVector sd_mean) { return noise_range_to_r(bart::noise_range(to_vector(sd_mean))); }

// How well y_hat predicts the quantile of y: the mean check loss, Koenker and Machado's pseudo-R^1 and the share of the y at most y_hat
// [[Rcpp::export]]
Rcpp::List bart_quantile_errors_cpp(Rcpp::NumericVector y, Rcpp::NumericVector y_hat, double quantile) {
  if (y.size() != y_hat.size()) {
    Rcpp::stop("there must be one prediction per response");
  }
  const bart::QuantileFitErrors e = bart::quantile_fit_errors(y.begin(), y_hat.begin(), static_cast<int>(y.size()), quantile);
  return Rcpp::List::create(Rcpp::Named("check_loss") = e.check_loss, Rcpp::Named("PseudoR1") = std::isnan(e.pseudo_r1) ? NA_REAL : e.pseudo_r1,
                            Rcpp::Named("share_below") = e.share_below);
}

// The posterior of a model with additions at the rows x (see bart::augmented_posterior); second_forest: NULL or the variance forest; linear: the raw
// linear covariates (n x num_linear); group: codes, -1 for a group not in the training data
// [[Rcpp::export]]
Rcpp::List bart_augmented_posterior_cpp(Rcpp::List forest, Rcpp::RObject second_forest, Rcpp::List augmented, Rcpp::NumericMatrix x,
                                        Rcpp::NumericMatrix linear, Rcpp::IntegerVector group, bool class_draws, int num_cores) {
  const RForest f(forest);
  check_columns(f, x);
  const bart::AugmentedFit fit = augmented_fit(forest, augmented);
  std::unique_ptr<RForest> second;
  if (!second_forest.isNULL()) {
    second = std::make_unique<RForest>(Rcpp::List(second_forest));
  }
  const bart::ForestView second_view = second ? second->view() : bart::ForestView{};
  if (linear.nrow() != x.nrow() || linear.ncol() != fit.num_linear || (fit.num_groups > 0 && group.size() != x.nrow())) {
    Rcpp::stop("the linear covariates or the groups do not fit the rows");
  }
  const bart::AugmentedPosterior p = bart::augmented_posterior(f.view(), second ? &second_view : nullptr, fit, x.begin(), x.nrow(), linear.begin(),
                                                               fit.num_groups > 0 ? group.begin() : nullptr, class_draws, num_cores);
  Rcpp::List out = Rcpp::List::create(Rcpp::Named("draws") = matrix(p.draws, p.n, p.num_samples), Rcpp::Named("mean") = p.mean);
  if (!p.noise_variance.empty()) {
    out["noise_variance"] = matrix(p.noise_variance, p.n, p.num_samples);
    out["noise_sd_mean"] = p.noise_sd_mean;
  }
  if (!p.class_probs.empty()) {
    out["class_probs"] = matrix(p.class_probs, p.n, fit.num_levels);
  }
  if (!p.class_draws.empty()) {
    Rcpp::NumericVector a(p.class_draws.begin(), p.class_draws.end());
    a.attr("dim") = Rcpp::IntegerVector::create(p.n, p.num_samples, fit.num_levels);
    out["class_draws"] = a;
  }
  return out;
}

// Central intervals of mixtures of normals, a row each (see bart::mixture_intervals)
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_mixture_intervals_cpp(Rcpp::NumericMatrix means, Rcpp::NumericMatrix variances, double conf, int num_cores) {
  const std::vector<double> out = bart::mixture_intervals(std::vector<double>(means.begin(), means.end()),
                                                          std::vector<double>(variances.begin(), variances.end()), means.nrow(), means.ncol(), conf, num_cores);
  return matrix(out, means.nrow(), 2);
}

// Prediction intervals of a model with nonparametric errors (see bart::error_mixture_intervals): means, the draws of E(y | x), n x num_samples
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_error_intervals_cpp(Rcpp::List forest, Rcpp::List augmented, Rcpp::NumericMatrix means, double conf, int num_cores) {
  const bart::AugmentedFit fit = augmented_fit(forest, augmented);
  return matrix(bart::error_mixture_intervals(fit.errors, std::vector<double>(means.begin(), means.end()), means.nrow(),
                                              fit.scale.y_max - fit.scale.y_min, conf, num_cores), means.nrow(), 2);
}

// The density of nonparametric errors (see bart::error_density) at the points of grid (NULL: chosen from the draws), and their clusters
// [[Rcpp::export]]
Rcpp::List bart_error_density_cpp(Rcpp::List forest, Rcpp::List augmented, Rcpp::RObject grid, double conf, int num_cores) {
  const bart::AugmentedFit fit = augmented_fit(forest, augmented);
  const bart::ErrorDensity d = bart::error_density(fit.errors, grid.isNULL() ? std::vector<double>() : Rcpp::as<std::vector<double>>(grid),
                                                   fit.scale.y_max - fit.scale.y_min, conf, num_cores);
  const int points = static_cast<int>(d.grid.size());
  return Rcpp::List::create(Rcpp::Named("grid") = d.grid, Rcpp::Named("mean") = d.mean, Rcpp::Named("intervals") = matrix(d.intervals, points, 2),
                            Rcpp::Named("draws") = matrix(d.draws, points, fit.num_samples), Rcpp::Named("num_clusters") = fit.errors.num_clusters,
                            Rcpp::Named("concentration") = fit.errors.concentration);
}

// Models of log(y) (response_transform = "log"), with the engine's log and exp, which give the same bits everywhere: the response they are fitted to,
// [[Rcpp::export]]
Rcpp::NumericVector bart_log_response_cpp(Rcpp::NumericVector y) {
  return Rcpp::wrap(bart::log_of_response(y.begin(), static_cast<int>(y.size())));
}

// the draws of E(y | x) from those of f(x), a row per record; variances: of every draw (as many as f has), or one per column
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_response_means_cpp(Rcpp::NumericMatrix f, Rcpp::NumericVector variances) {
  const bool one_per_sample = variances.size() != f.size();
  if (one_per_sample && variances.size() != f.ncol()) {
    Rcpp::stop("there must be a variance for every draw or for every sample");
  }
  Rcpp::NumericMatrix out = Rcpp::clone(f);
  for (int s = 0; s < f.ncol(); s++) {
    if (s % 64 == 0) {
      bart::check_for_interrupt();
    }
    bart::to_response_means(out.begin() + static_cast<R_xlen_t>(s) * f.nrow(), f.nrow(), 1, variances.begin() + static_cast<R_xlen_t>(s) * (one_per_sample ? 1 : f.nrow()),
                            one_per_sample);
  }
  return out;
}

// and exp() of an interval's ends or of the response (with its dimensions)
// [[Rcpp::export]]
Rcpp::NumericVector bart_exp_cpp(Rcpp::NumericVector x) {
  Rcpp::NumericVector out = Rcpp::clone(x);
  bart::exp_in_place(out.begin(), static_cast<std::size_t>(out.size()));
  return out;
}

// The draws of the linear part and the random intercepts on the scale of the response (see bart::linear_part_draws)
// [[Rcpp::export]]
Rcpp::List bart_linear_part_cpp(Rcpp::List forest, Rcpp::List augmented) {
  const bart::AugmentedFit fit = augmented_fit(forest, augmented);
  const bart::LinearPartDraws d = bart::linear_part_draws(fit);
  return Rcpp::List::create(Rcpp::Named("beta") = matrix(d.beta, fit.num_samples, fit.num_linear),
                            Rcpp::Named("random_intercepts") = matrix(d.intercepts, fit.num_samples, fit.num_groups), Rcpp::Named("tau_sq") = d.tau_sq);
}

// The cutpoints of an ordinal model, a row per kept sample
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_cutpoints_cpp(Rcpp::List forest, Rcpp::List augmented) {
  const bart::AugmentedFit fit = augmented_fit(forest, augmented);
  return matrix(bart::cutpoint_draws(fit), fit.num_samples, fit.num_levels - 1);
}

// The treatment effects of a Bayesian causal forest at the rows x (see bart::treatment_effects); forest: the model's forest, for the scale
// [[Rcpp::export]]
Rcpp::List bart_treatment_effects_cpp(Rcpp::List forest, Rcpp::List effect_forest, Rcpp::NumericMatrix x, double conf, int num_cores) {
  const RForest f(effect_forest);
  check_columns(f, x);
  const bart::EffectPosterior e = bart::treatment_effects(f.view(), response_scale(forest), x.begin(), x.nrow(), conf, num_cores);
  const int samples = f.view().num_samples;
  return Rcpp::List::create(Rcpp::Named("cate_draws") = matrix(e.draws, x.nrow(), samples), Rcpp::Named("cate") = e.mean,
                            Rcpp::Named("ate_draws") = e.ate, Rcpp::Named("intervals") = matrix(e.intervals, x.nrow(), 2));
}

// ---------------------------------------------------------------------------------------------------------------------
// The model file (bart_model_file.h): the bytes every language writes and reads. model: kind (the code), use_missing_data,
// missing_indicators, columns (a list of name, is_factor, levels), forests (a named list of: fit, a list with forest (compact or arrays)
// and kept_sigsqs as in model_to_r; features; num_chains; seed or NULL), numbers and texts (named lists of numeric and character
// vectors). version: of a regression or classification model, 2 (compact trees) or 1 (the arrays, as the bindings of 2.2 wrote them).

namespace {

Rcpp::List named_list_or_empty(const Rcpp::List& model, const char* name) {
  const Rcpp::RObject x = optional_setting(model, name);
  return x.isNULL() ? Rcpp::List() : Rcpp::as<Rcpp::List>(x);
}

std::vector<std::string> entry_names(const Rcpp::List& x) {
  if (x.size() == 0) {
    return {};
  }
  const Rcpp::RObject names = x.names();
  if (names.isNULL()) {
    Rcpp::stop("the entries of the model must be named");
  }
  return utf8(Rcpp::CharacterVector(names));
}

bart::StoredForest stored_forest_of(const Rcpp::List& entry) {
  const Rcpp::List fit = entry["fit"];
  const Rcpp::List forest = fit["forest"];
  const RForest trees(forest);
  bart::StoredForest f;
  f.classification = Rcpp::as<bool>(forest["classification"]);
  f.num_trees = trees.num_trees;
  f.num_samples = trees.view().num_samples;
  f.forest.tree_start.assign(trees.tree_start, trees.tree_start + trees.length_tree_start);
  f.forest.split_attribute.assign(trees.split_attribute, trees.split_attribute + trees.num_nodes);
  f.forest.value.assign(trees.value, trees.value + trees.num_nodes);
  f.forest.left_child.assign(trees.left_child, trees.left_child + trees.num_nodes);
  f.forest.missing_right.assign(trees.missing_right, trees.missing_right + trees.num_nodes);
  f.y_min = Rcpp::as<double>(forest["y_min"]);
  f.y_max = Rcpp::as<double>(forest["y_max"]);
  if (!f.classification) {
    f.kept_sigsqs = Rcpp::as<std::vector<double>>(fit["kept_sigsqs"]);
  }
  f.features = utf8(Rcpp::CharacterVector(Rcpp::as<Rcpp::RObject>(entry["features"])));
  if (static_cast<int>(f.features.size()) != trees.p) {
    Rcpp::stop("the model has %d features but its trees split on %d", static_cast<int>(f.features.size()), trees.p);
  }
  f.num_chains = Rcpp::as<int>(entry["num_chains"]);
  const Rcpp::RObject seed = optional_setting(entry, "seed");
  f.has_seed = !seed.isNULL();
  f.seed = f.has_seed ? Rcpp::as<int>(seed) : 0;
  return f;
}

// A stored forest as a fit keeps it: the trees compact, as to_r() keeps those of a new fit
Rcpp::List stored_forest_to_r(const bart::StoredForest& f) {
  const std::vector<unsigned char> bytes = bart::encode_forest(f.view());
  const Rcpp::List forest = Rcpp::List::create(
      Rcpp::Named("num_trees") = f.num_trees, Rcpp::Named("p") = static_cast<int>(f.features.size()), Rcpp::Named("classification") = f.classification,
      Rcpp::Named("y_min") = f.y_min, Rcpp::Named("y_max") = f.y_max, Rcpp::Named("num_samples") = f.num_samples,
      Rcpp::Named("bytes") = Rcpp::RawVector(bytes.begin(), bytes.end()));
  // regression: the stored draws; classification: ones, as a fit has them
  const std::vector<double> sigsqs = f.classification ? std::vector<double>(f.num_samples, 1.0) : f.kept_sigsqs;
  const Rcpp::RObject seed = f.has_seed ? Rcpp::RObject(Rcpp::wrap(f.seed)) : Rcpp::RObject(R_NilValue);
  return Rcpp::List::create(
      Rcpp::Named("fit") = Rcpp::List::create(Rcpp::Named("forest") = forest, Rcpp::Named("kept_sigsqs") = sigsqs, Rcpp::Named("num_chains") = f.num_chains,
                                              Rcpp::Named("seed") = seed),
      Rcpp::Named("features") = to_r(f.features), Rcpp::Named("num_samples") = f.num_samples, Rcpp::Named("num_chains") = f.num_chains,
      Rcpp::Named("seed") = seed);
}

}  // namespace

// [[Rcpp::export]]
Rcpp::RawVector bart_model_save_cpp(Rcpp::List model, int version) {
  bart::StoredModel m;
  m.kind = static_cast<bart::ModelKind>(Rcpp::as<int>(model["kind"]));
  m.use_missing_data = Rcpp::as<bool>(model["use_missing_data"]);
  m.missing_indicators = Rcpp::as<bool>(model["missing_indicators"]);
  const Rcpp::List columns = model["columns"];
  for (R_xlen_t j = 0; j < columns.size(); j++) {
    const Rcpp::List c = columns[j];
    bart::StoredColumn column;
    column.name = utf8(STRING_ELT(c["name"], 0));
    column.is_factor = Rcpp::as<bool>(c["is_factor"]);
    const Rcpp::RObject levels = optional_setting(c, "levels");
    if (!levels.isNULL()) {
      column.levels = utf8(Rcpp::CharacterVector(levels));
    }
    m.columns.push_back(std::move(column));
  }
  const Rcpp::List forests = model["forests"];
  const std::vector<std::string> roles = entry_names(forests);
  for (R_xlen_t k = 0; k < forests.size(); k++) {
    m.forests.emplace_back(roles[k], stored_forest_of(Rcpp::as<Rcpp::List>(forests[k])));
  }
  const Rcpp::List numbers = named_list_or_empty(model, "numbers"), texts = named_list_or_empty(model, "texts");
  const std::vector<std::string> number_names = entry_names(numbers), text_names = entry_names(texts);
  for (R_xlen_t k = 0; k < numbers.size(); k++) {
    m.numbers[number_names[k]] = Rcpp::as<std::vector<double>>(numbers[k]);
  }
  for (R_xlen_t k = 0; k < texts.size(); k++) {
    m.texts[text_names[k]] = utf8(Rcpp::CharacterVector(Rcpp::as<Rcpp::RObject>(texts[k])));
  }
  const std::vector<std::uint8_t> bytes = bart::serialize_model(m, version);
  return Rcpp::RawVector(bytes.begin(), bytes.end());
}

// [[Rcpp::export]]
Rcpp::List bart_model_load_cpp(Rcpp::RawVector bytes) {
  const bart::StoredModel m = bart::deserialize_model(bytes.begin(), static_cast<std::size_t>(bytes.size()));
  Rcpp::List columns(m.columns.size());
  for (std::size_t j = 0; j < m.columns.size(); j++) {
    const bart::StoredColumn& c = m.columns[j];
    columns[j] = Rcpp::List::create(Rcpp::Named("name") = to_r({c.name}), Rcpp::Named("is_factor") = c.is_factor,
                                    Rcpp::Named("levels") = c.is_factor ? Rcpp::RObject(to_r(c.levels)) : Rcpp::RObject(R_NilValue));
  }
  Rcpp::List forests(m.forests.size()), numbers(m.numbers.size()), texts(m.texts.size());
  std::vector<std::string> roles, number_names, text_names;
  for (std::size_t k = 0; k < m.forests.size(); k++) {
    forests[k] = stored_forest_to_r(m.forests[k].second);
    roles.push_back(m.forests[k].first);
  }
  forests.names() = to_r(roles);
  std::size_t k = 0;
  for (const auto& entry : m.numbers) {
    numbers[k++] = entry.second;
    number_names.push_back(entry.first);
  }
  numbers.names() = to_r(number_names);
  k = 0;
  for (const auto& entry : m.texts) {
    texts[k++] = to_r(entry.second);
    text_names.push_back(entry.first);
  }
  texts.names() = to_r(text_names);
  return Rcpp::List::create(Rcpp::Named("version") = bart::model_file_version(bytes.begin(), static_cast<std::size_t>(bytes.size())),
                            Rcpp::Named("kind") = static_cast<int>(m.kind), Rcpp::Named("use_missing_data") = m.use_missing_data,
                            Rcpp::Named("missing_indicators") = m.missing_indicators, Rcpp::Named("columns") = columns,
                            Rcpp::Named("forests") = forests, Rcpp::Named("numbers") = numbers, Rcpp::Named("texts") = texts);
}

// ---------------------------------------------------------------------------------------------------------------------
// Multiclass classification (bart_multiclass.h)

namespace {

const char* const MULTICLASS_METHODS[] = {"sequential", "probit_independent", "probit", "logit"};

bart::MulticlassMethod multiclass_method(const std::string& name) {
  for (int m = 0; m < 4; m++) {
    if (name == MULTICLASS_METHODS[m]) {
      return static_cast<bart::MulticlassMethod>(m);
    }
  }
  Rcpp::stop("unknown multiclass method \"%s\"", name);
}

// A forest as the list R keeps (see to_r), the trees compact: a binary forest of the sequential method is on the probit scale, a utility's
// forest gives the sum of its trees itself
Rcpp::List multiclass_forest_to_r(const bart::ForestArrays& f, int num_samples, int num_trees, int p, bool classification) {
  const bart::ForestView view{num_samples, num_trees, p, f.tree_start.data(), f.split_attribute.data(), f.value.data(), f.left_child.data(),
                              f.missing_right.data()};
  const std::vector<unsigned char> bytes = bart::encode_forest(view);
  Rcpp::List out = Rcpp::List::create(
      Rcpp::Named("num_trees") = num_trees, Rcpp::Named("p") = p, Rcpp::Named("classification") = classification,
      Rcpp::Named("y_min") = classification ? 0.0 : -0.5, Rcpp::Named("y_max") = classification ? 1.0 : 0.5,
      Rcpp::Named("num_samples") = num_samples, Rcpp::Named("bytes") = Rcpp::RawVector(bytes.begin(), bytes.end()));
  if (!f.leaf_y_avg.empty()) {  // keep_leaf_y_avg
    out["leaf_y_avg"] = f.leaf_y_avg;
  }
  return out;
}

// The model held in R: a list with method, num_classes, forests, forest_class and last_class (0-based) and covariances
struct RMulticlass {
  explicit RMulticlass(const Rcpp::List& m)
      : method(multiclass_method(Rcpp::as<std::string>(m["method"]))), num_classes(Rcpp::as<int>(m["num_classes"])),
        forest_class(Rcpp::as<Rcpp::IntegerVector>(m["forest_class"])), last_class(Rcpp::as<int>(m["last_class"])) {
    const Rcpp::List forests = m["forests"];
    for (R_xlen_t k = 0; k < forests.size(); k++) {
      held.emplace_back(Rcpp::as<Rcpp::List>(forests[k]));
    }
    if (forest_class.size() != forests.size()) {
      Rcpp::stop("the multiclass model is damaged");
    }
    const Rcpp::RObject sigma = optional_setting(m, "covariances");
    if (!sigma.isNULL()) {
      covariances = Rcpp::as<Rcpp::NumericVector>(sigma);
    }
  }
  bart::MulticlassView view() const {
    bart::MulticlassView v{method, num_classes, {}, forest_class.begin(), last_class, covariances.size() > 0 ? covariances.begin() : nullptr};
    for (const RForest& f : held) {
      v.forests.push_back(f.view());
    }
    if (method == bart::MulticlassMethod::probit) {
      const std::size_t d = held.size();
      if (v.covariances == nullptr || static_cast<std::size_t>(covariances.size()) != d * d * (v.forests.empty() ? 0 : v.forests[0].num_samples)) {
        Rcpp::stop("the covariances of the multiclass model do not fit its forests");
      }
    }
    return v;
  }
  bart::MulticlassMethod method;
  int num_classes;
  std::vector<RForest> held;
  Rcpp::IntegerVector forest_class;
  int last_class;
  Rcpp::NumericVector covariances;
};

// m: the chains and draws that the model has
Rcpp::List multiclass_to_r(const bart::ModelSpec& m, const bart::MulticlassModel& r) {
  Rcpp::List forests(r.forests.size()), num_leaves(r.forests.size());
  for (std::size_t k = 0; k < r.forests.size(); k++) {
    forests[k] = multiclass_forest_to_r(r.forests[k], r.num_samples, r.num_trees, r.p, r.method == bart::MulticlassMethod::sequential);
    num_leaves[k] = Rcpp::IntegerMatrix(m.num_iterations() + 1, m.num_chains, r.num_leaves[k].begin());
  }
  Rcpp::RObject covariances = R_NilValue;
  if (!r.covariances.empty()) {
    const int d = static_cast<int>(r.forests.size());
    Rcpp::NumericVector sigmas(r.covariances.begin(), r.covariances.end());
    sigmas.attr("dim") = Rcpp::IntegerVector::create(d, d, m.num_samples);
    covariances = sigmas;
  }
  Rcpp::List out = Rcpp::List::create(Rcpp::Named("method") = MULTICLASS_METHODS[static_cast<int>(r.method)], Rcpp::Named("num_classes") = r.num_classes,
                                      Rcpp::Named("forests") = forests, Rcpp::Named("forest_class") = r.forest_class,
                                      Rcpp::Named("last_class") = r.last_class, Rcpp::Named("covariances") = covariances,
                                      Rcpp::Named("num_leaves") = num_leaves);
  if (!r.sigma22.empty()) {
    out["sigma22"] = Rcpp::NumericMatrix(m.num_iterations() + 1, m.num_chains, r.sigma22.begin());
  }
  return out;
}

}  // namespace

// background: as for bart_causal_fit_cpp
// y: the classes 0, ..., num_classes - 1. class_order (sequential; empty: 0, ..., K - 1) and reference_class (probit; -1: the last) are 0-based.
// prior: gamma_variance, phi_df and phi_scale of the prior of Sigma of the probit (each may be absent: the default)
// [[Rcpp::export]]
Rcpp::List bart_multiclass_build_cpp(Rcpp::NumericMatrix x, Rcpp::IntegerVector y, Rcpp::List settings, int num_classes, std::string method,
                                     std::vector<int> class_order, int reference_class, Rcpp::List prior, int num_cores, bool verbose,
                                     bool background = false) {
  bart::MulticlassSpec spec;
  spec.model = model_spec(settings);
  spec.num_classes = num_classes;
  spec.method = multiclass_method(method);
  spec.class_order = class_order;
  spec.reference_class = reference_class;
  const Rcpp::RObject gamma_variance = optional_setting(prior, "gamma_variance"), phi_df = optional_setting(prior, "phi_df"),
                      phi_scale = optional_setting(prior, "phi_scale");
  if (!gamma_variance.isNULL()) {
    spec.gamma_variance = Rcpp::as<double>(gamma_variance);
  }
  if (!phi_df.isNULL()) {
    spec.phi_df = Rcpp::as<double>(phi_df);
  }
  if (!phi_scale.isNULL()) {
    spec.phi_scale = Rcpp::as<double>(phi_scale);
  }
  const bart::ModelSpec& m = spec.model;
  if (background) {
    const auto r = std::make_shared<bart::MulticlassModel>();
    BackgroundFit fit;
    fit.work = [=, n = x.nrow(), p = x.ncol(), data = to_vector(x), classes = std::vector<int>(y.begin(), y.end())](
                   const std::atomic<bool>& stop, const bart::Background::Report& report, bart::ModelSpec& built) {
      *r = bart::build_multiclass(spec, data.data(), n, p, classes, num_cores, report, &stop, &built);
    };
    fit.to_r = [=](const bart::ModelSpec& built) { return multiclass_to_r(built, *r); };
    fit.num_iterations.assign(spec.method == bart::MulticlassMethod::sequential ? num_classes - 1 : 1, m.num_iterations());
    return start_background(m, fit);
  }
  std::vector<int> reported(m.num_chains, 0);
  const auto between_slices = [&](const std::vector<int>& progress) {
    Rcpp::checkUserInterrupt();
    for (int c = 0; verbose && c < static_cast<int>(progress.size()) && c < m.num_chains; c++) {
      while (progress[c] >= reported[c] + 100) {
        reported[c] += 100;
        Rcpp::Rcout << "Iteration " << reported[c] << "/" << m.num_iterations() << (m.num_chains > 1 ? "  chain: " + std::to_string(c + 1) : "") << "\n";
      }
    }
  };
  const bart::MulticlassModel r =
      bart::build_multiclass(spec, x.begin(), x.nrow(), x.ncol(), std::vector<int>(y.begin(), y.end()), num_cores, between_slices);
  return multiclass_to_r(m, r);
}

// The class probabilities at the rows of x: their posterior means (n x K) and, if asked for, their draws (n x num_samples x K)
// [[Rcpp::export]]
Rcpp::List bart_multiclass_probabilities_cpp(Rcpp::List model, Rcpp::NumericMatrix x, int num_mc, int num_cores, bool with_draws) {
  const RMulticlass m(model);
  const bart::MulticlassView v = m.view();
  for (const RForest& f : m.held) {
    check_columns(f, x);
  }
  const int num_samples = v.forests.empty() ? 0 : v.forests[0].num_samples;
  Rcpp::NumericMatrix mean(x.nrow(), m.num_classes);
  Rcpp::RObject draws_out = R_NilValue;
  double* draws = nullptr;
  if (with_draws) {
    Rcpp::NumericVector d(static_cast<R_xlen_t>(x.nrow()) * num_samples * m.num_classes);
    d.attr("dim") = Rcpp::IntegerVector::create(x.nrow(), num_samples, m.num_classes);
    draws = d.begin();
    draws_out = d;
  }
  bart::multiclass_probabilities(v, x.begin(), x.nrow(), num_mc, num_cores, draws, mean.begin());
  return Rcpp::List::create(Rcpp::Named("mean") = mean, Rcpp::Named("draws") = draws_out);
}

// y: the classes 0, ..., K - 1; prob: n x K
// [[Rcpp::export]]
Rcpp::List bart_multiclass_errors_cpp(Rcpp::IntegerVector y, Rcpp::NumericMatrix prob) {
  if (y.size() != prob.nrow()) {
    Rcpp::stop("the classes and the probabilities have different numbers of rows");
  }
  const bart::MulticlassErrors e = bart::multiclass_errors(y.begin(), prob.begin(), prob.nrow(), prob.ncol());
  return Rcpp::List::create(Rcpp::Named("counts") = Rcpp::IntegerMatrix(prob.ncol(), prob.ncol(), e.counts.begin()),
                            Rcpp::Named("misclassified") = e.misclassified, Rcpp::Named("brier_score") = e.brier,
                            Rcpp::Named("log_loss") = e.log_loss);
}

// draws: n x num_samples x K; the intervals n x 2 x K
// [[Rcpp::export]]
Rcpp::NumericVector bart_multiclass_intervals_cpp(Rcpp::NumericVector draws, double coverage, int num_cores) {
  const Rcpp::IntegerVector dim = draws.attr("dim");
  if (dim.size() != 3) {
    Rcpp::stop("the draws must be an n x num_samples x K array");
  }
  Rcpp::NumericVector out(static_cast<R_xlen_t>(dim[0]) * 2 * dim[2]);
  out.attr("dim") = Rcpp::IntegerVector::create(dim[0], 2, dim[2]);
  bart::multiclass_intervals(draws.begin(), dim[0], dim[1], dim[2], coverage, num_cores, out.begin());
  return out;
}

// ---------------------------------------------------------------------------------------------------------------------
// Bayesian causal forests in the causal wrapper, and survival curves of accelerated failure time fits (bart_wrappers.h)

namespace {

Rcpp::List causal_summaries_to_r(const bart::CausalFit& f, int n, int G) {
  std::vector<double> d(f.ate_draws);
  d.insert(d.end(), f.att_draws.begin(), f.att_draws.end());
  d.insert(d.end(), f.atc_draws.begin(), f.atc_draws.end());
  return Rcpp::List::create(Rcpp::Named("effects") = effects_to_r(f.effects, n), Rcpp::Named("sd_factual") = f.sd_factual,
                            Rcpp::Named("sd_counterfactual") = f.sd_counterfactual,
                            Rcpp::Named("flagged") = Rcpp::LogicalVector(f.flagged.begin(), f.flagged.end()), Rcpp::Named("num_flagged") = f.num_flagged,
                            Rcpp::Named("average_draws") = matrix(d, G, 3), Rcpp::Named("estimates") = matrix(f.estimates, 3, 4),
                            Rcpp::Named("num_averaged") = f.num_averaged);
}

}  // namespace

// mu: a list with the mu forest (forest) and its kept_sigsqs; effect: the effect forest; x: the rows of the mu forest's model matrix
// [[Rcpp::export]]
Rcpp::List bart_causal_bcf_cpp(Rcpp::List mu, Rcpp::List effect, Rcpp::NumericMatrix x, Rcpp::NumericVector treatment, Rcpp::List causal,
                               int num_cores) {
  if (treatment.size() != x.nrow()) {
    Rcpp::stop("treatment must have a value per row");
  }
  const RModel m(mu);
  const RForest e(effect);
  bart::CausalOptions o;
  o.overlap_rule = Rcpp::as<std::string>(causal["overlap_rule"]) == "chisq" ? bart::OverlapRule::chisq : bart::OverlapRule::sd;
  o.overlap_cut = Rcpp::as<double>(causal["overlap_cut"]);
  o.exclude_flagged = Rcpp::as<bool>(causal["exclude_flagged"]);
  o.coverage = Rcpp::as<double>(causal["coverage"]);
  check_columns(m.forest, x);
  const bart::CausalFit f = bart::causal_from_bcf(m.view, e.view(), x.begin(), x.nrow(), treatment.begin(), o, num_cores);
  return causal_summaries_to_r(f, x.nrow(), m.view.forest.num_samples);
}

// [[Rcpp::export]]
Rcpp::List bart_bcf_causal_effects_cpp(Rcpp::List mu, Rcpp::List effect, Rcpp::NumericMatrix x, double coverage, int num_cores) {
  const RModel m(mu);
  const RForest e(effect);
  check_columns(m.forest, x);
  return effects_to_r(bart::bcf_causal_effects(m.view, e.view(), x.begin(), x.nrow(), coverage, num_cores), x.nrow());
}

// means, variances: n x G (augmented_posterior's draws and noise_variance); horizon: NA for the last time
// [[Rcpp::export]]
Rcpp::List bart_aft_curves_cpp(Rcpp::NumericMatrix means, Rcpp::NumericMatrix variances, Rcpp::NumericVector times, bool log_scale, double horizon,
                               double coverage, int num_cores) {
  if (means.nrow() != variances.nrow() || means.ncol() != variances.ncol()) {
    Rcpp::stop("the means and variances must have the same shape");
  }
  const int n = means.nrow(), G = means.ncol(), K = static_cast<int>(times.size());
  const bart::EventCurves e = bart::aft_curves(std::vector<double>(means.begin(), means.end()), std::vector<double>(variances.begin(), variances.end()), n, G,
                                               std::vector<double>(times.begin(), times.end()), log_scale, std::isnan(horizon) ? bart::NaN : horizon, coverage,
                                               num_cores);
  return Rcpp::List::create(
      Rcpp::Named("survival_mean") = matrix(e.survival_mean, K, n), Rcpp::Named("survival_lower") = matrix(e.survival_lower, K, n),
      Rcpp::Named("survival_upper") = matrix(e.survival_upper, K, n), Rcpp::Named("rmst") = matrix(e.rmst, n, G), Rcpp::Named("median") = matrix(e.median, n, G),
      Rcpp::Named("median_estimate") = e.median_estimate, Rcpp::Named("median_lower") = e.median_lower, Rcpp::Named("median_upper") = e.median_upper,
      Rcpp::Named("average_survival") = matrix(e.average_survival, K, G), Rcpp::Named("average_rmst") = matrix(e.average_rmst, 1, G));
}

namespace {

// The spec of a multiclass model as bart_multiclass_build_cpp takes it (without the prior of Sigma, which stays the default)
bart::MulticlassSpec multiclass_spec(const Rcpp::List& settings, int num_classes, const std::string& method, const std::vector<int>& class_order,
                                     int reference_class) {
  bart::MulticlassSpec spec;
  spec.model = model_spec(settings);
  spec.num_classes = num_classes;
  spec.method = multiclass_method(method);
  spec.class_order = class_order;
  spec.reference_class = reference_class;
  return spec;
}

bart::MulticlassLoss multiclass_loss(int code) {
  if (code < 0 || code > 2) {
    Rcpp::stop("unknown multiclass loss");
  }
  return static_cast<bart::MulticlassLoss>(code);
}

Rcpp::NumericMatrix multiclass_cv_errors_to_r(const std::vector<bart::MulticlassErrors>& e) {
  Rcpp::NumericMatrix out(static_cast<int>(e.size()), 3);
  for (std::size_t g = 0; g < e.size(); g++) {
    out(g, 0) = e[g].brier;
    out(g, 1) = e[g].log_loss;
    out(g, 2) = e[g].misclassified;
  }
  Rcpp::colnames(out) = Rcpp::CharacterVector::create("brier_score", "log_loss", "misclassification_error");
  return out;
}

}  // namespace

// Out-of-fold errors of every setting (a list of settings lists): a matrix with a row per setting and the columns brier_score, log_loss and
// misclassification_error. folds: 1, ..., F
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_multiclass_cross_validate_cpp(Rcpp::NumericMatrix x, Rcpp::IntegerVector y, Rcpp::List settings, int num_classes,
                                                       std::string method, std::vector<int> class_order, int reference_class,
                                                       std::vector<int> folds, int num_mc, int num_cores) {
  if (settings.size() < 1) {
    Rcpp::stop("no settings to cross-validate");
  }
  const bart::MulticlassSpec spec = multiclass_spec(Rcpp::as<Rcpp::List>(settings[0]), num_classes, method, class_order, reference_class);
  std::vector<bart::ModelSpec> specs;
  for (R_xlen_t g = 0; g < settings.size(); g++) {
    specs.push_back(model_spec(Rcpp::as<Rcpp::List>(settings[g])));
  }
  const auto between_slices = [](const std::vector<int>&) { Rcpp::checkUserInterrupt(); };
  const std::vector<bart::MulticlassErrors> e = bart::multiclass_cross_validate(spec, specs, x.begin(), x.nrow(), x.ncol(),
                                                                                std::vector<int>(y.begin(), y.end()), folds, num_mc, num_cores, between_slices);
  return multiclass_cv_errors_to_r(e);
}

// The losses (0: Brier, 1: log loss, 2: misclassification) of models fit with the columns (0-based; none: the classes) permuted
// [[Rcpp::export]]
Rcpp::NumericVector bart_multiclass_permuted_losses_cpp(Rcpp::NumericMatrix x, Rcpp::IntegerVector y, Rcpp::List settings, int num_classes,
                                                        std::string method, std::vector<int> class_order, int reference_class,
                                                        std::vector<int> columns, int num_permutations, int loss, int num_mc, int num_cores,
                                                        bool verbose) {
  const bart::MulticlassSpec spec = multiclass_spec(settings, num_classes, method, class_order, reference_class);
  const auto between_slices = [](const std::vector<int>&) { Rcpp::checkUserInterrupt(); };
  // the same call as the bindings make, so the losses are the same in every language; verbose: a line when it is done
  const std::vector<double> out = bart::multiclass_permuted_losses(spec, x.begin(), x.nrow(), x.ncol(), std::vector<int>(y.begin(), y.end()),
                                                                   columns, num_permutations, multiclass_loss(loss), num_mc, num_cores, between_slices);
  if (verbose) {
    Rcpp::Rcout << num_permutations << " permuted models fit\n";
  }
  return Rcpp::NumericVector(out.begin(), out.end());
}

// The class probabilities averaged over the rows of x with column (0-based) set to each value: values x num_samples x K
// [[Rcpp::export]]
Rcpp::NumericVector bart_multiclass_partial_dependence_cpp(Rcpp::List model, Rcpp::NumericMatrix x, int column, std::vector<double> values,
                                                           int num_mc, int num_cores) {
  const RMulticlass m(model);
  for (const RForest& f : m.held) {
    check_columns(f, x);
  }
  const bart::MulticlassView v = m.view();
  const std::vector<double> pd = bart::multiclass_partial_dependence(v, x.begin(), x.nrow(), column, values, num_mc, num_cores);
  Rcpp::NumericVector out(pd.begin(), pd.end());
  out.attr("dim") = Rcpp::IntegerVector::create(static_cast<int>(values.size()), v.forests.empty() ? 0 : v.forests[0].num_samples, m.num_classes);
  return out;
}

// Prediction on a GPU (bart_gpu.h)
// [[Rcpp::export]]
void bart_set_gpu_cpp(std::string choice) { bart::use_gpu(choice); }

// [[Rcpp::export]]
std::string bart_gpu_status_cpp() { return bart::gpu_status(); }

// [[Rcpp::export]]
Rcpp::List bart_gpu_devices_cpp() {
  const std::vector<bart::GpuDevice> devices = bart::gpu_devices();
  const R_xlen_t n = static_cast<R_xlen_t>(devices.size());
  Rcpp::CharacterVector name(n), vendor(n), backend(n), precision(n);
  Rcpp::LogicalVector integrated(n);
  Rcpp::NumericVector memory(n);
  for (R_xlen_t i = 0; i < n; i++) {
    const bart::GpuDevice& d = devices[i];
    name[i] = d.name;
    vendor[i] = d.vendor;
    backend[i] = d.backend;
    precision[i] = d.has_double ? "double" : "single";
    integrated[i] = d.integrated;
    memory[i] = d.memory;
  }
  return Rcpp::List::create(Rcpp::Named("name") = name, Rcpp::Named("vendor") = vendor, Rcpp::Named("backend") = backend, Rcpp::Named("precision") = precision,
                            Rcpp::Named("integrated") = integrated, Rcpp::Named("memory") = memory);
}

// ---------------------------------------------------------------------------------------------------------------------
// Many ordinal models (bart_ordinal.h). augment: as for bart_build_augmented_cpp, with the raw linear covariates

namespace {

bart::OrdinalData ordinal_data(const Rcpp::NumericMatrix& x, const Rcpp::List& augment, int num_cores) {
  return {std::make_shared<const bart::Predictors>(std::vector<double>(x.begin(), x.end()), x.nrow(), x.ncol(), num_cores), *augmentation(augment)};
}

Rcpp::NumericVector array_to_r(const std::vector<double>& x, int rows, int cols, int slices) {
  Rcpp::NumericVector out(x.begin(), x.end());
  out.attr("dim") = Rcpp::IntegerVector::create(rows, cols, slices);
  return out;
}

bart::OrdinalLoss ordinal_loss(const std::string& name) {
  using Loss = bart::OrdinalLoss;
  return name == "RPS" ? Loss::ranked_probability_score : name == "Brier" ? Loss::brier : name == "Log" ? Loss::log : Loss::misclassified;
}

}  // namespace

// level: 0-based. The ranked probability score, the Brier score, the log loss and the share misclassified of class probabilities (n x K)
// [[Rcpp::export]]
Rcpp::NumericVector bart_ordinal_errors_cpp(Rcpp::IntegerVector level, Rcpp::NumericMatrix prob) {
  if (level.size() != prob.nrow()) {
    Rcpp::stop("every row of probabilities needs a level");
  }
  const bart::OrdinalErrors e = bart::ordinal_errors(level.begin(), prob.begin(), prob.nrow(), prob.ncol());
  return Rcpp::NumericVector::create(Rcpp::Named("RPS") = e.ranked_probability_score, Rcpp::Named("Brier") = e.brier, Rcpp::Named("Log") = e.log_loss,
                                     Rcpp::Named("misclassification") = e.misclassified);
}

// grid: a matrix with the columns k, alpha and the number of trees. The out-of-fold class probabilities, n x K x points
// [[Rcpp::export]]
Rcpp::NumericVector bart_ordinal_cross_validate_cpp(Rcpp::NumericMatrix x, Rcpp::List settings, Rcpp::List augment, std::vector<int> fold, int num_folds,
                                                    Rcpp::NumericMatrix grid, int num_cores, bool verbose) {
  std::vector<bart::OrdinalGridPoint> points;
  for (int g = 0; g < grid.nrow(); g++) {
    points.push_back({grid(g, 0), grid(g, 1), static_cast<int>(grid(g, 2))});
  }
  const bart::OrdinalData data = ordinal_data(x, augment, num_cores);
  return array_to_r(bart::ordinal_cross_validate(model_spec(settings), data, fold, num_folds, points, num_cores, dots(verbose)), x.nrow(), data.parts.num_levels,
                    grid.nrow());
}

// ranges and the result: as for bart_search_hyperparameters_cpp
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_ordinal_search_cpp(Rcpp::NumericMatrix x, Rcpp::List settings, Rcpp::List augment, std::vector<int> fold, int num_folds,
                                            Rcpp::NumericMatrix ranges, std::string method, int budget, std::string loss, int seed, int num_cores,
                                            bool verbose) {
  return trials_to_r(bart::ordinal_search_hyperparameters(model_spec(settings), ordinal_data(x, augment, num_cores), fold, num_folds,
                                                          hyperparameter_ranges(ranges), search_method(method), budget, ordinal_loss(loss), seed, num_cores,
                                                          dots(verbose)));
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_ordinal_replicate_inclusion_cpp(Rcpp::NumericMatrix x, Rcpp::List settings, Rcpp::List augment, int num_models, bool count_trees,
                                                         int num_cores, bool verbose) {
  return matrix(bart::ordinal_replicate_inclusion(model_spec(settings), ordinal_data(x, augment, num_cores), num_models, count_trees, num_cores,
                                                  dots(verbose)), num_models, x.ncol());
}

// [[Rcpp::export]]
Rcpp::IntegerVector bart_ordinal_replicate_interactions_cpp(Rcpp::NumericMatrix x, Rcpp::List settings, Rcpp::List augment, int num_models, int num_cores,
                                                            bool verbose) {
  Rcpp::IntegerVector counts = Rcpp::wrap(
      bart::ordinal_replicate_interactions(model_spec(settings), ordinal_data(x, augment, num_cores), num_models, num_cores, dots(verbose)));
  counts.attr("dim") = Rcpp::IntegerVector::create(x.ncol(), x.ncol(), num_models);
  return counts;
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_ordinal_permuted_inclusion_cpp(Rcpp::NumericMatrix x, Rcpp::List settings, Rcpp::List augment, int num_for_average, int num_permuted,
                                                        int num_cores, bool verbose) {
  return matrix(bart::ordinal_permuted_inclusion(model_spec(settings), ordinal_data(x, augment, num_cores), num_for_average, num_permuted, num_cores,
                                                 dots(verbose)), num_permuted + 1, x.ncol());
}

// predictors, linear (0-based) and groups are permuted together; without any the response is
// [[Rcpp::export]]
Rcpp::NumericVector bart_ordinal_permuted_losses_cpp(Rcpp::NumericMatrix x, Rcpp::List settings, Rcpp::List augment, std::vector<int> predictors,
                                                     std::vector<int> linear, bool groups, int num_permuted, double stop_alpha, double limit, int num_cores,
                                                     bool verbose) {
  return Rcpp::wrap(bart::ordinal_permuted_losses(model_spec(settings), ordinal_data(x, augment, num_cores), {predictors, linear, groups}, num_permuted,
                                                  num_cores, dots(verbose), bart::permutation_stop_after(stop_alpha, num_permuted), limit));
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_ordinal_cross_validate_selection_cpp(Rcpp::NumericMatrix x, Rcpp::List settings_permuted, Rcpp::List settings_final,
                                                              Rcpp::List augment, std::vector<int> fold, int num_folds, int num_for_average, int num_permuted,
                                                              double alpha, int num_cores, bool verbose) {
  bart::SelectionCvSettings s;
  s.permuted = model_spec(settings_permuted);
  s.final = model_spec(settings_final);
  s.num_for_average = num_for_average;
  s.num_permuted = num_permuted;
  s.alpha = alpha;
  return matrix(bart::ordinal_cross_validate_selection(s, ordinal_data(x, augment, num_cores), fold, num_folds, num_cores, dots(verbose)), num_folds, 3);
}

// column (0-based) of x or linear_column of the linear covariates (the other -1) is set to every value. probabilities: values x num_samples x K; latent:
// values x num_samples
// [[Rcpp::export]]
Rcpp::List bart_ordinal_partial_dependence_cpp(Rcpp::List forest, Rcpp::List augmented, Rcpp::NumericMatrix x, Rcpp::NumericMatrix linear,
                                               Rcpp::IntegerVector group, int column, int linear_column, std::vector<int> zeroed, std::vector<double> values,
                                               double prop_data, int seed, int num_cores) {
  const RForest f(forest);
  check_columns(f, x);
  const bart::AugmentedFit fit = augmented_fit(forest, augmented);
  if (linear.nrow() != x.nrow() || linear.ncol() != fit.num_linear || (fit.num_groups > 0 && group.size() != x.nrow())) {
    Rcpp::stop("the linear covariates or the groups do not fit the rows");
  }
  const bart::OrdinalPartialDependence pd = bart::ordinal_partial_dependence(f.view(), fit, x.begin(), x.nrow(), linear.begin(), group.begin(), column,
                                                                             linear_column, zeroed, values, prop_data, seed, num_cores);
  const int num_values = static_cast<int>(values.size());
  Rcpp::NumericVector probabilities(pd.probabilities.begin(), pd.probabilities.end());
  probabilities.attr("dim") = Rcpp::IntegerVector::create(num_values, fit.num_samples, fit.num_levels);
  return Rcpp::List::create(Rcpp::Named("probabilities") = probabilities, Rcpp::Named("latent") = matrix(pd.latent, num_values, fit.num_samples));
}

namespace {

Rcpp::List soft_to_r(const bart::ModelSpec& spec, const bart::soft::SoftModelResult& r) {
  const int rows = spec.num_iterations() + 1;
  Rcpp::RawVector mh_record(r.mh_record.begin(), r.mh_record.end());
  mh_record.attr("dim") = Rcpp::IntegerVector::create(rows, spec.settings.num_trees, spec.num_chains);
  Rcpp::List out = Rcpp::List::create(
      Rcpp::Named("forest") = Rcpp::List::create(
          Rcpp::Named("soft") = true, Rcpp::Named("num_trees") = spec.settings.num_trees, Rcpp::Named("p") = r.forest.unit.p(),
          Rcpp::Named("classification") = false, Rcpp::Named("y_min") = r.scale.y_min, Rcpp::Named("y_max") = r.scale.y_max,
          Rcpp::Named("num_samples") = spec.num_samples, Rcpp::Named("soft_tree_start") = r.forest.tree_start,
          Rcpp::Named("soft_split_attribute") = r.forest.split_attribute, Rcpp::Named("soft_value") = r.forest.value,
          Rcpp::Named("soft_left_child") = r.forest.left_child, Rcpp::Named("bandwidth") = r.forest.bandwidth,
          Rcpp::Named("knots") = Rcpp::wrap(r.forest.unit.knots), Rcpp::Named("levels") = Rcpp::wrap(r.forest.unit.levels)),
      Rcpp::Named("sigsqs") = Rcpp::NumericMatrix(rows, spec.num_chains, r.sigsqs.begin()), Rcpp::Named("kept_sigsqs") = r.kept_sigsqs,
      Rcpp::Named("num_leaves") = Rcpp::IntegerMatrix(rows, spec.num_chains, r.num_leaves.begin()), Rcpp::Named("mh_record") = mh_record,
      Rcpp::Named("in_sample_mean") = r.in_sample_mean, Rcpp::Named("bandwidth_acceptance") = r.bandwidth_acceptance);
  if (!r.ks.empty()) {
    out["ks"] = Rcpp::NumericMatrix(rows, spec.num_chains, r.ks.begin());
  }
  if (!r.split_probs.empty()) {
    out["split_probs"] = r.split_probs;
    out["split_concentrations"] = Rcpp::NumericMatrix(rows, spec.num_chains, r.concentrations.begin());
  }
  return out;
}

}  // namespace

// Soft trees (bart_soft.h), a prototype for regression. soft: bandwidth_mean, and what only the checks of the sampler set; background: as for
// bart_causal_fit_cpp
// [[Rcpp::export]]
Rcpp::List bart_soft_build_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::List soft, int num_cores, bool in_sample, bool verbose,
                               bool background = false) {
  const bart::ModelSpec spec = model_spec(settings);
  bart::soft::SoftSettings s;
  s.bandwidth_mean = Rcpp::as<double>(soft["bandwidth_mean"]);
  const auto flag = [&](const char* name, bool otherwise) {
    const Rcpp::RObject given = optional_setting(soft, name);
    return given.isNULL() ? otherwise : Rcpp::as<bool>(given);
  };
  s.sample_bandwidth = flag("sample_bandwidth", true);
  s.quantile_scale = flag("quantile_scale", true);
  s.prior_only = flag("prior_only", false);
  const Rcpp::RObject sigsq = optional_setting(soft, "fixed_sigsq");
  s.fixed_sigsq = sigsq.isNULL() ? bart::NaN : Rcpp::as<double>(sigsq);
  if (background) {
    const auto r = std::make_shared<bart::soft::SoftModelResult>();
    BackgroundFit fit;
    fit.work = [=, n = x.nrow(), p = x.ncol(), data = to_vector(x), response = to_vector(y)](
                   const std::atomic<bool>& stop, const bart::Background::Report& report, bart::ModelSpec& built) {
      *r = bart::soft::build_soft_model(spec, s, data.data(), n, p, response, in_sample, num_cores, report, &stop, &built);
    };
    fit.to_r = [=](const bart::ModelSpec& built) { return soft_to_r(built, *r); };
    fit.num_iterations = {spec.num_iterations()};
    return start_background(spec, fit);
  }
  int reported = 0;
  const auto between_slices = [&](const std::vector<int>& progress) {
    Rcpp::checkUserInterrupt();
    for (; verbose && progress[0] >= reported + 100; reported += 100) {
      Rcpp::Rcout << "Iteration " << reported + 100 << "/" << spec.num_iterations() << (spec.num_chains > 1 ? "  (chain 1)" : "") << "\n";
    }
  };
  const bart::soft::SoftModelResult r = bart::soft::build_soft_model(spec, s, x.begin(), x.nrow(), x.ncol(), to_vector(y), in_sample, num_cores, between_slices);
  return soft_to_r(spec, r);
}

// n x num_samples draws of f(x), or with mean_only their means (n x 1)
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_soft_posterior_cpp(Rcpp::List forest, Rcpp::NumericMatrix x, bool mean_only, int num_cores) {
  bart::soft::SoftForest f;
  f.num_trees = Rcpp::as<int>(forest["num_trees"]);
  f.tree_start = Rcpp::as<std::vector<int>>(forest["soft_tree_start"]);
  f.split_attribute = Rcpp::as<std::vector<int>>(forest["soft_split_attribute"]);
  f.value = Rcpp::as<std::vector<double>>(forest["soft_value"]);
  f.left_child = Rcpp::as<std::vector<int>>(forest["soft_left_child"]);
  f.bandwidth = Rcpp::as<std::vector<double>>(forest["bandwidth"]);
  f.unit.knots = Rcpp::as<std::vector<std::vector<double>>>(forest["knots"]);
  f.unit.levels = Rcpp::as<std::vector<std::vector<double>>>(forest["levels"]);
  if (x.ncol() != f.unit.p()) {
    Rcpp::stop("the data have %d columns but the model was built on %d", x.ncol(), f.unit.p());
  }
  f.validate();
  Rcpp::NumericMatrix out(Rcpp::no_init(x.nrow(), mean_only ? 1 : f.num_samples()));
  bart::soft::predict_soft(f, response_scale(forest), x.begin(), x.nrow(), num_cores, mean_only ? nullptr : out.begin(), mean_only ? out.begin() : nullptr);
  return out;
}

// n x 2 intervals from a matrix of draws of f(x), without a forest: credible ones, or with the draws of sigma^2 those of a new response
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_intervals_of_draws_cpp(Rcpp::NumericMatrix draws, Rcpp::RObject sigsqs, double coverage, int num_samples, Rcpp::RObject seed,
                                                int num_cores) {
  const int n = draws.nrow(), num_draws = draws.ncol();
  Rcpp::NumericMatrix intervals(n, 2);
  const bart::DrawsOfRows rows = bart::draws_in_matrix(draws.begin(), n, num_draws);
  if (sigsqs.isNULL()) {
    bart::credible_intervals(rows, n, num_draws, coverage, num_cores, intervals.begin());
    return intervals;
  }
  const Rcpp::NumericVector s = Rcpp::as<Rcpp::NumericVector>(sigsqs);
  if (s.size() != num_draws) {
    Rcpp::stop("there must be one sigma^2 draw per posterior draw");
  }
  bart::prediction_intervals(rows, n, num_draws, s.begin(), coverage, num_samples, seed_or_fresh(seed), num_cores, intervals.begin());
  return intervals;
}

// ---------------------------------------------------------------------------------------------------------------------
// Checks of what a model predicts (bart_checks.h), and its predictions of the folds of its training data (bart_held_out.h)

namespace {

Rcpp::NumericVector test_to_r(const bart::CheckTest& t) {
  return Rcpp::NumericVector::create(Rcpp::Named("statistic") = t.statistic, Rcpp::Named("df") = t.df, Rcpp::Named("p_value") = t.p_value);
}

Rcpp::List scores_to_r(const bart::PredictiveScores& s) {
  return Rcpp::List::create(Rcpp::Named("below") = s.below, Rcpp::Named("at_most") = s.at_most, Rcpp::Named("ln_density") = s.ln_density,
                            Rcpp::Named("covariance") = s.covariance);
}

Rcpp::List held_out_to_r(const bart::HeldOut& h, int n, int num_times) {
  return Rcpp::List::create(Rcpp::Named("scores") = scores_to_r(h.scores), Rcpp::Named("mean") = h.mean,
                            Rcpp::Named("replicates") = matrix(h.replicates, n, h.num_replicates), Rcpp::Named("survival") = matrix(h.survival, n, num_times),
                            Rcpp::Named("hazard") = h.cumulative_hazard, Rcpp::Named("hazard_variance") = h.hazard_variance);
}

bart::HeldOutOptions held_out_options(const std::vector<int>& fold, int num_folds, int num_replicates, int seed, const std::vector<double>& times) {
  bart::HeldOutOptions o;
  o.fold = fold;
  o.num_folds = num_folds;
  o.num_replicates = num_replicates;
  o.seed = seed;
  o.times = times;
  return o;
}

}  // namespace

// The calibration of the probabilities of outcomes (0 or 1): groups, calibration error and tests. draws: for new data, the posterior draws of the probabilities; else no columns
// [[Rcpp::export]]
Rcpp::List bart_probability_calibration_cpp(Rcpp::NumericVector prob, Rcpp::NumericVector outcome, int num_bins, double conf, Rcpp::NumericMatrix draws) {
  if (prob.size() != outcome.size() || (draws.ncol() > 0 && draws.nrow() != prob.size())) {
    Rcpp::stop("there must be one probability per outcome");
  }
  const bart::ProbabilityCalibration c = bart::probability_calibration(prob.begin(), outcome.begin(), static_cast<int>(prob.size()), num_bins, conf,
                                                                       draws.ncol() > 0 ? draws.begin() : nullptr, draws.ncol());
  return Rcpp::List::create(Rcpp::Named("bins") = Rcpp::DataFrame::create(Rcpp::Named("predicted") = c.predicted, Rcpp::Named("observed") = c.observed,
                                                                           Rcpp::Named("lower") = c.lower, Rcpp::Named("upper") = c.upper, Rcpp::Named("n") = c.count),
                            Rcpp::Named("error") = c.error, Rcpp::Named("location") = test_to_r(c.location), Rcpp::Named("spread") = test_to_r(c.spread));
}

// The predictive distributions at the responses: mixtures of normals (variances: n x G, or 1 x G for one per draw; upper: of censored responses, or none). joint: also
// the covariance of the statistics of their tests, for new data
// [[Rcpp::export]]
Rcpp::List bart_normal_scores_cpp(Rcpp::NumericMatrix means, Rcpp::NumericMatrix variances, std::vector<double> y, std::vector<double> upper, int num_cores, bool joint) {
  return scores_to_r(bart::normal_scores(to_vector(means), to_vector(variances), y, upper, means.ncol(), num_cores, joint));
}

// with nonparametric errors
// [[Rcpp::export]]
Rcpp::List bart_error_scores_cpp(Rcpp::List forest, Rcpp::List augmented, Rcpp::NumericMatrix means, std::vector<double> y, int num_cores, bool joint) {
  const bart::AugmentedFit fit = augmented_fit(forest, augmented);
  return scores_to_r(bart::error_mixture_scores(fit.errors, to_vector(means), y, fit.scale.y_max - fit.scale.y_min, num_cores, joint));
}

// of counts (dispersion: one per draw, or none for Poisson)
// [[Rcpp::export]]
Rcpp::List bart_count_scores_cpp(Rcpp::NumericMatrix means, std::vector<double> dispersion, std::vector<double> y, int num_cores, bool joint) {
  return scores_to_r(bart::count_scores(to_vector(means), dispersion, y, means.ncol(), num_cores, joint));
}

// and of the two-part model
// [[Rcpp::export]]
Rcpp::List bart_hurdle_scores_cpp(Rcpp::List zero_model, Rcpp::List positive_model, bool log_transform, Rcpp::CharacterVector features, Rcpp::List columns,
                                  int n, std::vector<double> y, int num_cores, bool joint) {
  const RModel zero(zero_model), positive(positive_model);
  return scores_to_r(bart::hurdle_scores_at(zero.view, positive.view, log_transform, utf8(features), data_columns(columns, n), n, y, num_cores, joint));
}

// Out-of-fold predictions of a regression or binary classification model. augment: as for bart_build_augmented_cpp, or an empty list; soft_bandwidth: NA for hard splits;
// num_replicates: 0 for none; times: of survival, or none
// [[Rcpp::export]]
Rcpp::List bart_held_out_cpp(Rcpp::NumericMatrix x, std::vector<double> y, Rcpp::List settings, Rcpp::List prior, Rcpp::List augment,
                             bool log_response, double soft_bandwidth, std::vector<int> fold, int num_folds, int num_replicates, int seed, std::vector<double> times,
                             bool log_time, int num_cores, bool verbose) {
  bart::HeldOutData data;
  data.x = predictors(x, num_cores);
  data.y = y;
  data.prior_variance = prior_variance(prior);
  data.parts = *augmentation(augment);
  data.log_response = log_response;
  data.soft_bandwidth = ISNAN(soft_bandwidth) ? bart::NaN : soft_bandwidth;
  bart::HeldOutOptions o = held_out_options(fold, num_folds, num_replicates, seed, times);
  o.log_time = log_time;
  return held_out_to_r(bart::held_out(model_spec(settings), data, o, num_cores, dots(verbose)), x.nrow(), static_cast<int>(times.size()));
}

// of a multiclass model: the class probabilities, n x K
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_multiclass_held_out_cpp(Rcpp::NumericMatrix x, std::vector<int> y, Rcpp::List settings, int num_classes, std::string method,
                                                 std::vector<int> class_order, int reference_class, std::vector<int> fold, int num_mc, int num_cores) {
  const auto between_slices = [](const std::vector<int>&) { Rcpp::checkUserInterrupt(); };
  return matrix(bart::multiclass_held_out(multiclass_spec(settings, num_classes, method, class_order, reference_class), x.begin(), x.nrow(), x.ncol(), y, fold,
                                          num_mc, num_cores, between_slices), x.nrow(), num_classes);
}

// of a count model; the arguments of the model are those of bart_count_fit_cpp
// [[Rcpp::export]]
Rcpp::List bart_held_out_counts_cpp(Rcpp::List columns, int n, Rcpp::NumericVector y, std::vector<double> exposure, Rcpp::List options, bool negative_binomial,
                                    double prior_sd, std::vector<double> dispersion_prior, std::vector<int> fold, int num_folds, int num_replicates, int seed,
                                    int num_cores, bool verbose) {
  if (y.size() != n || dispersion_prior.size() != 2) {
    Rcpp::stop("y must have a value per row, and the prior of the dispersion two");
  }
  bart::CountOptions m = wrapper_options<bart::CountOptions>(options, Rcpp::List::create(Rcpp::Named("s_sq_y") = "var", Rcpp::Named("impute") = true));
  m.negative_binomial = negative_binomial;
  m.exposure = exposure;
  m.prior_sd = prior_sd;
  m.dispersion_a = dispersion_prior[0];
  m.dispersion_b = dispersion_prior[1];
  return held_out_to_r(bart::held_out_counts(data_columns(columns, n), n, y.begin(), m, held_out_options(fold, num_folds, num_replicates, seed, {}), num_cores,
                                             dots(verbose)), n, 0);
}

// of a hurdle model
// [[Rcpp::export]]
Rcpp::List bart_held_out_hurdle_cpp(Rcpp::List columns, int n, Rcpp::NumericVector y, Rcpp::List options, Rcpp::List prior, bool log_transform, std::vector<int> fold,
                                    int num_folds, int num_replicates, int seed, int num_cores, bool verbose) {
  if (y.size() != n) {
    Rcpp::stop("y must have a value per row");
  }
  bart::HurdleOptions m = wrapper_options<bart::HurdleOptions>(options, prior);
  m.log_transform = log_transform;
  return held_out_to_r(bart::held_out_hurdle(data_columns(columns, n), n, y.begin(), m, held_out_options(fold, num_folds, num_replicates, seed, {}), num_cores,
                                             dots(verbose)), n, 0);
}

// and of a discrete-time survival model with this grid, at the given times
// [[Rcpp::export]]
Rcpp::List bart_held_out_survival_cpp(Rcpp::List columns, int n, Rcpp::NumericVector time, Rcpp::IntegerVector event, Rcpp::List options, Rcpp::List prior,
                                      std::vector<double> grid, std::vector<int> fold, int num_folds, int seed, std::vector<double> times, int num_cores, bool verbose) {
  if (time.size() != n || event.size() != n) {
    Rcpp::stop("time and event must have a value per subject");
  }
  return held_out_to_r(bart::held_out_survival(data_columns(columns, n), n, time.begin(), event.begin(), wrapper_options<bart::EventOptions>(options, prior), grid,
                                               held_out_options(fold, num_folds, 0, seed, times), num_cores, dots(verbose)), n, static_cast<int>(times.size()));
}

// The integral transforms from the distribution functions below and at the responses, the tests of their uniformity (covariance: of their statistics, for new data;
// else empty), their histogram and the coverage at the levels
// [[Rcpp::export]]
Rcpp::List bart_integral_transforms_cpp(std::vector<double> below, std::vector<double> at_most, int seed, int num_bins, std::vector<double> levels, double conf,
                                        std::vector<double> covariance) {
  const std::vector<double> u = bart::integral_transforms(below, at_most, seed);
  const bart::UniformityTests t = bart::uniformity_tests(u, covariance);
  const bart::CoverageCurve c = bart::coverage_curve(u, levels, conf);
  const bart::Histogram h = bart::uniform_histogram(u, num_bins, conf);
  return Rcpp::List::create(
      Rcpp::Named("pit") = u, Rcpp::Named("location") = test_to_r(t.location), Rcpp::Named("spread") = test_to_r(t.spread),
      Rcpp::Named("skewness") = test_to_r(t.skewness), Rcpp::Named("omnibus") = test_to_r(t.omnibus), Rcpp::Named("density") = h.density,
      Rcpp::Named("density_lower") = h.lower, Rcpp::Named("density_upper") = h.upper,
      Rcpp::Named("coverage") = Rcpp::DataFrame::create(Rcpp::Named("level") = levels, Rcpp::Named("coverage") = c.coverage, Rcpp::Named("lower") = c.lower,
                                                        Rcpp::Named("upper") = c.upper));
}

// The coverage of the central intervals of one level by the size of the prediction (log_scale: predictions of log(y))
// [[Rcpp::export]]
Rcpp::List bart_coverage_by_prediction_cpp(std::vector<double> pit, std::vector<double> predicted, bool log_scale, int num_groups, double level, double conf) {
  const bart::CoverageByPrediction c = bart::coverage_by_prediction(pit, predicted, log_scale, num_groups, level, conf);
  return Rcpp::List::create(Rcpp::Named("groups") = Rcpp::DataFrame::create(Rcpp::Named("from") = c.from, Rcpp::Named("to") = c.to, Rcpp::Named("n") = c.count,
                                                                             Rcpp::Named("coverage") = c.coverage, Rcpp::Named("lower") = c.lower, Rcpp::Named("upper") = c.upper),
                            Rcpp::Named("test") = test_to_r(c.test));
}

// The sum of log densities, its standard error and their mean
// [[Rcpp::export]]
Rcpp::NumericVector bart_log_score_cpp(std::vector<double> ln_density) {
  const bart::LogScore s = bart::log_score(ln_density);
  return Rcpp::NumericVector::create(Rcpp::Named("sum") = s.sum, Rcpp::Named("se") = s.se, Rcpp::Named("mean") = s.mean);
}

// New responses at the rows of the draws, a column for each of num_replicates evenly spaced draws (see the scores above for the arguments)
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_normal_replicates_cpp(Rcpp::NumericMatrix means, Rcpp::NumericMatrix variances, bool log_response, int num_replicates, int seed) {
  return matrix(bart::normal_replicates(to_vector(means), to_vector(variances), means.nrow(), means.ncol(), log_response, num_replicates, seed), means.nrow(),
                std::min(means.ncol(), num_replicates));
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_error_replicates_cpp(Rcpp::List forest, Rcpp::List augmented, Rcpp::NumericMatrix means, int num_replicates, int seed) {
  const bart::AugmentedFit fit = augmented_fit(forest, augmented);
  return matrix(bart::error_mixture_replicates(fit.errors, to_vector(means), means.nrow(), fit.scale.y_max - fit.scale.y_min, num_replicates, seed), means.nrow(),
                std::min(means.ncol(), num_replicates));
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_count_replicates_cpp(Rcpp::NumericMatrix means, std::vector<double> dispersion, int num_replicates, int seed) {
  return matrix(bart::count_replicates(to_vector(means), dispersion, means.nrow(), means.ncol(), num_replicates, seed), means.nrow(),
                std::min(means.ncol(), num_replicates));
}

// Evenly spaced columns of a matrix of draws
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_some_draws_cpp(Rcpp::NumericMatrix draws, int num_replicates) {
  return matrix(bart::some_draws(to_vector(draws), draws.nrow(), draws.ncol(), num_replicates), draws.nrow(), std::min(draws.ncol(), num_replicates));
}

// A statistic of every column: 0 mean, 1 variance, 2 skewness, 3 min, 4 max, 5 the share of zeros
// [[Rcpp::export]]
Rcpp::NumericVector bart_column_statistics_cpp(Rcpp::NumericMatrix x, int statistic) {
  if (statistic < 0 || statistic > 5) {
    Rcpp::stop("there is no such statistic");
  }
  return Rcpp::wrap(bart::statistic_of_columns(x.begin(), x.nrow(), x.ncol(), static_cast<bart::SampleStatistic>(statistic)));
}

// The statistic of the data against those of the replicates
// [[Rcpp::export]]
Rcpp::NumericVector bart_predictive_check_cpp(double observed, std::vector<double> replicated, double conf) {
  const bart::PredictiveCheck c = bart::predictive_check(observed, replicated, conf);
  return Rcpp::NumericVector::create(Rcpp::Named("mean") = c.mean, Rcpp::Named("lower") = c.lower, Rcpp::Named("upper") = c.upper, Rcpp::Named("p_value") = c.p_value);
}

// The times at which survival is compared by default (grid: that of a discrete-time model, or none), and what a discrete-time model predicts for new subjects from its
// curves (n x grid)
// [[Rcpp::export]]
std::vector<double> bart_times_to_check_cpp(std::vector<double> grid, std::vector<double> time, std::vector<int> event) {
  return bart::times_to_check(grid, time, event);
}

// [[Rcpp::export]]
Rcpp::List bart_discrete_survival_cpp(Rcpp::NumericMatrix curves, std::vector<double> grid, std::vector<double> time, std::vector<double> at) {
  return held_out_to_r(bart::discrete_survival(to_vector(curves), grid, time, at), curves.nrow(), static_cast<int>(at.size()));
}

// The checks of predicted survival (bart_checks.h: survival_checks)
// [[Rcpp::export]]
Rcpp::List bart_survival_checks_cpp(Rcpp::NumericMatrix survival, std::vector<double> at, std::vector<double> time, std::vector<int> event,
                                    std::vector<double> cumulative_hazard, std::vector<double> variance, int num_groups, double conf) {
  const bart::SurvivalChecks s = bart::survival_checks(to_vector(survival), at, time, event, cumulative_hazard, variance, num_groups, conf);
  const auto statistics = [](const bart::ObservedExpected& e) {
    std::vector<double> z, p;
    for (const bart::CheckTest& t : e.test) {
      z.push_back(t.statistic);
      p.push_back(t.p_value);
    }
    return Rcpp::DataFrame::create(Rcpp::Named("n") = e.size, Rcpp::Named("observed") = e.observed, Rcpp::Named("expected") = e.expected,
                                   Rcpp::Named("statistic") = z, Rcpp::Named("p_value") = p);
  };
  return Rcpp::List::create(
      Rcpp::Named("concordance") = Rcpp::NumericVector::create(s.concordance.estimate, s.concordance.lower, s.concordance.upper),
      Rcpp::Named("brier") = Rcpp::DataFrame::create(Rcpp::Named("time") = at, Rcpp::Named("brier") = s.brier.score, Rcpp::Named("brier_km") = s.brier.reference,
                                                     Rcpp::Named("scaled_brier") = s.brier.scaled),
      Rcpp::Named("integrated") = Rcpp::NumericVector::create(s.brier.integrated, s.brier.integrated_reference, s.brier.integrated_scaled),
      Rcpp::Named("group") = s.group, Rcpp::Named("by_group") = statistics(s.by_group), Rcpp::Named("all") = statistics(s.all),
      Rcpp::Named("curves") = Rcpp::DataFrame::create(Rcpp::Named("predicted") = s.predicted, Rcpp::Named("observed") = s.kaplan_meier.survival,
                                                      Rcpp::Named("lower") = s.kaplan_meier.lower, Rcpp::Named("upper") = s.kaplan_meier.upper,
                                                      Rcpp::Named("at_risk") = s.kaplan_meier.at_risk));
}

// The checks of a treatment effect: estimand 0 ATE, 1 ATT, 2 ATC; data_column: the covariate behind each column of x; effects: the posterior draws of the
// average effects, a column each
// [[Rcpp::export]]
Rcpp::List bart_causal_checks_cpp(Rcpp::NumericMatrix x, std::vector<int> data_column, std::vector<double> treatment, std::vector<double> propensity,
                                  std::vector<double> y, int estimand, Rcpp::NumericMatrix effects, double conf, int num_cores) {
  const bart::Columns columns(x.begin(), x.nrow(), x.ncol());
  const std::vector<double> w = bart::balancing_weights(propensity, treatment, static_cast<bart::Estimand>(estimand));
  const bart::CovariateBalance b = bart::covariate_balance(columns, treatment, w);
  const bart::Overlap o = bart::propensity_overlap(propensity, treatment);
  const bart::ConfounderBenchmarks c = bart::confounder_benchmarks(columns, data_column, treatment, y, num_cores);
  const auto arm = [](const bart::ArmOverlap& a, double effective) {
    return Rcpp::NumericVector::create(Rcpp::Named("n") = a.size, Rcpp::Named("effective_n") = effective, Rcpp::Named("min") = a.min,
                                       Rcpp::Named("median") = a.median, Rcpp::Named("max") = a.max, Rcpp::Named("outside") = a.outside);
  };
  Rcpp::NumericMatrix sensitivity(effects.ncol(), 7);
  for (int e = 0; e < effects.ncol(); e++) {
    const Rcpp::NumericMatrix::Column draws = effects.column(e);
    const bart::Sensitivity s = bart::confounding_sensitivity(std::vector<double>(draws.begin(), draws.end()), c.sd_y, conf);
    const double row[] = {s.estimate, s.lower, s.upper, s.bias_estimate, s.bias_interval, s.strength_estimate, s.strength_interval};
    for (int k = 0; k < 7; k++) {
      sensitivity(e, k) = row[k];
    }
  }
  return Rcpp::List::create(
      Rcpp::Named("weights") = w, Rcpp::Named("treated") = arm(o.treated, b.effective_treated), Rcpp::Named("control") = arm(o.control, b.effective_control),
      Rcpp::Named("balance") = Rcpp::DataFrame::create(
          Rcpp::Named("mean_treated") = b.mean_treated, Rcpp::Named("mean_control") = b.mean_control, Rcpp::Named("difference") = b.difference,
          Rcpp::Named("weighted_difference") = b.weighted_difference, Rcpp::Named("variance_ratio") = b.variance_ratio,
          Rcpp::Named("weighted_variance_ratio") = b.weighted_variance_ratio),
      Rcpp::Named("benchmarks") = Rcpp::DataFrame::create(Rcpp::Named("difference") = c.difference, Rcpp::Named("effect") = c.effect, Rcpp::Named("bias") = c.bias),
      Rcpp::Named("sensitivity") = sensitivity, Rcpp::Named("sd_y") = c.sd_y);
}

// The regions of the errors (bart_checks.h: error_regions), the first with the most evidence; region_of_record is from 1
// [[Rcpp::export]]
Rcpp::List bart_error_regions_cpp(Rcpp::NumericMatrix x, Rcpp::CharacterVector names, std::vector<double> errors, int max_depth, int min_size, int num_sign_flips,
                                  double conf, int seed, int num_cores) {
  const bart::Columns columns(x.begin(), x.nrow(), x.ncol());
  bart::ErrorRegions r = bart::error_regions(columns, errors, max_depth, min_size, num_sign_flips, conf, seed, num_cores);
  std::vector<double> statistic, p_value;
  for (const bart::CheckTest& t : r.test) {
    statistic.push_back(t.statistic);
    p_value.push_back(t.p_value);
  }
  for (int& leaf : r.tree.leaf_of_record) {
    leaf++;
  }
  return Rcpp::List::create(Rcpp::Named("region") = to_r(bart::region_names(r.tree, columns, utf8(names))), Rcpp::Named("n") = r.size,
                            Rcpp::Named("mean_error") = r.mean, Rcpp::Named("lower") = r.lower, Rcpp::Named("upper") = r.upper,
                            Rcpp::Named("statistic") = statistic, Rcpp::Named("p_value") = p_value, Rcpp::Named("share_of_mse") = r.share,
                            Rcpp::Named("region_of_record") = r.tree.leaf_of_record);
}

// How far the rows of x are from the training data (bart_checks.h: dissimilarity); nearest: the training row, from 1 (NA: none); flagged: NA if not known
// [[Rcpp::export]]
Rcpp::List bart_dissimilarity_cpp(Rcpp::NumericMatrix training, Rcpp::NumericMatrix x, std::vector<double> weights, int num_cores) {
  const bart::Dissimilarity d = bart::dissimilarity(bart::Columns(training.begin(), training.nrow(), training.ncol()), bart::Columns(x.begin(), x.nrow(), x.ncol()),
                                                    weights, num_cores);
  Rcpp::IntegerVector nearest(x.nrow());
  Rcpp::LogicalVector flagged(x.nrow());
  for (int i = 0; i < x.nrow(); i++) {
    nearest[i] = d.nearest[i] < 0 ? NA_INTEGER : d.nearest[i] + 1;
    flagged[i] = d.flagged[i] < 0 ? NA_LOGICAL : d.flagged[i];
  }
  return Rcpp::List::create(Rcpp::Named("index") = d.index, Rcpp::Named("flagged") = flagged, Rcpp::Named("nearest") = nearest,
                            Rcpp::Named("training") = d.training, Rcpp::Named("threshold") = d.threshold);
}

// Which values of x are outside of the range of their column in the training data
// [[Rcpp::export]]
Rcpp::LogicalMatrix bart_outside_range_cpp(Rcpp::NumericMatrix training, Rcpp::NumericMatrix x) {
  const std::vector<int> outside =
      bart::outside_range(bart::Columns(training.begin(), training.nrow(), training.ncol()), bart::Columns(x.begin(), x.nrow(), x.ncol()));
  return Rcpp::LogicalMatrix(x.nrow(), x.ncol(), outside.begin());
}

// ---------------------------------------------------------------------------------------------------------------------
// Models that are built in the background (wait = FALSE)

namespace {

struct BackgroundBuild {
  bart::ModelSpec spec, built;  // as asked for, and what became of it. spec.watch: null if the draws so far cannot be seen
  int p = 0;
  std::shared_ptr<const bart::Augmentation> additions;  // null: none
  std::vector<double> rows;                             // of the training data, where the in-sample predictions need them: R's matrix may be gone
  bart::AugmentedModel model;                           // written by the thread, read once it has ended
  BackgroundFit fit;                                    // another kind of model, for which additions, rows and model are not used
  std::string nothing;                                  // why there is no model, if the build was stopped too early for one
  std::unique_ptr<bart::Background> background;         // the last member, so that its thread ends before the others go
};

// By their identifiers. R has these only, so a saved and reloaded handle finds nothing instead of a stale address
std::map<std::string, std::unique_ptr<BackgroundBuild>> background_builds;

BackgroundBuild& background_build(const std::string& id) {
  const auto it = background_builds.find(id);
  if (it == background_builds.end()) {
    throw std::invalid_argument("this model was being built in another R session, and the build ended with it");
  }
  return *it->second;
}

Rcpp::List start_background(const bart::ModelSpec& spec, BackgroundFit fit) {
  auto b = std::make_unique<BackgroundBuild>();
  b->spec = b->built = spec;
  b->fit = std::move(fit);
  BackgroundBuild* build = b.get();
  b->background = std::make_unique<bart::Background>([build](const std::atomic<bool>& stop, const bart::Background::Report& report) {
    try {
      build->fit.work(stop, report, build->built);
    } catch (const bart::NothingBuilt& e) {
      build->nothing = e.what();
      build->built.num_samples = 0;
    }
  });
  const std::string id = bart_fresh_id_cpp();
  background_builds[id] = std::move(b);
  return Rcpp::List::create(Rcpp::Named("id") = id, Rcpp::Named("num_burn_in") = spec.settings.num_burn_in, Rcpp::Named("num_samples") = spec.num_samples,
                            Rcpp::Named("num_chains") = spec.num_chains, Rcpp::Named("thin") = spec.settings.thin);
}

}  // namespace

// watched_rows: the training rows at which f(x) can be followed (bart::Watch), 1-based. Starts what bart_build_cpp (augment NULL) or bart_build_augmented_cpp does, on a thread of its own, and returns its identifier
// [[Rcpp::export]]
std::string bart_background_start_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::Nullable<Rcpp::List> augment,
                                      int num_cores, bool in_sample, Rcpp::IntegerVector watched_rows = Rcpp::IntegerVector::create()) {
  auto b = std::make_unique<BackgroundBuild>();
  b->spec = b->built = model_spec(settings);
  if (watched_rows.size() > 0) {
    std::vector<int> rows(watched_rows.begin(), watched_rows.end());
    for (int& i : rows) {
      i--;
    }
    b->spec.watch = std::make_shared<bart::Watch>(std::move(rows));
  }
  b->p = x.ncol();
  if (augment.isNotNull()) {
    b->additions = augmentation(Rcpp::List(augment));
    if (in_sample) {
      b->rows.assign(x.begin(), x.end());
    }
  }
  // everything of R is read here, before the thread starts
  const auto predictors = std::make_shared<const bart::Predictors>(bart::Predictors::without_values(x.begin(), x.nrow(), x.ncol(), num_cores));
  BackgroundBuild* build = b.get();
  b->background = std::make_unique<bart::Background>(
      [build, predictors, response = to_vector(y), num_cores, in_sample](const std::atomic<bool>& stop, const bart::Background::Report& report) {
        if (build->additions) {
          build->model = bart::build_augmented_model(build->spec, *build->additions, predictors, response, in_sample ? build->rows.data() : nullptr,
                                                     num_cores, report, &stop, &build->built);
        } else {
          build->model.result = bart::build_model(build->spec, predictors, response, in_sample, num_cores, report, &stop, &build->built);
        }
      });
  const std::string id = bart_fresh_id_cpp();
  background_builds[id] = std::move(b);
  return id;
}

// Starts a Bayesian causal forest whose propensity scores are estimated first (bart::fit_bcf). x: its model matrix, whose scores_column (0-based) is set by the
// fit; scores_x and scores_settings: the propensity model's. The result has fit (as bart_build_augmented_cpp returns it), sample_var_y and scores_fit (as
// bart_build_cpp does)
// [[Rcpp::export]]
Rcpp::List bart_background_bcf_cpp(Rcpp::NumericMatrix x, int scores_column, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::List augment,
                                   Rcpp::NumericMatrix scores_x, Rcpp::List scores_settings, int num_cores) {
  if (x.nrow() != y.size() || scores_x.nrow() != y.size()) {
    Rcpp::stop("x, scores_x and y must have the same number of rows");
  }
  bart::BcfPlan plan;
  plan.scores_spec = model_spec(scores_settings);
  plan.scores_x = to_vector(scores_x);
  plan.spec = model_spec(settings);
  plan.additions = *augmentation(augment);
  plan.x = to_vector(x);
  plan.scores_column = scores_column;
  plan.y = to_vector(y);
  const bart::ModelSpec spec = plan.spec, scores_spec = plan.scores_spec;
  const auto f = std::make_shared<bart::BcfFit>();
  BackgroundFit fit;
  fit.num_iterations = {scores_spec.num_iterations(), spec.num_iterations()};
  fit.to_r = [=, p = x.ncol(), scores_p = scores_x.ncol(), additions = plan.additions](const bart::ModelSpec& built) {
    return Rcpp::List::create(Rcpp::Named("fit") = augmented_to_r(built, p, additions, f->model), Rcpp::Named("sample_var_y") = f->sample_var_y,
                              Rcpp::Named("scores_fit") = to_r(scores_spec, scores_p, f->scores_model));
  };
  fit.work = [=, plan = std::move(plan)](const std::atomic<bool>& stop, const bart::Background::Report& report, bart::ModelSpec& built) {
    *f = bart::fit_bcf(plan, num_cores, report, &stop, &built);
  };
  return start_background(spec, fit);
}

namespace {

// A cross-validation that runs in the background, from what R would have given to the engine (args, by the names of the routine's arguments), and what the routine
// returns, once it is done
struct CvInBackground {
  bart::CrossValidation cv;
  std::function<Rcpp::RObject()> to_r;
  bart::ModelSpec final;  // the model with the best setting, but for this setting
  std::shared_ptr<const bart::Augmentation> additions;  // of this model, as with a variance forest; null: none
};

// losses_of_counts: what R compares for the misclassification error of a grid, which it rounds: by the number of errors, 0, ..., n
CvInBackground cv_in_background(const Rcpp::List& plan, const std::string& loss, double prob_rule, const std::vector<double>& losses_of_counts, int num_cores) {
  const std::string routine = Rcpp::as<std::string>(plan["routine"]);
  const Rcpp::List a = plan["args"];
  CvInBackground out;
  out.final = model_spec(plan["settings"]);
  const Rcpp::RObject augment = optional_setting(plan, "augment");
  if (!augment.isNULL()) {
    out.additions = augmentation(Rcpp::List(augment));
  }
  const bool classification = out.final.settings.classification;
  if (routine == "bart_multiclass_cross_validate_cpp") {
    const Rcpp::NumericMatrix x = a["x"];
    const Rcpp::List settings = a["settings"];
    const bart::MulticlassSpec spec = multiclass_spec(Rcpp::as<Rcpp::List>(settings[0]), a["num_classes"], a["method"], a["class_order"], a["reference_class"]);
    std::vector<bart::ModelSpec> specs;
    for (R_xlen_t g = 0; g < settings.size(); g++) {
      specs.push_back(model_spec(Rcpp::as<Rcpp::List>(settings[g])));
    }
    const auto errors = std::make_shared<std::vector<bart::MulticlassErrors>>();
    const std::vector<int> folds = a["folds"];
    const bart::MulticlassLoss by = loss == "Brier" ? bart::MulticlassLoss::brier : loss == "Log" ? bart::MulticlassLoss::log_loss : bart::MulticlassLoss::misclassification;
    out.cv.evaluate = [=, n = x.nrow(), p = x.ncol(), data = to_vector(x), y = Rcpp::as<std::vector<int>>(a["y"]), num_mc = Rcpp::as<int>(a["num_mc"])](
                          const bart::Progress& progress) {
      int num_done = 0;
      *errors = bart::multiclass_cross_validate(spec, specs, data.data(), n, p, y, folds, num_mc, num_cores,
                                                [&](const std::vector<int>&) { progress(num_done); }, [&](int num) { num_done = num; });
      std::vector<bart::Candidate> candidates;
      for (std::size_t g = 0; g < specs.size(); g++) {
        const bart::Settings& s = specs[g].settings;
        candidates.push_back({{s.k, s.nu, s.chisq_quantile, s.alpha, s.num_trees}, bart::loss_of((*errors)[g], by)});
      }
      return candidates;
    };
    out.cv.share_done = [num = specs.size()](int num_done) { return num_done / static_cast<double>(num); };
    out.cv.work = static_cast<double>(specs.size()) * *std::max_element(folds.begin(), folds.end());
    out.to_r = [=] { return Rcpp::RObject(multiclass_cv_errors_to_r(*errors)); };
    return out;
  }
  const bart::ModelSpec spec = model_spec(a["settings"]);
  const std::vector<int> fold = a["fold"];
  const int num_folds = a["num_folds"];
  // the work of a model of a fold with chains of full length, relative to that of the model at the end
  const double work_of_fold = static_cast<double>(spec.num_iterations()) * spec.num_chains / (static_cast<double>(out.final.num_iterations()) * out.final.num_chains);
  const bool ordinal = routine == "bart_ordinal_cross_validate_cpp" || routine == "bart_ordinal_search_cpp";
  std::shared_ptr<const bart::OrdinalData> ordinal_x;
  std::shared_ptr<const bart::TrainingData> data;
  if (ordinal) {
    ordinal_x = std::make_shared<const bart::OrdinalData>(ordinal_data(a["x"], a["augment"], num_cores));
  } else {
    data = std::make_shared<const bart::TrainingData>(training_data(a["x"], a["y"], a["prior"], num_cores));
  }
  const double least_share = !ordinal && Rcpp::as<bool>(a["share_models"]) ? bart::LEAST_SHARE : 2;
  bart::CvNoise noise;
  if (!ordinal) {
    noise.variance_trees = a["variance_trees"];
    noise.log_response = a["log_response"];
    noise.variance_prior_sd = a["variance_prior_sd"];
  }
  if (routine == "bart_cross_validate_cpp" || routine == "bart_ordinal_cross_validate_cpp") {
    std::vector<bart::GridPoint> points;
    const Rcpp::NumericMatrix grid = a["grid"];
    if (ordinal) {  // k, alpha and the number of trees
      for (int g = 0; g < grid.nrow(); g++) {
        points.push_back({grid(g, 0), out.final.settings.nu, out.final.settings.chisq_quantile, grid(g, 1), static_cast<int>(grid(g, 2))});
      }
    } else {
      points = grid_points(grid);
    }
    const auto predictions = std::make_shared<std::vector<double>>(), ln_density = std::make_shared<std::vector<double>>();
    const bool density = !ordinal && Rcpp::as<bool>(a["density"]);
    out.cv.evaluate = [=](const bart::Progress& progress) {
      std::vector<bart::Candidate> candidates;
      if (ordinal) {
        std::vector<bart::OrdinalGridPoint> of_ordinal;
        for (const bart::GridPoint& g : points) {
          of_ordinal.push_back({g.k, g.alpha, g.num_trees});
        }
        *predictions = bart::ordinal_cross_validate(spec, *ordinal_x, fold, num_folds, of_ordinal, num_cores, progress);
        const int n = ordinal_x->x->n(), levels = ordinal_x->parts.num_levels;
        for (std::size_t g = 0; g < points.size(); g++) {
          const double* prob = predictions->data() + g * static_cast<std::size_t>(n) * levels;
          candidates.push_back({points[g], bart::loss_of(bart::ordinal_errors(ordinal_x->parts.level.data(), prob, n, levels), ordinal_loss(loss))});
        }
        return candidates;
      }
      *predictions = bart::cross_validate(spec, *data, fold, num_folds, points, num_cores, progress, least_share, noise, density ? ln_density.get() : nullptr);
      const int n = data->x->n();
      for (std::size_t g = 0; g < points.size(); g++) {
        if (loss_named(loss) == bart::Loss::log_density) {
          const auto first = ln_density->begin() + static_cast<std::ptrdiff_t>(g) * n;
          candidates.push_back({points[g], -bart::log_score(std::vector<double>(first, first + n)).mean});
          continue;
        }
        double error = bart::loss_of(loss_named(loss), data->y.data(), predictions->data() + g * n, n, prob_rule);
        if (loss_named(loss) == bart::Loss::misclassified && !std::isnan(error)) {
          error = losses_of_counts.at(static_cast<std::size_t>(std::lround(error * n)));
        }
        candidates.push_back({points[g], error});
      }
      return candidates;
    };
    const int num_models = bart::num_models_of_grid(points, num_folds, ordinal || classification || noise.variance_trees > 0, least_share);
    out.cv.share_done = [num_models](int num_done) { return num_done / static_cast<double>(num_models); };
    out.cv.work = num_models * work_of_fold;
    out.to_r = [=, num = static_cast<int>(points.size())] {
      return ordinal ? Rcpp::RObject(array_to_r(*predictions, ordinal_x->x->n(), ordinal_x->parts.num_levels, num))
                     : Rcpp::RObject(out_of_fold_to_r(*predictions, density ? ln_density.get() : nullptr, data->x->n(), num));
    };
    return out;
  }
  const bart::HyperparameterRanges ranges = hyperparameter_ranges(a["ranges"]);
  const bart::SearchMethod method = search_method(a["method"]);
  const int budget = a["budget"], seed = a["seed"];
  const auto trials = std::make_shared<std::vector<bart::Trial>>();
  out.cv.evaluate = [=, final = out.final](const bart::Progress& progress) {
    *trials = ordinal ? bart::ordinal_search_hyperparameters(spec, *ordinal_x, fold, num_folds, ranges, method, budget, ordinal_loss(loss), seed, num_cores, progress)
                      : bart::search_hyperparameters(spec, *data, fold, num_folds, ranges, method, budget, loss_named(loss), prob_rule, seed, num_cores, progress,
                                                     least_share, noise);
    std::vector<bart::Candidate> candidates;
    for (const bart::Trial& t : *trials) {
      const double quantile = classification ? final.settings.chisq_quantile : bart::sigsq_prior_quantile(t.point[1], t.point[2]);
      candidates.push_back({{t.point[0], t.point[1], quantile, t.point[3], static_cast<int>(t.point[4])}, t.error, t.share, t.round});
    }
    return candidates;
  };
  out.cv.share_done = [=](int num_done) { return bart::share_of_search(method, budget, num_done / static_cast<double>(num_folds)); };
  out.cv.work = static_cast<double>(budget) * num_folds * work_of_fold;
  out.to_r = [=] { return Rcpp::RObject(trials_to_r(*trials)); };
  return out;
}

}  // namespace

// Starts cross-validations and then the model with the best setting among all of them. plans: a list for each cross-validation with routine (the name of the one that does it
// for wait = TRUE), args (its arguments), settings (of a model of all records, with any of the settings tried) and augment (its additions, NULL without); loss and prob_rule: what they are compared by;
// losses_of_counts: see cv_in_background(); final: what the last model is fitted to (x, y and in_sample, or for a multiclass model x, y, num_classes,
// method, class_order and reference_class). The result has cross_validations (what the routines return), and unless no error is defined chosen (from 1), setting,
// seconds (that the model took) and fit (the model as the routine for its kind returns it)
// [[Rcpp::export]]
Rcpp::List bart_background_cv_cpp(Rcpp::List plans, std::string loss, double prob_rule, std::vector<double> losses_of_counts, Rcpp::List final, int num_cores) {
  struct State {
    std::vector<CvInBackground> all;
    bart::Choice choice;
    double seconds = 0;
    std::vector<double> x, y;
    bart::MulticlassSpec multiclass;
    bart::AugmentedModel model;
    bart::MulticlassModel multiclass_model;
  };
  const auto state = std::make_shared<State>();
  std::vector<bart::CrossValidation> cvs;
  double work = 0;
  for (R_xlen_t v = 0; v < plans.size(); v++) {
    state->all.push_back(cv_in_background(plans[v], loss, prob_rule, losses_of_counts, num_cores));
    cvs.push_back(state->all.back().cv);
    work += cvs.back().work;
  }
  const Rcpp::NumericMatrix x = final["x"];
  const int n = x.nrow(), p = x.ncol();
  state->x = to_vector(x);
  state->y = Rcpp::as<std::vector<double>>(final["y"]);
  const bool multiclass = final.containsElementNamed("num_classes");
  bool in_sample = false;
  if (multiclass) {
    state->multiclass = multiclass_spec(plans.size() > 0 ? Rcpp::as<Rcpp::List>(Rcpp::as<Rcpp::List>(plans[0])["settings"]) : Rcpp::List(), final["num_classes"],
                                        final["method"], final["class_order"], final["reference_class"]);
  } else {
    in_sample = final["in_sample"];
  }
  const bart::ModelSpec first = state->all.at(0).final;
  const bool sequential = multiclass && state->multiclass.method == bart::MulticlassMethod::sequential;
  BackgroundFit fit;
  fit.cross_validates = true;
  fit.num_iterations.assign(sequential ? state->multiclass.num_classes - 1 : 1, first.num_iterations());
  fit.work = [=](const std::atomic<bool>& stop, const bart::Background::Report& report, bart::ModelSpec& built) {
    state->choice = bart::cross_validate_and_choose(cvs, [&](double share) {
      if (stop.load()) {
        throw bart::NothingBuilt("The build was stopped during the cross-validation, so no setting has been chosen yet and there is no model.");
      }
      report({static_cast<int>(1e6 * share), first.num_iterations(), first.num_samples});
    });
    if (state->choice.cross_validation < 0) {
      return;
    }
    const auto start = std::chrono::steady_clock::now();
    bart::ModelSpec spec = state->all[state->choice.cross_validation].final;
    const bart::GridPoint& best = state->choice.best.point;
    spec.settings.k = best.k;
    spec.settings.alpha = best.alpha;
    spec.settings.num_trees = best.num_trees;
    if (!spec.settings.classification) {
      spec.settings.nu = best.nu;
      spec.settings.chisq_quantile = best.chisq_quantile;
    }
    const auto of_final = [&](const std::vector<int>& progress) {
      std::vector<int> all = {1000000, spec.num_iterations(), spec.num_samples};
      all.insert(all.end(), progress.begin(), progress.end());
      report(all);
    };
    if (multiclass) {
      state->multiclass.model = spec;
      const std::vector<int> classes(state->y.begin(), state->y.end());
      state->multiclass_model = bart::build_multiclass(state->multiclass, state->x.data(), n, p, classes, num_cores, of_final, &stop, &built);
    } else {
      const auto predictors = std::make_shared<const bart::Predictors>(bart::Predictors::without_values(state->x.data(), n, p, num_cores));
      const std::shared_ptr<const bart::Augmentation>& additions = state->all[state->choice.cross_validation].additions;
      if (additions) {
        state->model = bart::build_augmented_model(spec, *additions, predictors, state->y, in_sample ? state->x.data() : nullptr, num_cores, of_final, &stop, &built);
      } else {
        state->model.result = bart::build_model(spec, predictors, state->y, in_sample, num_cores, of_final, &stop, &built);
      }
    }
    state->seconds = std::chrono::duration<double>(std::chrono::steady_clock::now() - start).count();
  };
  fit.to_r = [=](const bart::ModelSpec& built) {
    Rcpp::List done(state->all.size());
    for (std::size_t v = 0; v < state->all.size(); v++) {
      done[v] = state->all[v].to_r();
    }
    Rcpp::List out = Rcpp::List::create(Rcpp::Named("cross_validations") = done);
    if (state->choice.cross_validation >= 0) {
      out["chosen"] = state->choice.cross_validation + 1;
      const bart::GridPoint& best = state->choice.best.point;
      out["setting"] = Rcpp::List::create(Rcpp::Named("num_trees") = best.num_trees, Rcpp::Named("k") = best.k, Rcpp::Named("alpha") = best.alpha,
                                          Rcpp::Named("nu") = best.nu, Rcpp::Named("chisq_quantile") = best.chisq_quantile);
      out["seconds"] = state->seconds;
      const std::shared_ptr<const bart::Augmentation>& additions = state->all[state->choice.cross_validation].additions;
      out["fit"] = multiclass ? multiclass_to_r(built, state->multiclass_model)
                   : additions ? augmented_to_r(built, p, *additions, state->model) : to_r(built, p, state->model.result);
    }
    return Rcpp::RObject(out);
  };
  Rcpp::List out = start_background(first, fit);
  out["work"] = work;
  return out;
}

// How far it is: iterations by chain (0 for a chain that has not started), those of the first model, then of the second, ... if it has several;
// num_iterations: what the chains of each model will do
// [[Rcpp::export]]
Rcpp::List bart_background_status_cpp(std::string id) {
  const BackgroundBuild& b = background_build(id);
  const bart::Background::Status s = b.background->status();
  const std::vector<int> num_iterations = b.fit.work ? b.fit.num_iterations : std::vector<int>{b.spec.num_iterations()};
  Rcpp::IntegerVector iterations(b.spec.num_chains * static_cast<int>(num_iterations.size()));
  const std::size_t first = b.fit.cross_validates ? 3 : 0;
  for (std::size_t c = first; c < s.progress.size(); c++) {
    iterations[c - first] = std::max(0, s.progress[c]);
  }
  Rcpp::List out = Rcpp::List::create(Rcpp::Named("running") = s.running, Rcpp::Named("iterations") = iterations,
                            Rcpp::Named("num_iterations") = num_iterations, Rcpp::Named("error") = s.error, Rcpp::Named("seconds") = s.seconds);
  if (b.fit.cross_validates) {
    out["cross_validated"] = s.progress.empty() ? 0 : s.progress[0] / 1e6;
    if (!s.progress.empty()) {
      out["num_iterations"] = std::vector<int>(num_iterations.size(), s.progress[1]);
      out["num_samples"] = s.progress[2];
    }
  }
  return out;
}

// The convergence of the draws after the burn-in so far (bart::Watch); NULL if they cannot be seen
// [[Rcpp::export]]
Rcpp::RObject bart_background_convergence_cpp(std::string id, int num_threads) {
  const BackgroundBuild& b = background_build(id);
  b.background->status();  // an error in a fork, whose copy of the draws may be locked for ever
  if (!b.spec.watch) {
    return R_NilValue;
  }
  const bart::Watch::Seen s = b.spec.watch->convergence(num_threads);
  const auto numbers = [](const bart::Convergence& c) {
    Rcpp::NumericVector out = Rcpp::NumericVector::create(Rcpp::Named("rhat") = c.rhat, Rcpp::Named("ess_bulk") = c.ess_bulk, Rcpp::Named("ess_tail") = c.ess_tail);
    for (double& v : out) {
      v = std::isnan(v) ? NA_REAL : v;
    }
    return out;
  };
  Rcpp::RObject sigsq = R_NilValue;
  if (s.has_sigsq) {
    sigsq = numbers(s.sigsq);
  }
  const char* state = s.state == bart::Watch::State::known ? "known" : s.state == bart::Watch::State::too_few ? "too few" : "behind";
  return Rcpp::List::create(Rcpp::Named("state") = state, Rcpp::Named("behind") = s.behind + 1, Rcpp::Named("num_chains") = s.num_chains,
                            Rcpp::Named("num_draws") = s.num_draws, Rcpp::Named("every") = s.every, Rcpp::Named("num_rows") = static_cast<int>(b.spec.watch->rows().size()),
                            Rcpp::Named("f") = numbers(s.f), Rcpp::Named("sigsq") = sigsq,
                            Rcpp::Named("sampling_error") = std::isnan(s.sampling_error) ? NA_REAL : s.sampling_error,
                            Rcpp::Named("response") = s.ordinal ? "ordinal" : s.censored ? "censored" : "");
}

// The draws of every iteration so far, the burn-in included, as the columns of a data frame; NULL if they cannot be seen
// [[Rcpp::export]]
Rcpp::RObject bart_background_draws_cpp(std::string id) {
  const BackgroundBuild& b = background_build(id);
  b.background->status();  // as above
  if (!b.spec.watch) {
    return R_NilValue;
  }
  const bart::Watch::Draws d = b.spec.watch->draws();
  Rcpp::List out = Rcpp::List::create(Rcpp::Named("chain") = Rcpp::IntegerVector(d.chain.begin(), d.chain.end()) + 1, Rcpp::Named("iteration") = d.iteration);
  if (!d.sigsq.empty()) {
    out["sigsq"] = d.sigsq;
  }
  out["num_leaves"] = d.num_leaves;
  return out;
}

// Asks the chains to end early (bart::build_model) and returns at once
// [[Rcpp::export]]
void bart_background_stop_cpp(std::string id) { background_build(id).background->stop(); }

// The model, once it is no longer running, as bart_build_cpp (or the routine that started it) returns it: fit, NULL without samples (nothing: why), and the
// num_chains and num_samples that it has
// [[Rcpp::export]]
Rcpp::List bart_background_result_cpp(std::string id) {
  const BackgroundBuild& b = background_build(id);
  const bart::Background::Status s = b.background->status();
  if (s.running) {
    Rcpp::stop("the model is still being built");
  }
  if (!s.error.empty()) {
    Rcpp::stop(s.error);
  }
  Rcpp::RObject fit = R_NilValue;
  if (b.built.num_samples > 0) {
    fit = b.fit.to_r ? b.fit.to_r(b.built) : b.additions ? augmented_to_r(b.built, b.p, *b.additions, b.model) : to_r(b.built, b.p, b.model.result);
  }
  return Rcpp::List::create(Rcpp::Named("fit") = fit, Rcpp::Named("num_chains") = b.built.num_chains,
                            Rcpp::Named("num_samples") = b.built.num_samples, Rcpp::Named("nothing") = b.nothing);
}

// Gives a build up, if it still runs, and frees it; "" for all of them
// [[Rcpp::export]]
void bart_background_forget_cpp(std::string id) {
  if (id.empty()) {
    background_builds.clear();
  } else {
    background_builds.erase(id);
  }
}
