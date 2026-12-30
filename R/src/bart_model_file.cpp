#include "bart_core.h"
#include "bart_model_file.h"

#include "bart_dpm.h"

#include "bart_parallel.h"

#include <cmath>
#include <cstring>
#include <limits>
#include <stdexcept>

namespace bart {

// Every helper here has a name of its own in the engine (the unity build merges the sources into a few files).
namespace {

// For a fixed message, which must not become a std::string unless the check fails: the reader checks every number it reads, and allocating
// a message each time took most of the time of decode_forest(), which every prediction of a model in R calls
inline void model_file_require(bool ok, const char* message) {
  if (!ok) {
    throw std::invalid_argument(message);
  }
}
void model_file_require(bool ok, const std::string& message) {
  if (!ok) {
    throw std::invalid_argument(message);
  }
}

constexpr char FILE_MAGIC[8] = {'B', 'A', 'R', 'T', 'M', 'O', 'D', '\n'};
constexpr std::int64_t FILE_VERSION_ARRAYS = 1, FILE_VERSION_COMPACT = 2, FILE_VERSION_KINDS = 3;
constexpr int FILE_MOST = std::numeric_limits<int>::max();

// Numbers, texts and arrays in a fixed order, little-endian (as bindings/cpp/bart.cpp of 2.2 wrote version 1)
class FileWriter {
 public:
  void integer(std::int64_t v) {
    for (int b = 0; b < 8; b++) {
      bytes.push_back(static_cast<std::uint8_t>((static_cast<std::uint64_t>(v) >> (8 * b)) & 255));
    }
  }
  void number(double v) {
    std::int64_t bits;
    std::memcpy(&bits, &v, sizeof bits);
    integer(bits);
  }
  void text(const std::string& v) {
    integer(static_cast<std::int64_t>(v.size()));
    bytes.insert(bytes.end(), v.begin(), v.end());
  }
  void texts(const std::vector<std::string>& x) {
    integer(static_cast<std::int64_t>(x.size()));
    for (const std::string& v : x) {
      text(v);
    }
  }
  template <class T>
  void integers(const std::vector<T>& x, int width) {
    integer(static_cast<std::int64_t>(x.size()));
    for (const T& v : x) {
      for (int b = 0; b < width; b++) {
        bytes.push_back(static_cast<std::uint8_t>((static_cast<std::uint32_t>(v) >> (8 * b)) & 255));
      }
    }
  }
  void numbers(const std::vector<double>& x) {
    integer(static_cast<std::int64_t>(x.size()));
    for (double v : x) {
      number(v);
    }
  }
  // 7 bits a byte, the lowest first; the high bit says that another byte follows
  void varint(std::uint64_t v) {
    for (; v >= 128; v >>= 7) {
      bytes.push_back(static_cast<std::uint8_t>((v & 127) | 128));
    }
    bytes.push_back(static_cast<std::uint8_t>(v));
  }
  std::vector<std::uint8_t> bytes;
};

class FileReader {
 public:
  FileReader(const std::uint8_t* data, std::size_t size) : at_(data), left_(size) {}
  std::int64_t integer() {
    const std::uint8_t* p = take(8);
    std::uint64_t v = 0;
    for (int b = 0; b < 8; b++) {
      v |= static_cast<std::uint64_t>(p[b]) << (8 * b);
    }
    return static_cast<std::int64_t>(v);
  }
  int small_integer(int lowest, int highest) {
    const std::int64_t v = integer();
    model_file_require(v >= lowest && v <= highest, "the model file is damaged");
    return static_cast<int>(v);
  }
  bool flag() { return small_integer(0, 1) == 1; }
  double number() {
    const std::int64_t bits = integer();
    double v;
    std::memcpy(&v, &bits, sizeof v);
    return v;
  }
  std::string text() {
    const std::size_t size = length(1);
    const std::uint8_t* p = take(size);
    return std::string(p, p + size);
  }
  std::vector<std::string> texts(std::size_t fewest) {
    const std::size_t count = length(8);  // every text takes at least the 8 bytes of its length
    model_file_require(count >= fewest, "the model file is damaged");
    std::vector<std::string> x;
    for (std::size_t k = 0; k < count; k++) {
      x.push_back(text());
    }
    return x;
  }
  template <class T>
  std::vector<T> integers(int width) {
    std::vector<T> x(length(width));
    for (T& v : x) {
      const std::uint8_t* p = take(static_cast<std::size_t>(width));
      std::uint32_t bits = 0;
      for (int b = 0; b < width; b++) {
        bits |= static_cast<std::uint32_t>(p[b]) << (8 * b);
      }
      v = static_cast<T>(static_cast<std::int32_t>(bits));
    }
    return x;
  }
  std::vector<double> numbers() {
    std::vector<double> x(length(8));
    for (double& v : x) {
      v = number();
    }
    return x;
  }
  std::uint64_t varint() {
    std::uint64_t v = 0;
    for (int shift = 0;; shift += 7) {
      model_file_require(shift < 64, "the model file is damaged");
      const std::uint8_t b = *take(1);
      v |= static_cast<std::uint64_t>(b & 127) << shift;
      if ((b & 128) == 0) {
        model_file_require(b != 0 || shift == 0, "the model file is damaged");  // only the shortest form
        return v;
      }
    }
  }
  // the number of entries of a list whose entries take at least min_bytes each
  std::size_t count(int min_bytes) { return length(min_bytes); }
  std::size_t left() const { return left_; }
  bool at_end() const { return left_ == 0; }

 private:
  const std::uint8_t* take(std::size_t size) {
    model_file_require(size <= left_, "the model file is damaged or cut short");
    const std::uint8_t* p = at_;
    at_ += size;
    left_ -= size;
    return p;
  }
  // of an array, which the rest of the file must be able to hold
  std::size_t length(int width) {
    const std::int64_t n = integer();
    model_file_require(n >= 0 && static_cast<std::uint64_t>(n) <= left_ / static_cast<std::size_t>(width), "the model file is damaged or cut short");
    return static_cast<std::size_t>(n);
  }
  const std::uint8_t* at_;
  std::size_t left_;
};

// ---- the trees: whole arrays (version 1), or compact (versions 2 and 3) -----------------------------------------------------------
//
// Compact: each tree in turn. A tree with the splits of the same tree in the draw before (most, since a Metropolis-Hastings step changes few
// trees) is a varint 0 and then only its leaf values; any other tree is its number of nodes and then, in breadth-first order, each node as a
// varint (0: a leaf; 1 + 2 * column + missing_right: a split) and its value. The daughters follow from the order. Every double is written
// whole, so a model reads back bit for bit, and the form is unique (the shortest varints; a tree that could be copied is copied), so reading
// and writing again gives the same bytes. (The encoding the bindings introduced as their version 2.)

void write_tree_arrays(FileWriter& w, const ForestArrays& a) {
  w.integers(a.tree_start, 4);
  w.integers(a.split_attribute, 4);
  w.integers(a.left_child, 4);
  w.integers(a.missing_right, 1);
  w.numbers(a.value);
}

ForestArrays read_tree_arrays(FileReader& r) {
  ForestArrays a;
  a.tree_start = r.integers<int>(4);
  a.split_attribute = r.integers<int>(4);
  a.left_child = r.integers<int>(4);
  a.missing_right = r.integers<unsigned char>(1);
  a.value = r.numbers();
  return a;
}

// whether trees a and b have the same splits, bit for bit, as version 2 stores them: a leaf is any negative split attribute (written as
// code 0 and read back as -1), so two leaves are alike whatever negative numbers they hold. Comparing the numbers themselves made a version 1
// file whose leaves hold -207 and -1 write a tree in full that the reader, seeing two -1 leaves, refuses as one that should have been copied.
bool file_same_splits(const int* tree_start, const int* split_attribute, const double* value, const unsigned char* missing_right, int a, int b) {
  const int from = tree_start[a], other = tree_start[b], size = tree_start[a + 1] - from;
  if (size != tree_start[b + 1] - other) {
    return false;
  }
  for (int i = 0; i < size; i++) {
    const int j = split_attribute[from + i], k = split_attribute[other + i];
    if ((j < 0) != (k < 0)) {
      return false;
    }
    if (j >= 0 && (j != k || std::memcmp(&value[from + i], &value[other + i], sizeof(double)) != 0 ||
                   (missing_right[from + i] != 0) != (missing_right[other + i] != 0))) {
      return false;
    }
  }
  return true;
}

void write_tree_codes(FileWriter& w, const ForestView& f) {
  for (int k = 0; k < f.num_total_trees(); k++) {
    if (k % 1024 == 0) {
      check_for_interrupt();
    }
    const int from = f.tree_start[k], to = f.tree_start[k + 1];
    const bool same = k >= f.num_trees && file_same_splits(f.tree_start, f.split_attribute, f.value, f.missing_right, k, k - f.num_trees);
    w.varint(same ? 0 : static_cast<std::uint64_t>(to - from));
    for (int i = from; i < to; i++) {
      const int j = f.split_attribute[i];
      if (!same) {
        w.varint(j < 0 ? 0 : 1 + 2 * static_cast<std::uint64_t>(j) + (f.missing_right[i] != 0 ? 1 : 0));
      }
      if (j < 0 || !same) {
        w.number(f.value[i]);
      }
    }
  }
}

ForestArrays read_tree_codes(FileReader& r, int num_samples, int num_trees, int p) {
  model_file_require(num_samples >= 1 && num_trees >= 1 && p >= 1, "the model file is damaged");
  const std::uint64_t num_total_trees = static_cast<std::uint64_t>(num_samples) * static_cast<std::uint64_t>(num_trees);
  model_file_require(num_total_trees <= r.left() / 9, "the model file is damaged or cut short");  // every tree takes at least 9 bytes
  const std::uint64_t most_nodes = static_cast<std::uint64_t>(FILE_MOST);
  ForestArrays f;
  f.tree_start.reserve(num_total_trees + 1);
  for (std::uint64_t k = 0; k < num_total_trees; k++) {
    if (k % 1024 == 0) {
      check_for_interrupt();
    }
    const std::uint64_t size = r.varint();
    const bool same = size == 0;
    int from = 0, num_nodes = 0;
    if (same) {
      model_file_require(k >= static_cast<std::uint64_t>(num_trees), "the model file is damaged");
      from = f.tree_start[k - num_trees];
      num_nodes = f.tree_start[k - num_trees + 1] - from;
    } else {
      model_file_require(size <= r.left() / 9, "the model file is damaged or cut short");  // every node takes at least 9 bytes
      num_nodes = static_cast<int>(size);
    }
    model_file_require(f.value.size() + static_cast<std::uint64_t>(num_nodes) <= most_nodes, "the model file is too large");
    int next = 1;  // breadth first: every split's daughters are the next two nodes that are not a daughter yet
    for (int i = 0; i < num_nodes; i++) {
      int j = -1;
      bool missing_right = false;
      if (same) {
        j = f.split_attribute[from + i];
        missing_right = f.missing_right[from + i] != 0;
      } else {
        const std::uint64_t code = r.varint();
        if (code > 0) {
          model_file_require((code - 1) / 2 < static_cast<std::uint64_t>(p), "the model file is damaged");
          j = static_cast<int>((code - 1) / 2);
          missing_right = (code - 1) % 2 == 1;
        }
      }
      f.value.push_back(j >= 0 && same ? f.value[from + i] : r.number());
      f.split_attribute.push_back(j);
      f.missing_right.push_back(missing_right ? 1 : 0);
      f.left_child.push_back(j >= 0 ? next : -1);
      if (j >= 0) {
        next += 2;
      }
    }
    f.tree_start.push_back(static_cast<int>(f.value.size()));
    model_file_require(same || k < static_cast<std::uint64_t>(num_trees) ||
                           !file_same_splits(f.tree_start.data(), f.split_attribute.data(), f.value.data(), f.missing_right.data(),
                                             static_cast<int>(k), static_cast<int>(k - num_trees)),
                       "the model file is damaged");
  }
  return f;
}

// ---- the parts of a file ----------------------------------------------------------------------------------------------------------

void write_columns(FileWriter& w, const std::vector<StoredColumn>& columns) {
  w.integer(static_cast<std::int64_t>(columns.size()));
  for (const StoredColumn& c : columns) {
    w.text(c.name);
    w.integer(c.is_factor);
    w.integer(static_cast<std::int64_t>(c.levels.size()));
    for (const std::string& level : c.levels) {
      w.text(level);
    }
  }
}

std::vector<StoredColumn> read_columns(FileReader& r) {
  std::vector<StoredColumn> columns;
  const int num_columns = r.small_integer(1, FILE_MOST);
  for (int j = 0; j < num_columns; j++) {
    StoredColumn c;
    c.name = r.text();
    c.is_factor = r.flag();
    const int num_levels = r.small_integer(0, FILE_MOST);
    for (int l = 0; l < num_levels; l++) {
      c.levels.push_back(r.text());
    }
    columns.push_back(std::move(c));
  }
  return columns;
}

// The checks every forest of a file passes. A forest of version 3 may have no sigma^2 draws (a second forest: a variance or effect forest)
void check_stored_forest(const StoredForest& f, bool sigsqs_optional = false) {
  const ForestArrays& a = f.forest;
  const bool sigsqs_ok = f.kept_sigsqs.size() == static_cast<std::size_t>(f.num_samples) || (sigsqs_optional && f.kept_sigsqs.empty());
  model_file_require(a.split_attribute.size() == a.value.size() && a.left_child.size() == a.value.size() &&
                         a.missing_right.size() == a.value.size() && !a.tree_start.empty() && !f.features.empty() &&
                         (f.classification || (sigsqs_ok && std::isfinite(f.y_min) && std::isfinite(f.y_max))) &&
                         a.tree_start.size() == static_cast<std::size_t>(f.num_samples) * f.num_trees + 1,
                     "the model file is damaged");
  f.view().validate(a.value.size(), a.tree_start.size());
}

// The settings of one forest, as versions 1 and 2 write them between the version and the columns, split by the two flags of the data
void write_forest_settings(FileWriter& w, const StoredForest& f) {
  w.integer(f.classification);
  w.integer(f.num_trees);
  w.integer(f.num_samples);
  w.integer(f.num_chains);
  w.integer(f.has_seed);
  w.integer(f.seed);
}

void read_forest_settings(FileReader& r, StoredForest& f) {
  f.classification = r.flag();
  f.num_trees = r.small_integer(1, FILE_MOST);
  f.num_samples = r.small_integer(1, FILE_MOST);
  f.num_chains = r.small_integer(1, FILE_MOST);
  f.has_seed = r.flag();
  f.seed = r.small_integer(std::numeric_limits<int>::min(), FILE_MOST);
}

// One forest of version 3: its settings, scale, features, compact trees and sigma^2 draws
void write_forest_block(FileWriter& w, const StoredForest& f) {
  write_forest_settings(w, f);
  w.number(f.y_min);
  w.number(f.y_max);
  w.texts(f.features);
  write_tree_codes(w, f.view());
  w.numbers(f.kept_sigsqs);
}

StoredForest read_forest_block(FileReader& r) {
  StoredForest f;
  read_forest_settings(r, f);
  f.y_min = r.number();
  f.y_max = r.number();
  f.features = r.texts(1);
  f.forest = read_tree_codes(r, f.num_samples, f.num_trees, static_cast<int>(f.features.size()));
  f.kept_sigsqs = r.numbers();
  check_stored_forest(f, true);
  return f;
}

// What each kind of version 3 must hold
void check_stored_kind(const StoredModel& m) {
  const auto needs = [&](const std::string& role) { model_file_require(m.has_forest(role), "the model file has no forest \"" + role + "\""); };
  const auto needs_numbers = [&](const std::string& name) {
    model_file_require(m.numbers.count(name) == 1, "the model file has no \"" + name + "\"");
  };
  switch (m.kind) {
    case ModelKind::classification: {  // version 3: with its labels (without them it is version 1 or 2)
      needs("model");
      model_file_require(m.forests.size() == 1 && m.forests[0].second.classification, "a classification model is one forest of a classification");
      const auto labels = m.texts.find("y_levels");
      model_file_require(labels != m.texts.end(), "the model file has no \"y_levels\"");
      check_class_labels(labels->second);
      break;
    }
    case ModelKind::causal:
      needs("outcome");
      needs_numbers("binary");
      break;
    case ModelKind::survival:
    case ModelKind::competing_risks:
      needs("event_1");
      needs_numbers("times");
      break;
    case ModelKind::recurrent:
      needs("intensity");
      needs_numbers("times");
      break;
    case ModelKind::hurdle:
      needs("zero");
      needs("positive");
      needs_numbers("log_transform");
      break;
    case ModelKind::count: {
      needs("intensity");
      needs_numbers("ln_base_rate");
      needs_numbers("dispersion");
      const StoredForest& f = m.forest("intensity");
      const std::vector<double>&base = m.numbers.at("ln_base_rate"), &dispersion = m.numbers.at("dispersion");
      model_file_require(!f.classification && f.y_min == -0.5 && f.y_max == 0.5 && base.size() == 1 && std::isfinite(base[0]) &&
                             (dispersion.empty() || dispersion.size() == static_cast<std::size_t>(f.num_samples)),
                         "the numbers of a count model do not fit its forest");
      for (double v : dispersion) {
        model_file_require(v > 0 && std::isfinite(v), "the dispersion of a count model must be positive");
      }
      break;
    }
    case ModelKind::linear_part:
    case ModelKind::random_intercepts:
    case ModelKind::ordinal:
    case ModelKind::heteroskedastic:
    case ModelKind::censored:
    case ModelKind::log_response:
    case ModelKind::quantile:
    case ModelKind::nonparametric_errors:
    case ModelKind::bcf: {
      // the AugmentedFit (bart_augment.h, store_augmented_fit): its draws fit its dimensions and the forests
      const bool bcf = m.kind == ModelKind::bcf;
      const std::string main = bcf ? "mu" : "model";
      needs(main);
      for (const char* name : {"num_samples", "num_linear", "linear_center", "linear_scale", "num_groups", "num_levels", "heteroskedastic",
                               "variance_base", "has_effect_forest", "draws", "kept_sigsqs"}) {
        needs_numbers(name);
      }
      const auto one = [&](const char* name) {
        const std::vector<double>& v = m.numbers.at(name);
        model_file_require(v.size() == 1 && std::isfinite(v[0]) && v[0] >= 0 && v[0] == std::floor(v[0]), "the model file has a wrong \"" + std::string(name) + "\"");
        return v[0];
      };
      const double num_samples = one("num_samples"), num_linear = one("num_linear"), num_groups = one("num_groups"), num_levels = one("num_levels");
      const bool heteroskedastic = one("heteroskedastic") == 1, has_effect = one("has_effect_forest") == 1;
      const double per_sample = num_linear + (num_groups > 0 ? num_groups + 1 : 0) + (num_levels > 0 ? num_levels - 1 : 0);
      model_file_require(m.forest(main).num_samples == num_samples && m.numbers.at("linear_center").size() == num_linear &&
                             m.numbers.at("linear_scale").size() == num_linear && m.numbers.at("draws").size() == per_sample * num_samples &&
                             (num_levels == 0 || num_levels >= 3) && has_effect == bcf && heteroskedastic == m.has_forest("variance") &&
                             (heteroskedastic || num_levels > 0 || m.forest(main).classification ||
                              m.numbers.at("kept_sigsqs").size() == num_samples),
                         "the additions of the model file do not fit its forests");
      const bool own_errors = error_draws_of(m.numbers, m.forest(main).num_samples).any();  // throws unless its numbers fit together
      model_file_require(own_errors == (m.kind == ModelKind::nonparametric_errors) &&
                             (!own_errors || (num_groups == 0 && num_levels == 0 && !heteroskedastic && !m.forest(main).classification)),
                         "the error distribution of the model file does not fit its kind");
      if (heteroskedastic) {
        model_file_require(m.forest("variance").num_samples == num_samples, "the variance forest has other samples than the model");
      }
      if (m.numbers.count("variance_prior_sd") == 1) {  // the prior of the variance forest (2.4.0); absent: the default, 1.5
        const std::vector<double>& sd = m.numbers.at("variance_prior_sd");
        model_file_require(heteroskedastic && sd.size() == 1 && sd[0] > 0 && std::isfinite(sd[0]), "\"variance_prior_sd\" must be positive, for a heteroskedastic model");
      }
      if (m.kind == ModelKind::log_response) {
        const auto censored = m.numbers.find("censored");
        model_file_require(num_levels == 0 && !m.forest(main).classification && (censored == m.numbers.end() || censored->second == std::vector<double>{0}),
                           "a model of log(y) must be a regression without censoring");
      }
      const auto quantile = m.numbers.find("quantile");
      model_file_require((quantile != m.numbers.end()) == (m.kind == ModelKind::quantile), "\"quantile\" is for quantile models, which need it");
      if (m.kind == ModelKind::quantile) {
        const auto censored = m.numbers.find("censored");
        model_file_require(quantile->second.size() == 1 && quantile->second[0] > 0 && quantile->second[0] < 1, "the quantile must be between 0 and 1");
        const auto k = m.numbers.find("k");
        model_file_require(k == m.numbers.end() || (k->second.size() == 1 && k->second[0] > 0 && std::isfinite(k->second[0])), "the k of the quantile model must be positive");
        model_file_require(num_levels == 0 && !m.forest(main).classification && !heteroskedastic &&
                               (censored == m.numbers.end() || censored->second == std::vector<double>{0}),
                           "a quantile model must be a regression without censoring or a variance forest");
      }
      if (bcf) {
        needs("effect");
        model_file_require(m.forest("effect").num_samples == num_samples, "the effect forest has other samples than the model");
      }
      if (num_levels > 0) {
        model_file_require(m.kind == ModelKind::ordinal && m.texts.count("y_levels") == 1 && m.texts.at("y_levels").size() == num_levels,
                           "an ordinal model needs its kind and its levels");
      }
      if (m.numbers.count("ordinal_link") == 1) {  // the cloglog link of an ordinal model (2.3.0d); absent: probit
        model_file_require(num_levels > 0 && m.numbers.at("ordinal_link").size() == 1 && m.numbers.at("ordinal_link")[0] == 1,
                           "\"ordinal_link\" must be 1 (cloglog), for an ordinal model");
      }
      break;
    }
    case ModelKind::multiclass_sequential:
    case ModelKind::multiclass_probit_independent:
    case ModelKind::multiclass_logit:
    case ModelKind::multiclass_probit: {
      // the class labels in order, the class of every forest (forest_1, ... in this order), the class left to the end (sequential) or
      // the reference class (probit), and the covariances of the probit
      model_file_require(m.texts.count("class_labels") == 1 && m.texts.at("class_labels").size() >= 3, "the model file has no \"class_labels\"");
      needs_numbers("forest_class");
      needs_numbers("last_class");
      const auto num_classes = static_cast<double>(m.texts.at("class_labels").size());
      const std::vector<double>& forest_class = m.numbers.at("forest_class");
      const std::size_t d = m.forests.size();
      const bool independent = m.kind == ModelKind::multiclass_probit_independent || m.kind == ModelKind::multiclass_logit;
      model_file_require(static_cast<double>(d) == (independent ? num_classes : num_classes - 1) && forest_class.size() == d,
                         "the model file has the wrong number of forests for its classes");
      for (std::size_t k = 0; k < d; k++) {
        model_file_require(m.forests[k].first == "forest_" + std::to_string(k + 1), "the forests of a multiclass model must be forest_1, forest_2, ...");
        model_file_require(forest_class[k] >= 0 && forest_class[k] < num_classes && forest_class[k] == std::floor(forest_class[k]),
                           "the model file has a forest of a class that does not exist");
        model_file_require(m.forests[k].second.classification == (m.kind == ModelKind::multiclass_sequential),
                           "the forests do not match the kind of multiclass model");
      }
      const std::vector<double>& last = m.numbers.at("last_class");
      model_file_require(last.size() == 1 && (independent ? last[0] == -1 : (last[0] >= 0 && last[0] < num_classes)),
                         "the model file has a wrong \"last_class\"");
      if (m.kind == ModelKind::multiclass_probit) {
        needs_numbers("covariances");
        const double s = m.forests[0].second.num_samples;
        model_file_require(static_cast<double>(m.numbers.at("covariances").size()) == static_cast<double>(d * d) * s,
                           "the covariances of the model file do not fit its forests");
      }
      break;
    }
    default:
      break;
  }
}

bool single_forest_kind(ModelKind kind) { return kind == ModelKind::regression || kind == ModelKind::classification; }

// UTF-8 in its only valid form (no overlong codes, surrogates or codes above U+10FFFF), without null characters
bool file_valid_text(const std::string& text) {
  const std::size_t size = text.size();
  const auto byte = [&](std::size_t i) { return static_cast<unsigned int>(static_cast<unsigned char>(text[i])); };
  for (std::size_t i = 0; i < size;) {
    const unsigned int first = byte(i);
    if (first >= 1 && first < 0x80) {
      i++;
      continue;
    }
    const std::size_t more = first >= 0xC2 && first <= 0xDF ? 1 : (first & 0xF0) == 0xE0 ? 2 : first >= 0xF0 && first <= 0xF4 ? 3 : 0;
    if (more == 0 || more >= size - i) {
      return false;
    }
    for (std::size_t j = 1; j <= more; j++) {
      if ((byte(i + j) & 0xC0) != 0x80) {
        return false;
      }
    }
    const unsigned int second = byte(i + 1);
    if ((first == 0xE0 && second < 0xA0) || (first == 0xED && second > 0x9F) || (first == 0xF0 && second < 0x90) || (first == 0xF4 && second > 0x8F)) {
      return false;
    }
    i += more + 1;
  }
  return true;
}

}  // namespace

void check_class_labels(const std::vector<std::string>& labels) {
  model_file_require(labels.size() == 2, "a classification model has two labels of its classes, not " + std::to_string(labels.size()));
  model_file_require(labels[0] != labels[1], "the two classes of a model have the same label");
  model_file_require(file_valid_text(labels[0]) && file_valid_text(labels[1]), "the label of a class is not valid UTF-8, or has a null character");
}

bool known_kind(std::int64_t code) {
  switch (static_cast<ModelKind>(code)) {
    case ModelKind::regression:
    case ModelKind::classification:
    case ModelKind::causal:
    case ModelKind::survival:
    case ModelKind::competing_risks:
    case ModelKind::recurrent:
    case ModelKind::hurdle:
    case ModelKind::multiclass_sequential:
    case ModelKind::multiclass_probit_independent:
    case ModelKind::multiclass_probit:
    case ModelKind::multiclass_logit:
    case ModelKind::count:
    case ModelKind::linear_part:
    case ModelKind::log_response:
    case ModelKind::quantile:
    case ModelKind::random_intercepts:
    case ModelKind::ordinal:
    case ModelKind::heteroskedastic:
    case ModelKind::censored:
    case ModelKind::nonparametric_errors:
    case ModelKind::bcf:
      return true;
  }
  return false;
}

ForestView StoredForest::view() const {
  return {num_samples, num_trees, static_cast<int>(features.size()), forest.tree_start.data(), forest.split_attribute.data(), forest.value.data(),
          forest.left_child.data(), forest.missing_right.data()};
}

ResponseScale StoredForest::scale() const {
  ResponseScale s;
  s.classification = classification;
  s.y_min = y_min;
  s.y_max = y_max;
  return s;
}

bool StoredModel::has_forest(const std::string& role) const {
  for (const auto& f : forests) {
    if (f.first == role) {
      return true;
    }
  }
  return false;
}

const StoredForest& StoredModel::forest(const std::string& role) const {
  for (const auto& f : forests) {
    if (f.first == role) {
      return f.second;
    }
  }
  throw std::invalid_argument("the model has no forest \"" + role + "\"");
}

std::vector<std::uint8_t> serialize_model(const StoredModel& m, int single_forest_version) {
  model_file_require(known_kind(static_cast<std::int64_t>(m.kind)), "unknown kind of model");
  model_file_require(!m.columns.empty() && !m.forests.empty(), "a model needs the columns of its data and a forest");
  for (const auto& f : m.forests) {
    check_stored_forest(f.second, !single_forest_kind(m.kind));
  }
  FileWriter w;
  w.bytes.assign(FILE_MAGIC, FILE_MAGIC + sizeof FILE_MAGIC);
  const bool has_labels = m.kind == ModelKind::classification && m.texts.count("y_levels") == 1;
  model_file_require(single_forest_version >= 0 && single_forest_version <= 3, "the model file has versions 1, 2 and 3");
  if (single_forest_kind(m.kind) && !(has_labels && (single_forest_version == 0 || single_forest_version == FILE_VERSION_KINDS))) {
    // versions 1 and 2, as the bindings wrote them
    model_file_require(m.forests.size() == 1 && m.numbers.empty() && (m.texts.empty() || (has_labels && m.texts.size() == 1)),
                       "a regression or classification model is one forest and nothing else but the labels of the classes");
    model_file_require(single_forest_version != FILE_VERSION_KINDS, "version 3 of the model file holds a classification model with the labels of its classes, "
                                                                    "or another kind of model: this one is written in version 1 or 2");
    const StoredForest& f = m.forests[0].second;
    model_file_require(f.classification == (m.kind == ModelKind::classification), "the forest does not match the kind of model");
    w.integer(single_forest_version == 0 ? FILE_VERSION_COMPACT : single_forest_version);
    write_forest_settings(w, f);
    w.integer(m.use_missing_data);
    w.integer(m.missing_indicators);
    w.number(f.y_min);
    w.number(f.y_max);
    write_columns(w, m.columns);
    w.texts(f.features);
    if (single_forest_version == 1) {
      write_tree_arrays(w, f.forest);
    } else {
      write_tree_codes(w, f.view());
    }
    w.numbers(f.kept_sigsqs);
    return std::move(w.bytes);
  }
  check_stored_kind(m);
  w.integer(FILE_VERSION_KINDS);
  w.integer(static_cast<std::int64_t>(m.kind));
  w.integer(m.use_missing_data);
  w.integer(m.missing_indicators);
  write_columns(w, m.columns);
  w.integer(static_cast<std::int64_t>(m.forests.size()));
  for (const auto& f : m.forests) {
    w.text(f.first);
    write_forest_block(w, f.second);
  }
  w.integer(static_cast<std::int64_t>(m.numbers.size()));
  for (const auto& entry : m.numbers) {
    w.text(entry.first);
    w.numbers(entry.second);
  }
  w.integer(static_cast<std::int64_t>(m.texts.size()));
  for (const auto& entry : m.texts) {
    w.text(entry.first);
    w.texts(entry.second);
  }
  return std::move(w.bytes);
}

int model_file_version(const std::uint8_t* bytes, std::size_t size) {
  model_file_require(bytes != nullptr && size >= sizeof FILE_MAGIC + 8 && std::memcmp(bytes, FILE_MAGIC, sizeof FILE_MAGIC) == 0,
                     "this is not a file of a bartMachine model");
  FileReader r(bytes + sizeof FILE_MAGIC, size - sizeof FILE_MAGIC);
  const std::int64_t version = r.integer();
  model_file_require(version >= FILE_VERSION_ARRAYS, "the model file is damaged");
  model_file_require(version <= FILE_VERSION_KINDS, "the model file was written by a later version of bartMachine");
  return static_cast<int>(version);
}

std::int64_t model_file_kind_code(const std::uint8_t* bytes, std::size_t size) {
  if (model_file_version(bytes, size) != FILE_VERSION_KINDS) {
    return 0;
  }
  return FileReader(bytes + sizeof FILE_MAGIC + 8, size - sizeof FILE_MAGIC - 8).integer();
}

StoredModel deserialize_model(const std::uint8_t* bytes, std::size_t size) {
  const int version = model_file_version(bytes, size);
  FileReader r(bytes + sizeof FILE_MAGIC + 8, size - sizeof FILE_MAGIC - 8);
  StoredModel m;
  if (version == FILE_VERSION_ARRAYS || version == FILE_VERSION_COMPACT) {
    StoredForest f;
    read_forest_settings(r, f);
    m.use_missing_data = r.flag();
    m.missing_indicators = r.flag();
    f.y_min = r.number();
    f.y_max = r.number();
    m.columns = read_columns(r);
    f.features = r.texts(1);
    f.forest = version == FILE_VERSION_ARRAYS ? read_tree_arrays(r) : read_tree_codes(r, f.num_samples, f.num_trees, static_cast<int>(f.features.size()));
    f.kept_sigsqs = r.numbers();
    model_file_require(r.at_end(), "the model file is damaged");
    check_stored_forest(f);
    m.kind = f.classification ? ModelKind::classification : ModelKind::regression;
    m.forests.emplace_back("model", std::move(f));
    return m;
  }
  const std::int64_t kind = r.integer();
  model_file_require(known_kind(kind) && static_cast<ModelKind>(kind) != ModelKind::regression,
                     "the model file holds a kind of model that this version of bartMachine does not know (" + std::to_string(kind) + ")");
  m.kind = static_cast<ModelKind>(kind);
  m.use_missing_data = r.flag();
  m.missing_indicators = r.flag();
  m.columns = read_columns(r);
  const std::size_t num_forests = r.count(8);
  model_file_require(num_forests >= 1, "the model file is damaged");
  for (std::size_t k = 0; k < num_forests; k++) {
    std::string role = r.text();
    model_file_require(!m.has_forest(role), "the model file is damaged");
    m.forests.emplace_back(std::move(role), read_forest_block(r));
  }
  const std::size_t num_numbers = r.count(16);
  for (std::size_t k = 0; k < num_numbers; k++) {
    std::string name = r.text();
    model_file_require(m.numbers.count(name) == 0, "the model file is damaged");
    m.numbers[name] = r.numbers();
  }
  const std::size_t num_texts = r.count(16);
  for (std::size_t k = 0; k < num_texts; k++) {
    std::string name = r.text();
    model_file_require(m.texts.count(name) == 0, "the model file is damaged");
    m.texts[name] = r.texts(0);
  }
  model_file_require(r.at_end(), "the model file is damaged");
  check_stored_kind(m);
  return m;
}

// ---- the interface of the bindings' first version of this file (bindings/cpp/bart.cpp calls it) ---------------------------------

namespace {

StoredModel stored_of(const SavedModel& s) {
  StoredModel m;
  m.kind = s.classification ? ModelKind::classification : ModelKind::regression;
  m.use_missing_data = s.use_missing_data;
  m.missing_indicators = s.missing_indicators;
  for (const SavedColumn& c : s.columns) {
    m.columns.push_back({c.name, c.is_factor, c.levels});
  }
  StoredForest f;
  f.classification = s.classification;
  f.num_trees = s.num_trees;
  f.num_samples = s.num_samples;
  f.num_chains = s.num_chains;
  f.has_seed = s.has_seed;
  f.seed = s.seed;
  f.y_min = s.y_min;
  f.y_max = s.y_max;
  f.features = s.features;
  f.forest = s.forest;
  f.forest.leaf_y_avg.clear();
  f.kept_sigsqs = s.sigsqs;
  m.forests.emplace_back("model", std::move(f));
  if (!s.labels.empty()) {
    m.texts["y_levels"] = s.labels;
  }
  return m;
}

}  // namespace

std::vector<unsigned char> write_model_file(const SavedModel& model, int version) {
  return serialize_model(stored_of(model), version);
}

SavedModel read_model_file(const unsigned char* data, std::size_t size) {
  const StoredModel m = deserialize_model(data, size);
  model_file_require(single_forest_kind(m.kind),
                     "the model file holds a kind of model other than regression and classification: read it with deserialize_model()");
  const StoredForest& f = m.forests[0].second;
  SavedModel s;
  s.classification = f.classification;
  s.num_trees = f.num_trees;
  s.num_samples = f.num_samples;
  s.num_chains = f.num_chains;
  s.has_seed = f.has_seed;
  s.seed = f.seed;
  s.use_missing_data = m.use_missing_data;
  s.missing_indicators = m.missing_indicators;
  s.y_min = f.y_min;
  s.y_max = f.y_max;
  for (const StoredColumn& c : m.columns) {
    s.columns.push_back({c.name, c.is_factor, c.levels});
  }
  s.features = f.features;
  s.forest = f.forest;
  s.sigsqs = f.kept_sigsqs;
  if (m.kind == ModelKind::classification && m.texts.count("y_levels") == 1) {
    s.labels = m.texts.at("y_levels");
  }
  return s;
}

std::vector<unsigned char> encode_forest(const ForestView& forest) {
  FileWriter w;
  write_tree_codes(w, forest);
  return std::move(w.bytes);
}

ForestArrays decode_forest(const unsigned char* data, std::size_t size, int num_samples, int num_trees, int p) {
  FileReader r(data, size);
  ForestArrays f = read_tree_codes(r, num_samples, num_trees, p);
  model_file_require(r.at_end(), "the trees of this model are damaged");
  const ForestView view{num_samples, num_trees, p, f.tree_start.data(), f.split_attribute.data(), f.value.data(), f.left_child.data(), f.missing_right.data()};
  view.validate(f.value.size(), f.tree_start.size());
  return f;
}

}  // namespace bart
