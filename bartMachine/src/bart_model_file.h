#ifndef BARTMACHINE_MODEL_FILE_H
#define BARTMACHINE_MODEL_FILE_H

#include "bart_core.h"

#include "bart_forest.h"

#include <cstdint>
#include <map>
#include <string>
#include <utility>
#include <vector>

namespace bart {

// The model file: the bytes that every language writes and reads for a model, so that a model saved in one works in all
// (specification: bartMachine/inst/model_file_format.md). Little-endian whatever the machine, nothing depends on the platform.
//
// Versions 1 and 2 hold one BART model (regression or classification): version 1 with the arrays of the trees whole, byte for byte as the
// bindings of 2.2 wrote it (written on request; it reproduces the bindings' 2.2 reference files); version 2, the default, with the same
// header and the trees compact (the encoding of the session that shrank saved models, about half the size). Version 3 holds any kind of model: a kind code, the columns of the
// training data, any number of BART models by role (trees compact), and named arrays of numbers and of texts. A new kind of model adds a
// kind code (and the roles and names it uses) without changing the layout; a reader refuses a kind code it does not know, and a reader
// of an older version refuses a later one by its version number. Every version is read forever.

enum class ModelKind : std::int64_t {
  regression = 1,       // versions 1 and 2; one forest "model"
  classification = 2,   // one forest "model"; versions 1 and 2 without the labels of its classes, version 3 with them: texts "y_levels", the
                        // label of the class coded 1, whose probability is predicted, first
  causal = 10,          // forests "outcome" and, if estimated, "propensity"
  survival = 11,        // forest "event_1"
  competing_risks = 12, // forests "event_1", ..., "event_C"
  recurrent = 13,       // forest "intensity"
  hurdle = 14,          // forests "zero" and "positive"
  count = 15,           // forest "intensity": log f(x) of a Poisson or negative binomial model with the mean exposure exp(ln_base_rate) f(x)
                        // (bart_log_linear.h); numbers "ln_base_rate" and "dispersion" (kappa of every kept sample, empty: Poisson)
  multiclass_sequential = 20,          // forests "forest_1", ..., "forest_<K-1>": the binary models (bart_multiclass.h)
  multiclass_probit_independent = 21,  // forests "forest_1", ..., "forest_<K>": the utilities
  multiclass_probit = 22,              // forests "forest_1", ..., "forest_<K-1>": the utilities, and their covariance
  multiclass_logit = 23,               // forests "forest_1", ..., "forest_<K>": the log class weights of the multinomial logistic model
  // the additions to the sampler (bart_augment.h). One forest "model" (the mean forest, as a regression or probit model) and the AugmentedFit
  // as numbers (store_augmented_fit in bart_augment.h); the code names the most specific addition, in this order: ordinal, heteroskedastic,
  // random intercepts, linear part (a model may combine them; all four store the same)
  linear_part = 30,
  random_intercepts = 31,
  ordinal = 32,                        // texts "y_levels": the K levels in order
  heteroskedastic = 33,                // forest "variance": the variance forest, its samples aligned with the mean forest's
  bcf = 34,                            // Bayesian causal forest: forests "mu" (its last feature the propensity), "effect", and, if estimated,
                                       // "propensity" (a probit model of the treatment on the covariates)
  censored = 35,                       // a censored regression (AFT, interval) without other additions: it predicts as a regression, with the
                                       // number "censored" = 1 (any of the kinds 30-34 may have it too)
  log_response = 36,                   // a regression of log(y) that predicts on the scale of y (response_transform = "log"), with any of the parts of
                                       // 30, 31 and 33 or none of them; all numbers are on the logarithmic scale
  quantile = 37,                       // quantile BART: a regression whose predictions are of the quantile "quantile" of the response, with any of the parts of 30 and 31
                                       // or none of them. The range (y_min, y_max) of its forest is shifted (Settings::centered_quantile)
  nonparametric_errors = 38,           // a regression whose errors are a Dirichlet-process mixture of normals (bart_dpm.h, store_error_draws), with a
                                       // linear part (as 30) or without
  // reserved: 24-29 multiclass, 39 additions to the sampler
};
// The kinds this version reads
bool known_kind(std::int64_t code);

// A column of the training data: its name, and for a factor its levels
struct StoredColumn {
  std::string name;
  bool is_factor = false;
  std::vector<std::string> levels;
};

// One BART model: its settings, the columns of its model matrix (features), its trees and, for regression, the sigma^2 draw of each
// kept sample
struct StoredForest {
  bool classification = false;
  int num_trees = 1;
  int num_samples = 1;
  int num_chains = 1;
  bool has_seed = false;
  std::int32_t seed = 0;
  double y_min = 0, y_max = 1;
  std::vector<std::string> features;
  ForestArrays forest;  // leaf_y_avg is not stored
  std::vector<double> kept_sigsqs;
  ForestView view() const;
  ResponseScale scale() const;
};

struct StoredModel {
  ModelKind kind = ModelKind::regression;
  bool use_missing_data = false, missing_indicators = false;
  std::vector<StoredColumn> columns;
  std::vector<std::pair<std::string, StoredForest>> forests;  // by role, in this order
  // what else the kind needs, by name; written sorted by name
  std::map<std::string, std::vector<double>> numbers;
  std::map<std::string, std::vector<std::string>> texts;

  // the forest of a role; throws if there is none
  const StoredForest& forest(const std::string& role) const;
  bool has_forest(const std::string& role) const;
};

// The labels of a classification, as a file must hold them: two, different, in UTF-8 and without null characters (which end a text in C).
// Throws std::invalid_argument otherwise.
void check_class_labels(const std::vector<std::string>& labels);

// Regression and classification (one forest "model") as version single_forest_version, every other kind as version 3. single_forest_version 0,
// the default, is the version that holds all of the model: 3 for a classification with labels (texts "y_levels"), else 2. Versions 1 and 2, on
// request, leave the labels out; version 3 needs them. Throws std::invalid_argument if the model is not consistent (e.g. a regression without
// exactly one forest, or invalid trees).
std::vector<std::uint8_t> serialize_model(const StoredModel& model, int single_forest_version = 0);
// Reads every version; throws std::invalid_argument for a file that is not a model, damaged, cut short, of a later version or of an
// unknown kind. Every forest is validated, so a damaged file cannot make the engine read outside its memory.
StoredModel deserialize_model(const std::uint8_t* bytes, std::size_t size);
// The version of a file, without reading the rest
int model_file_version(const std::uint8_t* bytes, std::size_t size);
// The kind code that a file of version 3 names, which this version may not know, without reading the rest; 0 for versions 1 and 2, which do not
// name it (a regression or a classification)
std::int64_t model_file_kind_code(const std::uint8_t* bytes, std::size_t size);

// The single-model interface (one regression or classification model), which bindings/cpp/bart.cpp and the first version of this file use
struct SavedColumn {
  std::string name;
  bool is_factor = false;
  std::vector<std::string> levels;  // sorted by their bytes
};
struct SavedModel {
  bool classification = false;
  int num_trees = 1, num_samples = 1, num_chains = 1;
  bool has_seed = false;
  int seed = 0;
  bool use_missing_data = false, missing_indicators = false;
  double y_min = 0, y_max = 0;  // the range the trees of a regression are scaled to
  std::vector<SavedColumn> columns;
  std::vector<std::string> features;  // the columns the trees split on
  ForestArrays forest;                // without leaf_y_avg, which the file does not hold
  std::vector<double> sigsqs;         // a draw of sigma^2 per kept sample (regression)
  std::vector<std::string> labels;    // of the classes, that of the class coded 1 first; empty if they are not known, and for a regression
};
// version as single_forest_version of serialize_model()
std::vector<unsigned char> write_model_file(const SavedModel& model, int version = 0);
// Reads every version; another kind of model than these two is refused with a message that names deserialize_model()
SavedModel read_model_file(const unsigned char* data, std::size_t size);
// The trees alone in the compact encoding (versions 2 and 3). The forest must be valid.
std::vector<unsigned char> encode_forest(const ForestView& forest);
// Throws std::invalid_argument if the bytes are not a forest of num_samples * num_trees trees on p features
ForestArrays decode_forest(const unsigned char* data, std::size_t size, int num_samples, int num_trees, int p);

}  // namespace bart

#endif
