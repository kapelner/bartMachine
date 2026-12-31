// The engine's C interface (bindings/c/bart.h) with C++'s ownership and Stata's errors
#ifndef BARTMACHINE_STATA_ENGINE_HPP
#define BARTMACHINE_STATA_ENGINE_HPP

#include "bart.h"
#include "host.hpp"
#include "json.hpp"

#include <cmath>
#include <cstdint>
#include <functional>
#include <limits>
#include <memory>

const double NONE = std::nan("");

// Throws what a call of the engine reported
inline void check(bart_status status) {
  if (status == BART_OK) {
    return;
  }
  if (status == BART_INTERRUPTED) {
    throw Break();
  }
  throw Fail(198, std::string("bartmachine: ") + bart_last_error());
}

// A text that the engine writes into a buffer: f(buffer, &size)
template <class F>
std::string text_of(F f) {
  std::size_t size = 0;
  check(f(static_cast<char*>(nullptr), &size));
  std::string out(size, 0);
  check(f(&out[0], &size));
  return out.c_str();
}

template <class T, void (*FREE)(T*)>
struct Freed {
  void operator()(T* p) const { FREE(p); }
};
using ModelPointer = std::unique_ptr<bart_model, Freed<bart_model, bart_free>>;
using MulticlassPointer = std::unique_ptr<bart_multiclass, Freed<bart_multiclass, bart_multiclass_free>>;
using WrapperPointer = std::unique_ptr<bart_wrapper, Freed<bart_wrapper, bart_wrapper_free>>;
using ExtendedPointer = std::unique_ptr<bart_extended, Freed<bart_extended, bart_extended_free>>;
using BcfPointer = std::unique_ptr<bart_bcf, Freed<bart_bcf, bart_bcf_free>>;
using BuildPointer = std::unique_ptr<bart_build, Freed<bart_build, bart_build_free>>;
using TablePointer = std::unique_ptr<bart_table, Freed<bart_table, bart_table_free>>;
using FigurePointer = std::unique_ptr<bart_figure, Freed<bart_figure, bart_figure_free>>;

class Results {
 public:
  explicit Results(bart_results* r) : results_(r) {}
  const bart_results* get() const { return results_.get(); }
  std::vector<double> operator[](const char* name) const {
    const int i = bart_results_index(get(), name);
    if (i < 0) {
      throw Fail(198, std::string("bartmachine: the engine gave no result ") + name + " (a bug: please report it)");
    }
    const double* const v = bart_results_values(get(), i);
    return std::vector<double>(v, v + bart_results_length(get(), i));
  }
  bool has(const std::string& name) const { return bart_results_index(get(), name.c_str()) >= 0; }
  // the texts of a result, of the checks of models; empty: it has numbers
  std::vector<std::string> texts(const std::string& name) const {
    const int i = bart_results_index(get(), name.c_str());
    std::vector<std::string> out;
    for (int64_t j = 0; i >= 0 && j < bart_results_num_texts(get(), i); j++) {
      out.emplace_back(bart_results_text(get(), i, j));
    }
    return out;
  }

 private:
  std::unique_ptr<bart_results, Freed<bart_results, bart_results_free>> results_;
};

struct Factor {
  std::vector<std::string> levels;  // sorted by their bytes
  std::vector<int32_t> codes;       // -1: missing
};

// The predictors, a column each
struct Predictors {
  std::vector<std::string> names;
  std::vector<char> is_factor;
  std::vector<std::vector<double>> numbers;  // empty for a factor
  std::vector<Factor> factors;               // empty for numbers
  int num_rows = 0;
  std::vector<char> incomplete;  // by row: a predictor is missing
  std::vector<std::string> where_missing;  // "<variable> (<how many>)"

  bool any_incomplete() const { return !where_missing.empty(); }
  std::vector<int> complete_rows() const;
  Predictors at(const std::vector<int>& rows) const;
};

// As the engine takes them; the numbers stay those of the predictors, which must outlive it. for_model: new data for a model, which knows what is a factor
class Table {
 public:
  Table(const Predictors& x, bool for_model);
  const bart_table* get() const { return table_.get(); }

 private:
  TablePointer table_;
  std::vector<std::vector<double>> all_missing_;
};

// The options of a fit by the engine's names, as they were given, for the engine. names: the columns that cov_prior_vec and the interaction constraints
// are about.
class EngineOptions {
 public:
  // defaults: those of what is not given, if they are not those of a plain model (a causal forest's)
  EngineOptions(const Json& given, const std::vector<std::string>& names, bool classification, const bart_options* defaults = nullptr);
  EngineOptions(const EngineOptions&) = delete;
  const bart_options* get() const { return &options_; }

 private:
  bart_options options_;
  std::vector<double> weights_;
  std::vector<int32_t> group_starts_, group_columns_;
};

// Shows how far a fit is, a dot per tenth, and stops it at the Break key
class Progress {
 public:
  explicit Progress(bool log) : log_(log) {}
  ~Progress();
  static int report(double share, void* self);

 private:
  bool log_;
  int shown_ = 0;
};

// The last results of the commands on a model, which bartmachine_graph draws: num_plot (0: all; -1: the default) -> the figure
using MakeFigure = std::function<bart_figure*(int num_plot)>;

struct Fitted {
  ModelPointer model;  // one of the five
  MulticlassPointer multiclass;
  WrapperPointer wrapper;
  ExtendedPointer extended;  // with a linear part, random intercepts, a censored or ordinal response, heteroskedastic noise, nonparametric errors, or of the logarithm of the response
  BcfPointer bcf;
  ModelPointer extended_trees;  // the trees of extended, as a model of their own

  std::string depvar;  // "" for a model from a file without its JSON file
  std::string second;  // the treatment of a causal model, the event of a survival model
  std::string id;      // of recurrent events: the variable that says whose observation it is
  std::vector<std::string> indepvars, factorvars;
  std::vector<double> classes;       // the two values of the response, the one whose probability is predicted last; empty: not known
  std::vector<std::string> labels;   // the value labels of the two classes (the predicted one first), if the response has them
  std::map<std::string, double> values;  // multiclass and ordinal: the values of the response by its value labels
  Json options = Json::object();
  int num_rows = -1;  // -1: not known
  std::uint64_t data_mark = 0;  // of the predictors of the fit (mark_of()), by which the checks notice other data; 0: a model from a file, or of recurrent events
  // of an ordinal model of this session, to fit others like it: linear_covariates(), random_intercepts() and ordinal_link() (0 probit, 1 cloglog; -1: not known)
  std::vector<std::string> linear;
  std::string group;
  int ordinal_link = -1;
  int num_variance_trees = -1;  // of a heteroskedastic model of this session, likewise: num_variance_trees()
  int num_subjects = -1;        // of recurrent events of this session
  double conf_level = 0.95;  // of a causal forest: that of the fit, which its results do not say
  std::map<std::string, MakeFigure> figures;

  std::string kind() const;
  const bart_model* trees() const { return extended != nullptr ? extended_trees.get() : model.get(); }  // null: of another kind
  bool ordinal() const { return extended != nullptr && bart_extended_kind(extended.get()) == BART_KIND_ORDINAL; }
  bool classification() const {  // of two classes
    return extended != nullptr ? bart_extended_is_classification(extended.get()) != 0 : model != nullptr && bart_is_classification(model.get()) != 0;
  }
  bool of_log() const { return extended != nullptr && bart_extended_is_log_response(extended.get()) != 0; }  // response_transform(log)
  bool heteroskedastic() const { return extended != nullptr && bart_extended_is_heteroskedastic(extended.get()) != 0; }
  double quantile() const { return extended == nullptr ? std::numeric_limits<double>::quiet_NaN() : bart_extended_quantile(extended.get()); }  // NaN: not a model of one
  bool use_missing() const { return options["use_missing_data"].truth(); }
  std::vector<std::string> features() const;
};

// graphs.cpp: the commands of Stata that draw a figure
struct Drawing {
  std::vector<std::string> names;             // of the variables
  std::vector<std::vector<double>> columns;  // of the same length; NaN: missing
  std::vector<std::string> commands;
};
// first: the number of the first panel in the names of the variables, for a drawing that is added to another. of_check: of a check of a model, where three
// and more panels one above the other make the graph higher, and a vertical line stands before the bars
Drawing draw(const std::vector<Json>& parts, const std::string& name, int columns, bool opacity, std::size_t first = 1, bool of_check = false);

std::string number_in_graph(double value);

#endif
