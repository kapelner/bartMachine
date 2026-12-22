// What the ado files do, on the engine. Every function here is a command (COMMANDS, at the end): it reads the local macros of its ado file from the session,
// asks for its data, computes with the engine, and gives back macros, matrices and new variables (host.hpp). The package computes no statistics itself but
// the standard deviations of bartmachine_importance and the quantiles at which bartmachine_pd evaluates a variable, which are those of R's pd_plot().
//
// All options after the comma are parsed here and not by Stata's syntax, so that the parsing is tested: an option is name or name(value), in lowercase, and
// cannot be abbreviated.
#include "engine.hpp"

#include <algorithm>
#include <cctype>
#include <cstdlib>
#include <cstring>
#include <numeric>
#include <sstream>
#include <thread>

namespace {

using Texts = std::vector<std::string>;
using Numbers = std::vector<double>;
using Rows = std::vector<std::vector<double>>;

const std::size_t MATRIX_ROWS = 800;  // the largest matrix of Stata/BE; longer results are not returned as matrices
const char* const DEFAULT_MODEL = "bartmachine";

// ---- Options

struct EngineOption {
  const char* name;  // the engine's
  const char* kind;
};

// Stata's name of every option of the engine. The defaults are the engine's and are not written down here: an option that is not given is not passed.
const std::map<std::string, EngineOption> ENGINE_OPTIONS = {
    {"trees", {"num_trees", "int"}},
    {"burnin", {"num_burn_in", "int"}},
    {"samples", {"num_samples", "int"}},
    {"alpha", {"alpha", "real"}},
    {"beta", {"beta", "real"}},
    {"k", {"k", "real"}},
    {"q", {"q", "real"}},
    {"nu", {"nu", "real"}},
    {"mhprobsteps", {"mh_prob_steps", "reals"}},
    {"chains", {"num_chains", "int"}},
    {"thin", {"thin", "int"}},
    {"numcuts", {"num_cuts", "int"}},
    {"dispersedstarts", {"dispersed_starts", "flag"}},
    {"changeanynode", {"change_any_node", "flag"}},
    {"samplek", {"sample_k", "flag"}},
    {"sparse", {"sparse", "flag"}},
    {"warmstart", {"num_warm_start", "int"}},
    {"factororders", {"factor_orders", "int"}},
    {"usemissing", {"use_missing_data", "flag"}},
    {"missingindicators", {"missing_indicators", "flag"}},
    {"ssqy", {"s_sq_y", "word"}},
    {"sigsqest", {"sig_sq_est", "real"}},
    {"seed", {"seed", "int"}},
    {"covpriorvec", {"cov_prior_vec", "reals"}},
    {"interactionconstraints", {"interaction_constraints", "groups"}},
    {"keepleafyavg", {"keep_leaf_y_avg", "flag"}},
};

double number_option(const std::string& name, const std::string& text, bool integer = false) {
  const std::string given = trim(text);
  char* after = nullptr;
  const bool plain = !given.empty() && given.find_first_not_of("0123456789+-.eE") == std::string::npos;  // no hexadecimal numbers, inf or nan
  const double value = plain ? std::strtod(given.c_str(), &after) : 0;
  if (!plain || *after != 0 || !std::isfinite(value) || (integer && value != std::floor(value))) {
    throw Fail(198, "option " + name + "() takes " + (integer ? "an integer" : "a number") + ", not `" + text + "'");
  }
  return value;
}

// Numbers separated by blanks or commas; a/b counts from a to b by 1 and a(d)b by d, as in Stata's numlists (its other forms are not read)
Numbers numlist(const std::string& name, std::string text, bool integer = false) {
  std::replace(text.begin(), text.end(), ',', ' ');
  Numbers out;
  for (const std::string& token : split_words(text)) {
    const std::size_t slash = token.find('/'), open = token.find('('), close = token.find(')');
    const bool ranged = slash != std::string::npos && slash > 0 && slash + 1 < token.size() && open == std::string::npos;
    const bool stepped = open != std::string::npos && open > 0 && close != std::string::npos && close > open + 1 && close + 1 < token.size();
    if (!ranged && !stepped) {
      out.push_back(number_option(name, token));
      continue;
    }
    const double first = number_option(name, token.substr(0, ranged ? slash : open));
    const double step = ranged ? 1 : number_option(name, token.substr(open + 1, close - open - 1));
    const double last = number_option(name, token.substr(1 + (ranged ? slash : close)));
    const double count = step > 0 ? std::floor((last - first) / step + 1e-9) + 1 : 0;
    if (!(step > 0) || last < first || count > 1e7) {
      throw Fail(198, "option " + name + "(): `" + token + "' is not an increasing range");
    }
    for (int j = 0; j < static_cast<int>(count); j++) {
      out.push_back(first + j * step);
    }
  }
  if (out.empty()) {
    throw Fail(198, "option " + name + "() is empty");
  }
  if (integer) {
    for (const double v : out) {
      if (v != std::floor(v)) {
        throw Fail(198, "option " + name + "() takes integers, not " + shortest(v));
      }
    }
  }
  return out;
}

struct GivenOption {
  std::string name, value;
  bool has_value = false;
};

// `a b(1 2) c("x y")`
std::vector<GivenOption> split_options(const std::string& text) {
  std::vector<GivenOption> out;
  std::size_t i = 0;
  const std::size_t n = text.size();
  while (i < n) {
    if (std::isspace(static_cast<unsigned char>(text[i])) != 0 || text[i] == ',') {
      i++;
      continue;
    }
    GivenOption option;
    std::size_t end = i;
    while (end < n && is_name("a" + std::string(1, text[end]))) {
      end++;
    }
    option.name = text.substr(i, end - i);
    if (!is_name(option.name, 1000)) {
      throw Fail(198, "option " + split_words(text.substr(i))[0] + " not allowed");
    }
    i = end;
    if (i < n && text[i] == '(') {
      const std::size_t start = ++i;
      int depth = 1;
      bool in_quotes = false;
      for (; i < n && depth > 0; i++) {
        if (text[i] == '"') {
          in_quotes = !in_quotes;
        } else if (!in_quotes) {
          depth += text[i] == '(' ? 1 : text[i] == ')' ? -1 : 0;
        }
      }
      if (depth > 0) {
        throw Fail(198, "option " + option.name + "(): unbalanced parentheses");
      }
      option.value = trim(text.substr(start, i - 1 - start));
      option.has_value = true;
    }
    out.push_back(option);
  }
  return out;
}

Json convert(const std::string& name, const std::string& kind, const GivenOption& given) {
  if (kind == "flag") {
    if (given.has_value) {
      throw Fail(198, "option " + name + " takes no value");
    }
    return Json(true);
  }
  if (given.value.empty()) {
    throw Fail(198, "option " + name + "() needs a value");
  }
  if (kind == "int" || kind == "real") {
    const double v = number_option(name, given.value, kind == "int");
    if (kind == "int" && std::fabs(v) < 2147483648.0) {
      return Json(static_cast<int>(v));
    }
    return Json(v);
  }
  if (kind == "reals" || kind == "ints") {
    return Json::array_of(numlist(name, given.value, kind == "ints"));
  }
  std::string bare = given.value;
  std::replace(bare.begin(), bare.end(), '"', ' ');
  const Texts parts = split_words(bare);
  if (kind == "word") {
    if (parts.size() != 1) {
      throw Fail(198, "option " + name + "() takes one word");
    }
    return Json(parts[0]);
  }
  if (kind == "words") {
    return Json::array_of(parts);
  }
  // groups: interactionconstraints(x1 x2, x3 group), the groups of variables that may interact
  Json groups = Json::array();
  std::istringstream in(given.value + ",");
  for (std::string group; std::getline(in, group, ',');) {
    const Texts members = split_words(group);
    if (members.empty()) {
      throw Fail(198, "option " + name + "(): an empty group");
    }
    groups.items().push_back(Json::array_of(members));
  }
  return groups;
}

using Kinds = std::map<std::string, std::string>;
const Kinds COMMON = {{"threads", "int"}, {"nolog", "flag"}, {"log", "flag"}};  // of every command that computes

Kinds with(Kinds a, const Kinds& b) {
  a.insert(b.begin(), b.end());
  return a;
}

struct Options {
  Json mine = Json::object();    // those of the command, by Stata's names
  Json engine = Json::object();  // those of the engine, by the engine's names

  bool has(const std::string& name) const { return mine.has(name); }
  double number(const std::string& name, double otherwise) const { return has(name) ? mine[name].number() : otherwise; }
  int integer(const std::string& name, int otherwise) const {
    const double v = number(name, otherwise);
    if (std::fabs(v) > 2147483647.0) {
      throw Fail(198, "option " + name + "() is too large");
    }
    return static_cast<int>(v);
  }
  std::string word(const std::string& name, const std::string& otherwise) const { return has(name) ? mine[name].text() : otherwise; }
  bool log() const { return !has("nolog"); }

  // threads(#), else the environment variable BARTMACHINE_THREADS, else all processors
  int threads() const {
    if (has("threads")) {
      if (integer("threads", 1) < 1) {
        throw Fail(198, "option threads() takes a positive integer");
      }
      return integer("threads", 1);
    }
    const char* const given = std::getenv("BARTMACHINE_THREADS");
    const int count = given != nullptr ? std::atoi(given) : 0;
    return count > 0 ? count : std::max(1, static_cast<int>(std::thread::hardware_concurrency()));
  }

  // level(#), else Stata's c(level), in percent. The confidence level (conf_level) is a hundredth of it.
  double level() const {
    const std::string& standard = session().get("clevel");
    const double percent = has("level") ? mine["level"].number() : number_option("level", standard.empty() ? "95" : standard);
    if (!(percent >= 10 && percent < 100)) {
      throw Fail(198, "option level() must be between 10 and 99.99");
    }
    return percent;
  }
  double conf_level() const { return level() / 100; }
};

std::string lowercase(std::string text) {
  std::transform(text.begin(), text.end(), text.begin(), [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
  return text;
}

// The options of a command. A flag of the engine can be turned off with no<name>.
Options read_options(const Kinds& own, bool engine = true) {
  Options out;
  Texts seen;
  for (const GivenOption& given : split_options(session().get("options"))) {
    const std::string name = lowercase(given.name);
    if (contains(seen, name)) {
      throw Fail(198, "option " + name + " given twice");
    }
    seen.push_back(name);
    const auto mine = own.find(name);
    const auto its = ENGINE_OPTIONS.find(name);
    const auto off = name.compare(0, 2, "no") == 0 ? ENGINE_OPTIONS.find(name.substr(2)) : ENGINE_OPTIONS.end();
    if (mine != own.end()) {
      out.mine.set(name, convert(name, mine->second, given));
    } else if (engine && its != ENGINE_OPTIONS.end()) {
      out.engine.set(its->second.name, convert(name, its->second.kind, given));
    } else if (engine && off != ENGINE_OPTIONS.end() && std::strcmp(off->second.kind, "flag") == 0) {
      if (given.has_value) {
        throw Fail(198, "option " + name + " takes no value");
      }
      out.engine.set(off->second.name, Json(false));
    } else {
      throw Fail(198, "option " + name + (given.has_value ? "()" : "") + " not allowed");
    }
  }
  return out;
}

// ---- Data

std::size_t size(int a, int b = 1) { return static_cast<std::size_t>(a) * static_cast<std::size_t>(b); }

// The levels (sorted by their bytes) and codes of texts, "" for a missing value
Factor factor_of(const Texts& texts) {
  Factor out;
  for (const std::string& t : texts) {
    if (!t.empty()) {
      out.levels.push_back(t);
    }
  }
  std::sort(out.levels.begin(), out.levels.end());
  out.levels.erase(std::unique(out.levels.begin(), out.levels.end()), out.levels.end());
  for (const std::string& t : texts) {
    out.codes.push_back(t.empty() ? -1 : static_cast<int32_t>(std::lower_bound(out.levels.begin(), out.levels.end(), t) - out.levels.begin()));
  }
  return out;
}

// A numeric variable at these observations, NaN for Stata's missing values
Numbers numeric(const std::string& variable, const std::vector<int>& rows) {
  const Column& c = session().column(variable);
  if (c.is_text) {
    throw Fail(109, "variable " + variable + " is a string variable: write it as a factor, i." + variable);
  }
  Numbers out;
  out.reserve(rows.size());
  for (const int i : rows) {
    out.push_back(c.numbers[size(i)]);
  }
  return out;
}

// The levels of a factor are the variable's value labels where it has them, else its numbers without trailing zeros, else the strings themselves
Texts level_texts(const std::string& variable, const std::vector<int>& rows) {
  const Column& c = session().column(variable);
  const Column* const labels = session().labels(variable);
  Texts out;
  out.reserve(rows.size());
  for (const int row : rows) {
    const std::size_t i = size(row);
    if (c.is_text) {
      out.push_back(c.texts[i]);
    } else if (std::isnan(c.numbers[i])) {
      out.emplace_back();
    } else {
      out.push_back(labels != nullptr && !labels->texts[i].empty() ? labels->texts[i] : shortest(c.numbers[i]));
    }
  }
  return out;
}

Predictors predictors(const Texts& indepvars, const Texts& factorvars, const std::vector<int>& rows) {
  Texts factors;
  for (const std::string& v : indepvars) {
    if (contains(factorvars, v)) {
      factors.push_back(v);
    }
  }
  session().need(indepvars, factors);
  Predictors x;
  x.names = indepvars;
  x.num_rows = static_cast<int>(rows.size());
  x.incomplete.assign(rows.size(), 0);
  for (const std::string& v : indepvars) {
    const bool is_factor = contains(factors, v);
    x.is_factor.push_back(is_factor ? 1 : 0);
    x.factors.push_back(is_factor ? factor_of(level_texts(v, rows)) : Factor());
    x.numbers.push_back(is_factor ? Numbers() : numeric(v, rows));
    int missing = 0;
    for (std::size_t i = 0; i < rows.size(); i++) {
      if (is_factor ? x.factors.back().codes[i] < 0 : std::isnan(x.numbers.back()[i])) {
        x.incomplete[i] = 1;
        missing++;
      }
    }
    if (missing > 0) {
      x.where_missing.push_back(v + " (" + std::to_string(missing) + ")");
    }
  }
  return x;
}

Predictors predictors_of(const Fitted& fitted, const std::vector<int>& rows) { return predictors(fitted.indepvars, fitted.factorvars, rows); }

Numbers response(const std::string& variable, const std::vector<int>& rows) {
  Numbers y = numeric(variable, rows);
  for (const double v : y) {
    if (std::isnan(v)) {
      throw Fail(416, "missing values in the response " + variable);
    }
  }
  return y;
}

// The value label of every value of y, if the variable has a different one for each of them; else empty
std::map<double, std::string> value_texts(const std::string& variable, const std::vector<int>& rows, const Numbers& y) {
  const Column* const labels = session().labels(variable);
  std::map<double, std::string> out;
  if (labels == nullptr) {
    return out;
  }
  for (std::size_t i = 0; i < y.size(); i++) {
    const std::string& text = labels->texts[size(rows[i])];
    if (text.empty()) {
      return {};
    }
    out[y[i]] = text;
  }
  Texts distinct;
  for (const auto& v : out) {
    if (contains(distinct, v.second)) {
      return {};
    }
    distinct.push_back(v.second);
  }
  return out;
}

std::vector<int> estimation_rows() { return session().selected(session().get("touse")); }

// Asks for all of these at once: the variables (those that are not ""), the touse, and the value labels
void need_all(Texts variables, const Texts& others, const Texts& with_labels) {
  variables.push_back(session().get("touse"));
  for (const std::string& v : others) {
    if (!v.empty()) {
      variables.push_back(v);
    }
  }
  session().need(variables, with_labels);
}

// ---- Models

std::map<std::string, std::shared_ptr<Fitted>>& models() {
  static auto* const all = new std::map<std::string, std::shared_ptr<Fitted>>;  // never destroyed, as Stata may exit while threads run
  return *all;
}

// The model of that name. any_kind: also a multiclass model or a model built on the fits
Fitted& model_named(const std::string& name, bool any_kind = false) {
  if (name.empty()) {
    throw Fail(301, "last estimates not found: fit a model with bartmachine, or load one with bartmachine_use");
  }
  const auto found = models().find(name);
  if (found == models().end()) {
    throw Fail(301, "the model " + name + " is not in memory: models are lost by bartmachine_drop and when Stata exits. Fit it again, or load it with bartmachine_use");
  }
  Fitted& fitted = *found->second;
  if (!any_kind && fitted.model == nullptr) {
    throw Fail(198, "the model is a " + fitted.kind() + " model: this command is for the regressions and classifications of bartmachine");
  }
  return fitted;
}

Fitted& current(bool any_kind = false) { return model_named(session().get("model"), any_kind); }  // that of e(model_name)

std::string new_model_name(const Options& options) {
  const std::string name = options.word("name", DEFAULT_MODEL);
  if (!is_name(name)) {
    throw Fail(198, "option name(): " + name + " is not a valid name");
  }
  return name;
}

Numbers average_columns(const Numbers& x, int n, int m) {
  Numbers out(size(m));
  check(bart_reduce(x.data(), n, m, 0, 1, 0, out.data()));
  return out;
}

void say_lines(const std::string& text) {
  std::istringstream lines(text.substr(0, text.find_last_not_of('\n') + 1));  // no blank lines at the end
  for (std::string line; std::getline(lines, line);) {
    say(line);
  }
}

// What the option verbose shows: a message or warning of R, from the engine (f(buffer, &size)); an empty text is none
template <class F>
void say_text(F f) {
  say_lines(text_of(f));
}

// R's messages before the sampler starts. The level whose probability is predicted is named by its value label, if it has one.
void say_fit_messages(const Table& table, const EngineOptions& engine, const std::string& target) {
  const int32_t whole = session().get("integer") == "1" ? 1 : 0;  // the storage type of the response
  say_text([&](char* buffer, std::size_t* bytes) {
    return bart_fit_messages(table.get(), engine.get(), target.empty() ? nullptr : target.c_str(), whole, buffer, bytes);
  });
}

// R's warning when no variable can be selected
void say_permutations(const Options& options, int permutations, double alpha) {
  if (options.has("verbose")) {
    say_text([&](char* buffer, std::size_t* bytes) { return bart_permutations_warning(permutations, alpha, buffer, bytes); });
  }
}

Numbers inclusion_proportions(const bart_model* model, bool count_trees = false) {
  Numbers out(size(bart_num_features(model)));
  check(bart_inclusion_shares(model, count_trees ? 1 : 0, out.data()));
  return out;
}

bool is_number(const std::string& text) {
  char* after = nullptr;
  const double v = std::strtod(text.c_str(), &after);
  return !text.empty() && *after == 0 && std::isfinite(v);
}

// A class of a multiclass model as it is shown: 1 for the "1.0" that the file holds
std::string class_text(const std::string& label) { return is_number(label) ? shortest(std::strtod(label.c_str(), nullptr)) : label; }

Texts class_labels(const bart_multiclass* model) {
  Texts out;
  for (int k = 0; k < bart_multiclass_num_classes(model); k++) {
    out.emplace_back(bart_multiclass_class_label(model, k));
  }
  return out;
}

double option_or_none(const Fitted& fitted, const char* name) { return fitted.options.has(name) ? fitted.options[name].number() : NONE; }

// What bartmachine and bartmachine_use post to e()
void model_results(const std::string& name, const Fitted& fitted) {
  Session& s = session();
  const Texts features = fitted.features();
  s.set("name", name);
  s.set("n", fitted.num_rows < 0 ? NONE : fitted.num_rows);
  s.set("num_features", static_cast<double>(features.size()));
  s.set("engine", bart_version());
  s.set("depvar_out", fitted.depvar);
  s.set("indepvars_out", join(fitted.indepvars));
  s.set("factorvars_out", join(fitted.factorvars));
  s.set("features", join(features));
  s.set("usemissing", fitted.use_missing() ? 1.0 : 0.0);
  if (fitted.multiclass != nullptr) {
    const bart_multiclass* const m = fitted.multiclass.get();
    Texts classes;
    for (const std::string& label : class_labels(m)) {
      classes.push_back(class_text(label));
    }
    s.set("classification", 1.0);
    s.set("num_trees", static_cast<double>(bart_multiclass_num_trees(m)));
    s.set("num_samples", static_cast<double>(bart_multiclass_num_samples(m)));
    s.set("num_chains", option_or_none(fitted, "num_chains"));
    s.set("num_burn_in", option_or_none(fitted, "num_burn_in"));
    s.set("thin", option_or_none(fitted, "thin"));
    for (const char* none : {"class0", "class1", "rhat", "sigsq_mean", "ess_bulk", "ess_tail"}) {
      s.set(none, NONE);
    }
    const char* const methods[] = {"sequential", "probit_independent", "probit"};
    s.set("num_classes", static_cast<double>(classes.size()));
    s.set("method", methods[bart_multiclass_method(m)]);
    s.set("classes", join(classes));
    s.add_matrix("m_inclusion", {{NONE}}, {"proportion"}, {"none"});  // a multiclass model has no single inclusion proportions
    return;
  }
  const bart_model* const m = fitted.model.get();
  const bool classification = fitted.classification();
  double convergence[3];
  check(bart_convergence(m, convergence));
  s.set("num_classes", classification ? 2 : NONE);
  s.set("method", "");
  s.set("classes", "");
  s.set("classification", classification ? 1.0 : 0.0);
  s.set("class0", fitted.classes.empty() ? NONE : fitted.classes[0]);
  s.set("class1", fitted.classes.empty() ? NONE : fitted.classes[1]);
  s.set("num_trees", static_cast<double>(bart_num_trees(m)));
  s.set("num_samples", static_cast<double>(bart_num_samples(m)));
  s.set("num_chains", static_cast<double>(bart_num_chains(m)));
  s.set("num_burn_in", static_cast<double>(bart_num_burn_in(m)));
  s.set("thin", bart_num_iterations(m) > 0 && fitted.options.has("thin") ? fitted.options["thin"].number() : 1.0);
  s.set("rhat", convergence[0]);
  s.set("ess_bulk", convergence[1]);
  s.set("ess_tail", convergence[2]);
  double sigsq = NONE;
  if (!classification) {
    Numbers draws(size(bart_num_samples(m)));
    check(bart_sigsqs(m, draws.data()));
    sigsq = average_columns(draws, bart_num_samples(m), 1)[0];
  }
  s.set("sigsq_mean", sigsq);
  s.add_matrix("m_inclusion", {inclusion_proportions(m)}, {"proportion"}, features);
}

// The response of a classification as the engine takes it, and the two classes in `classes`, the second the one whose probability is predicted
Numbers zero_one(const Numbers& y, const double* positive, Numbers& classes) {
  classes = y;
  std::sort(classes.begin(), classes.end());
  classes.erase(std::unique(classes.begin(), classes.end()), classes.end());
  if (classes.size() != 2) {
    throw Fail(198, "the response of a classification must have two classes, and has " + std::to_string(classes.size()));
  }
  if (positive != nullptr) {
    if (*positive != classes[0] && *positive != classes[1]) {
      throw Fail(198, "option positive(): " + shortest(*positive) + " is not a class of the response: they are " + shortest(classes[0]) + " and " + shortest(classes[1]));
    }
    if (*positive == classes[0]) {
      std::swap(classes[0], classes[1]);
    }
  }
  Numbers out;
  for (const double v : y) {
    out.push_back(v == classes[1] ? 1 : 0);
  }
  return out;
}

void refuse_missing(const Predictors& x, const Json& engine_options, const std::string& what, const std::string& advice) {
  if (x.any_incomplete() && !engine_options["use_missing_data"].truth()) {
    throw Fail(416, "missing values in the " + what + ": " + join(x.where_missing, ", ") + ". " + advice);
  }
}

void check_new_names(const Texts& names) {
  for (const std::string& name : names) {
    if (!is_name(name)) {
      throw Fail(198, name + " invalid name");
    }
  }
  session().announced = names;
}

// The folds of foldvar(), 1, 2, ..., or none; num_folds: folds(), else as many as foldvar() has, else 5
struct Folds {
  std::vector<int32_t> of_rows;
  int count = 5;
  const int32_t* data() const { return of_rows.empty() ? nullptr : of_rows.data(); }
};

Folds folds_of(const Options& options, const std::vector<int>& rows) {
  Folds out;
  const std::string foldvar = options.word("foldvar", "");
  if (!foldvar.empty()) {
    for (const double v : numeric(foldvar, rows)) {
      if (!(v >= 1 && v <= 1e6) || v != std::floor(v)) {
        throw Fail(198, "foldvar(): " + foldvar + " must hold the fold of every observation, 1, 2, ...");
      }
      out.of_rows.push_back(static_cast<int32_t>(v));
    }
    out.count = out.of_rows.empty() ? 0 : *std::max_element(out.of_rows.begin(), out.of_rows.end());
  }
  out.count = options.integer("folds", out.count);
  return out;
}

// loss(): what the choice among classifications minimizes; a regression has the RMSE
int32_t loss_of(const Options& options, bool classification) {
  const std::string loss = options.word("loss", classification ? "brier" : "rmse");
  const Texts known = classification ? Texts{"brier", "log", "misclassification"} : Texts{"rmse"};  // in the order of the engine's numbers
  if (!contains(known, loss)) {
    throw Fail(198, "loss() must be brier, log or misclassification for a classification, and rmse for a regression");
  }
  return static_cast<int32_t>(std::find(known.begin(), known.end(), loss) - known.begin());
}

// The options of R's bartMachineCV() besides those of the model; what is not given has the engine's default
class CvOptions {
 public:
  CvOptions(const Options& options, Folds folds, bool classification) : folds_(std::move(folds)) {
    bart_cv_options_default(&o_, sizeof o_);
    const auto whole = [&](const char* name) {
      const Numbers given = options.mine[name].numbers();
      return std::vector<int32_t>(given.begin(), given.end());
    };
    trees_ = whole("treesgrid");
    cuts_ = whole("numcutsgrid");
    k_ = options.mine["kgrid"].numbers();
    alpha_ = options.mine["alphagrid"].numbers();
    const Numbers pairs = options.mine["nuqgrid"].numbers();
    if (pairs.size() % 2 != 0) {
      throw Fail(198, "nuqgrid() takes pairs of nu and q");
    }
    for (std::size_t j = 0; j < pairs.size(); j += 2) {
      nu_.push_back(pairs[j]);
      q_.push_back(pairs[j + 1]);
    }
    const auto take = [](const auto& values, auto& to, int32_t& count) {
      if (!values.empty()) {
        to = values.data();
        count = static_cast<int32_t>(values.size());
      }
    };
    take(trees_, o_.num_trees_cvs, o_.num_num_trees_cvs);
    take(cuts_, o_.num_cuts_cvs, o_.num_num_cuts_cvs);
    take(k_, o_.k_cvs, o_.num_k_cvs);
    take(alpha_, o_.alpha_cvs, o_.num_alpha_cvs);
    take(nu_, o_.nu_cvs, o_.num_nu_q_cvs);
    take(q_, o_.q_cvs, o_.num_nu_q_cvs);
    o_.folds = folds_.data();
    o_.num_folds = folds_.count;
    const Texts searches = {"grid", "random", "halving", "bayesopt"};
    const std::string search = options.word("search", "grid");
    if (!contains(searches, search)) {
      throw Fail(198, "search() must be one of " + join(searches, ", "));
    }
    o_.search = static_cast<int32_t>(std::find(searches.begin(), searches.end(), search) - searches.begin());
    o_.search_budget = options.integer("searchbudget", o_.search_budget);
    o_.loss = loss_of(options, classification);
    o_.prob_rule = options.number("probrule", o_.prob_rule);
    o_.cv_chain_share = options.number("chainshare", o_.cv_chain_share);
    o_.share_models = options.has("noshare") ? 0 : o_.share_models;
  }
  CvOptions(const CvOptions&) = delete;
  const bart_cv_options* get() const { return &o_; }

 private:
  bart_cv_options o_;
  Folds folds_;
  std::vector<int32_t> trees_, cuts_;
  Numbers k_, alpha_, nu_, q_;
};

// Matrices of results that have a vector per column
Rows across(const Rows& columns) {
  Rows out(columns.empty() ? 0 : columns[0].size());
  for (std::size_t i = 0; i < out.size(); i++) {
    for (const Numbers& c : columns) {
      out[i].push_back(c.at(i));
    }
  }
  return out;
}

Texts numbered(const std::string& stub, std::size_t count) {
  Texts out;
  for (std::size_t j = 1; j <= count; j++) {
    out.push_back(stub + std::to_string(j));
  }
  return out;
}

// The variable of genfolds(): the fold of every observation
void folds_variable(const Options& options, const Results& r, const std::vector<int>& rows) {
  if (options.has("genfolds")) {
    NewVariables& v = session().variables;
    v.names = {options.word("genfolds", "")};
    v.columns = {r["folds"]};
    v.rows = rows;
  }
}

// What a fit by cross-validation posts: the settings tried (R's cv_stats), the trials of a search (R's cv_trials), and the chosen setting, which is put into
// the options of the model, with which later commands fit it again
void cv_results(const Options& options, const Results& stats, Json& of_model, const std::vector<int>& rows) {
  Session& s = session();
  const std::string prefix = "trial_";
  Texts names, trial_names;
  Rows columns, trials;
  for (int j = 0; j < bart_results_count(stats.get()); j++) {
    const std::string name = bart_results_name(stats.get(), j);
    if (name.compare(0, prefix.size(), prefix) == 0) {
      trial_names.push_back(name.substr(prefix.size()));
      trials.push_back(stats[name.c_str()]);
    } else if (name != "folds") {
      names.push_back(name);
      columns.push_back(stats[name.c_str()]);
    }
  }
  s.set("has_cv_stats", 0.0);
  s.set("has_cv_trials", 0.0);
  const std::size_t tried = columns.at(0).size();
  if (tried <= MATRIX_ROWS) {
    s.add_matrix("m_cv_stats", across(columns), numbered("setting", tried), names);
    s.set("has_cv_stats", 1.0);
  }
  if (!trials.empty() && trials[0].size() <= MATRIX_ROWS) {
    s.add_matrix("m_cv_trials", across(trials), numbered("trial", trials[0].size()), trial_names);
    s.set("has_cv_trials", 1.0);
  }
  Texts chosen;
  for (const auto& option : ENGINE_OPTIONS) {
    const auto found = std::find(names.begin(), names.end(), option.second.name);
    if (found != names.end()) {
      const double v = columns[static_cast<std::size_t>(found - names.begin())][0];
      const double value = std::isnan(v) ? 0 : v;  // of num_cuts: the values of the data
      of_model.set(option.second.name, std::strcmp(option.second.kind, "int") == 0 ? Json(static_cast<int>(value)) : Json(value));
      chosen.push_back(option.first + "(" + shortest(value) + ")");
    }
  }
  s.set("best_options", join(chosen));
  s.set("best_loss", stats["oos_error"].at(0));
  s.set("num_settings", static_cast<double>(tried));
  folds_variable(options, stats, rows);
  say(format("Cross-validation: %d setting%s tried; the best, with an out-of-fold error of %.7g: %s", static_cast<int>(tried), tried != 1 ? "s" : "",
             stats["oos_error"].at(0), join(chosen).c_str()));
}

void fit_multiclass(const Options& options, bool by_cv, const std::string& name, const Predictors& x, const Numbers& y, const std::vector<int>& rows) {
  Session& s = session();
  const std::string depvar = s.get("depvar");
  auto fitted = std::make_shared<Fitted>();
  // with value labels on every value the classes are the labels, sorted by their bytes, as R's factor levels are; else the numbers
  const std::map<double, std::string> texts = value_texts(depvar, rows, y);
  Numbers values = y;  // the values of the classes in the order of their codes
  std::sort(values.begin(), values.end());
  values.erase(std::unique(values.begin(), values.end()), values.end());
  if (!texts.empty()) {
    std::sort(values.begin(), values.end(), [&](double a, double b) { return texts.at(a) < texts.at(b); });
  }
  Texts labels;
  std::map<double, int32_t> code;
  for (const double v : values) {
    // without value labels the texts in the file are those of real numbers ("1.0"), as from Python
    const std::string number = shortest(v);
    labels.push_back(!texts.empty() ? texts.at(v) : number.find_first_of(".e") == std::string::npos ? number + ".0" : number);
    if (!texts.empty()) {
      fitted->values[labels.back()] = v;
    }
    const auto next = static_cast<int32_t>(code.size());
    code[v] = next;
  }
  const auto code_of = [&](double v, const char* option) {
    if (code.count(v) == 0) {
      throw Fail(198, std::string("option ") + option + "(): " + shortest(v) + " is not a class of the response");
    }
    return code.at(v);
  };
  bart_multiclass_options m;
  bart_multiclass_options_default(&m, sizeof m);
  if (options.has("method")) {
    const Texts methods = {"sequential", "probit_independent", "probit"};
    const auto found = std::find(methods.begin(), methods.end(), options.mine["method"].text());
    if (found == methods.end()) {
      throw Fail(198, "option method() must be one of " + join(methods, ", "));
    }
    m.method = static_cast<int32_t>(found - methods.begin());
  }
  std::vector<int32_t> order;
  for (const double v : options.mine["classorder"].numbers()) {
    order.push_back(code_of(v, "classorder"));
  }
  if (!order.empty()) {
    m.class_order = order.data();
    m.num_class_order = static_cast<int32_t>(order.size());
  }
  if (options.has("referenceclass")) {
    m.reference_class = code_of(options.mine["referenceclass"].number(), "referenceclass");
  }
  std::vector<int32_t> codes;
  for (const double v : y) {
    codes.push_back(code.at(v));
  }
  std::vector<const char*> label_pointers;
  for (const std::string& label : labels) {
    label_pointers.push_back(label.c_str());
  }
  const Table table(x, false);
  const EngineOptions engine(options.engine, x.names, false);
  const auto num_classes = static_cast<int32_t>(labels.size());
  const bool verbose = options.has("verbose");
  const auto say_start = [&] {
    if (verbose) {
      say_text([&](char* buffer, std::size_t* bytes) { return bart_multiclass_fit_messages(num_classes, &m, buffer, bytes); });
    }
  };
  fitted->options = options.engine;
  bart_multiclass* out = nullptr;
  if (by_cv) {
    const CvOptions cv(options, folds_of(options, rows), true);
    const auto say_cv = [&](const bart_results* stats) {
      if (verbose) {
        say_text([&](char* buffer, std::size_t* bytes) { return bart_multiclass_cv_messages(engine.get(), &m, cv.get(), stats, buffer, bytes); });
      }
    };
    say_cv(nullptr);
    bart_results* tried = nullptr;
    {
      Progress progress(options.log());
      check(bart_fit_multiclass_cv(table.get(), codes.data(), label_pointers.data(), num_classes, engine.get(), &m, cv.get(), options.threads(),
                                   &Progress::report, &progress, &out, &tried));
    }
    fitted->multiclass.reset(out);
    const Results stats(tried);
    say_cv(stats.get());
    say_start();
    cv_results(options, stats, fitted->options, rows);
  } else {
    say_start();
    Progress progress(options.log());
    check(bart_fit_multiclass(table.get(), codes.data(), label_pointers.data(), num_classes, engine.get(), &m, options.threads(), &Progress::report, &progress,
                              &out));
    fitted->multiclass.reset(out);
  }
  fitted->depvar = depvar;
  fitted->indepvars = s.words("indepvars");
  fitted->factorvars = s.words("factorvars");
  fitted->num_rows = x.num_rows;
  models()[name] = fitted;
  model_results(name, *fitted);
}

// bartmachine depvar indepvars [if] [in] [, options] and, by_cv, bartmachine_fit_cv, R's bartMachineCV(), which chooses settings by cross-validation
void fit_model(bool by_cv) {
  Session& s = session();
  const std::string depvar = s.get("depvar");
  const Texts indepvars = s.words("indepvars"), factorvars = s.words("factorvars");
  Kinds own = with({{"classification", "flag"}, {"positive", "real"}, {"name", "word"}, {"method", "word"}, {"classorder", "reals"},
                    {"referenceclass", "real"}, {"verbose", "flag"}}, COMMON);
  if (by_cv) {
    own = with(own, {{"treesgrid", "ints"}, {"kgrid", "reals"}, {"nuqgrid", "reals"}, {"alphagrid", "reals"}, {"numcutsgrid", "ints"}, {"folds", "int"},
                     {"foldvar", "word"}, {"genfolds", "word"}, {"loss", "word"}, {"probrule", "real"}, {"search", "word"}, {"searchbudget", "int"},
                     {"chainshare", "real"}, {"noshare", "flag"}});
  } else {
    own["array"] = "int";
  }
  const Options options = read_options(own);
  const std::string name = new_model_name(options);
  s.set("arr", "");
  if (options.integer("array", 1) < 1) {
    throw Fail(198, "array() must be at least 1");
  }
  if (by_cv) {
    for (const auto& chosen : Kinds{{"num_trees", "trees() is chosen by the cross-validation: give its values in treesgrid()"},
                                    {"k", "k() is chosen by the cross-validation: give its values in kgrid()"},
                                    {"nu", "nu() is chosen by the cross-validation: give its values in nuqgrid()"},
                                    {"q", "q() is chosen by the cross-validation: give its values in nuqgrid()"}}) {
      if (options.engine.has(chosen.first)) {
        throw Fail(198, "option " + chosen.second);
      }
    }
    check_new_names(options.has("genfolds") ? Texts{options.word("genfolds", "")} : Texts());
  }
  if (indepvars.empty()) {
    throw Fail(102, "too few variables specified: bartmachine needs a response and at least one predictor");
  }
  if (contains(indepvars, depvar)) {
    throw Fail(198, "the response " + depvar + " is also a predictor");
  }
  const bool classification = options.has("classification");
  if (options.has("positive") && !classification) {
    throw Fail(198, "option positive() needs option classification");
  }
  for (const Json& group : options.engine["interaction_constraints"].items()) {
    for (const std::string& v : group.texts()) {
      if (!contains(indepvars, v)) {
        throw Fail(198, "option interactionconstraints(): " + v + " is not a predictor");
      }
    }
  }
  const int threads = options.threads();
  Texts labelled = factorvars;
  if (classification) {
    labelled.push_back(depvar);
  }
  need_all(indepvars, {depvar, options.word("foldvar", "")}, labelled);
  const std::vector<int> rows = estimation_rows();
  const Predictors x = predictors(indepvars, factorvars, rows);
  const Numbers y = response(depvar, rows);
  if (y.empty()) {
    throw Fail(2000, "no observations");
  }
  refuse_missing(x, options.engine, "predictors",
                 "Give the option usemissing, with which the trees handle missing values, or leave those observations out with if");
  if (classification && !options.has("positive") && std::set<double>(y.begin(), y.end()).size() > 2) {
    if (options.has("array")) {
      throw Fail(198, "option array() is for regressions and classifications of two classes");
    }
    fit_multiclass(options, by_cv, name, x, y, rows);
    return;
  }
  for (const char* only : {"method", "classorder", "referenceclass"}) {
    if (options.has(only)) {
      throw Fail(198, std::string("option ") + only + "() is for responses of three or more classes, with the option classification");
    }
  }
  Numbers classes;
  const double positive = options.number("positive", NONE);
  const Numbers engine_y = classification ? zero_one(y, options.has("positive") ? &positive : nullptr, classes) : y;
  const Table table(x, false);
  const EngineOptions engine(options.engine, x.names, classification);
  const int num_models = options.integer("array", 1);
  const std::map<double, std::string> texts = classification ? value_texts(depvar, rows, y) : std::map<double, std::string>();
  const std::string target = !classification ? "" : texts.empty() ? shortest(classes[1]) : texts.at(classes[1]);
  Json used = options.engine;  // the options of the model
  std::vector<ModelPointer> fits;
  if (by_cv) {
    const CvOptions cv(options, folds_of(options, rows), classification);
    const auto say_cv = [&](const bart_results* stats) {
      if (options.has("verbose")) {
        say_text([&](char* buffer, std::size_t* bytes) { return bart_cv_messages(engine.get(), cv.get(), stats, buffer, bytes); });
      }
    };
    say_cv(nullptr);
    bart_model* best = nullptr;
    bart_results* tried = nullptr;
    {
      Progress progress(options.log());
      check(bart_fit_cv(table.get(), engine_y.data(), engine.get(), cv.get(), threads, &Progress::report, &progress, &best, &tried));
    }
    fits.emplace_back(best);
    const Results stats(tried);
    say_cv(stats.get());
    cv_results(options, stats, used, rows);
    if (options.has("verbose")) {
      say_fit_messages(table, EngineOptions(used, x.names, classification), target);
    }
  } else {
    if (options.has("verbose")) {
      say_fit_messages(table, engine, target);
    }
    Progress progress(options.log());
    bart_model* first = nullptr;
    check(bart_fit(table.get(), engine_y.data(), engine.get(), threads, &Progress::report, &progress, &first));
    fits.emplace_back(first);
    if (num_models > 1) {  // R's bartMachineArr(fit, R = array): the fit and array - 1 replicates, kept as name, name_2, ..., for predict, average()
      std::vector<bart_model*> more(size(num_models - 1), nullptr);
      check(bart_replicates(table.get(), engine_y.data(), engine.get(), num_models - 1, threads, &Progress::report, &progress, more.data()));
      for (bart_model* m : more) {
        fits.emplace_back(m);
      }
    }
  }
  Texts names;
  for (int j = 1; j <= num_models; j++) {
    auto fitted = std::make_shared<Fitted>();
    fitted->model = std::move(fits[size(j - 1)]);
    fitted->depvar = depvar;
    fitted->indepvars = indepvars;
    fitted->factorvars = factorvars;
    fitted->classes = classes;
    fitted->options = used;
    fitted->num_rows = x.num_rows;
    if (!texts.empty()) {
      fitted->labels = {texts.at(classes[1]), texts.at(classes[0])};
    }
    names.push_back(j == 1 ? name : name + "_" + std::to_string(j));
    models()[names.back()] = fitted;
  }
  model_results(name, *models()[name]);
  if (num_models > 1) {
    s.set("arr", join(names));
    say("(an array of " + std::to_string(num_models) + " models, as R's bartMachineArr: " + join(names) + "; predict newvar, average(`e(arr)') averages them)");
  }
}

void fit() { fit_model(false); }
void fit_cv() { fit_model(true); }

// The data of the commands that fit models again
struct Training {
  Predictors x;
  Numbers y;  // the response as the engine takes it
  bool classification = false;
};

Training training_data(const Fitted& fitted, const Json& options, const Texts& others = {}) {
  if (fitted.depvar.empty()) {
    throw Fail(198, "the model was loaded from a file without its response: give bartmachine_use the option depvar()");
  }
  if (fitted.classification() && fitted.classes.empty()) {
    throw Fail(198, "the model was loaded without its classes: give bartmachine_use the option classes()");
  }
  Texts more = others;
  more.push_back(fitted.depvar);
  need_all(fitted.indepvars, more, fitted.factorvars);
  const std::vector<int> rows = estimation_rows();
  Training out;
  out.x = predictors_of(fitted, rows);
  out.classification = fitted.classification();
  const Numbers y = response(fitted.depvar, rows);
  if (y.empty()) {
    throw Fail(2000, "no observations");
  }
  refuse_missing(out.x, options, "predictors", "Leave those observations out with if");
  Numbers classes;
  out.y = out.classification ? zero_one(y, &fitted.classes[1], classes) : y;
  return out;
}

// The options of the fit, changed by those given to this command. A fit whose chains followed its threads (no chains()) is refitted with as many chains as it
// has, so that the results do not depend on the threads of the later command (R takes its cores at that time).
Json refit_options(const Fitted& fitted, const Options& given) {
  Json out = fitted.options;
  const int chains = bart_num_chains(fitted.model.get());
  if (!out.has("num_chains") && chains > 0) {
    out.set("num_chains", Json(chains));
  }
  for (const Json::Member& m : given.engine.members()) {
    out.set(m.first, m.second);
  }
  return out;
}

// ---- predict

void new_variables(const Texts& names, Rows columns, const std::vector<int>& keep, const std::vector<int>& rows) {
  NewVariables& v = session().variables;
  v.names = names;
  v.columns = std::move(columns);
  for (const int i : keep) {
    v.rows.push_back(rows[size(i)]);
  }
}

// The labels of new variables as one macro of quoted words, which the ado file takes apart with `: word # of`
void set_labels(Texts labels) {
  for (std::string& label : labels) {
    std::replace(label.begin(), label.end(), '"', '\'');
    label = "\"" + label + "\"";
  }
  session().set("labels", join(labels));
}

void say_skipped(int skipped) {
  if (skipped > 0) {
    say(format("(%d missing value%s generated: predictors are missing and the model was fitted without usemissing)", skipped, skipped != 1 ? "s" : ""));
  }
}

// The columns of an n x m matrix
Rows columns_of(const Numbers& x, int n, int m) {
  Rows out;
  for (int j = 0; j < m; j++) {
    const auto from = x.begin() + static_cast<std::ptrdiff_t>(size(n, j));
    out.emplace_back(from, from + n);
  }
  return out;
}

// Of the options that say what to predict, the one that was given, or the first
std::string chosen_kind(const Options& options, const Texts& kinds) {
  Texts chosen;
  for (const std::string& kind : kinds) {
    if (options.has(kind)) {
      chosen.push_back(kind);
    }
  }
  if (chosen.size() > 1) {
    throw Fail(198, "only one of " + join(chosen, ", ") + " is allowed");
  }
  return chosen.empty() ? kinds[0] : chosen[0];
}

struct NewData {
  std::vector<int> rows, keep;  // the observations of touse, and the positions among them of those that can be predicted
  Predictors x;                 // at those
  int skipped = 0;
};

// Without usemissing the model cannot predict where a predictor is missing: those observations get missing values, as predict does in Stata
NewData new_data(const Fitted& fitted) {
  need_all(fitted.indepvars, {}, fitted.factorvars);
  NewData out;
  out.rows = estimation_rows();
  out.x = predictors_of(fitted, out.rows);
  if (fitted.use_missing() || !out.x.any_incomplete()) {
    out.keep.resize(out.rows.size());
    std::iota(out.keep.begin(), out.keep.end(), 0);
  } else {
    out.keep = out.x.complete_rows();
    out.x = out.x.at(out.keep);
  }
  out.skipped = static_cast<int>(out.rows.size() - out.keep.size());
  return out;
}

struct Prediction {
  Rows columns;
  Texts labels;
};

Prediction predict_classes(const Fitted& fitted, const std::string& what, const Table& at, int n, int threads, bool verbose) {
  const bart_multiclass* const m = fitted.multiclass.get();
  const Texts classes = class_labels(m);
  const int num_classes = static_cast<int>(classes.size());
  if (verbose) {
    say_text([&](char* buffer, std::size_t* bytes) { return bart_multiclass_new_data_warning(m, at.get(), buffer, bytes); });
  }
  Numbers p(size(n, num_classes));
  check(bart_multiclass_probabilities(m, at.get(), threads, p.data(), nullptr));
  Prediction out;
  if (what == "pr") {
    out.columns = columns_of(p, n, num_classes);
    for (const std::string& label : classes) {
      out.labels.push_back("Pr(" + (fitted.depvar.empty() ? "y" : fitted.depvar) + " = " + class_text(label) + ")");
    }
    return out;
  }
  Numbers values;
  for (int i = 0; i < n; i++) {
    int best = 0;
    for (int k = 1; k < num_classes; k++) {
      best = p[size(i) + size(n, k)] > p[size(i) + size(n, best)] ? k : best;
    }
    const std::string& label = classes[size(best)];
    const auto found = fitted.values.find(label);  // by its value label, else the number it is
    if (found == fitted.values.end() && !is_number(label)) {
      throw Fail(198, "the class " + label + " is not a number of the response, and the file beside the model does not say which it was: fit the model again");
    }
    values.push_back(found != fitted.values.end() ? found->second : std::strtod(label.c_str(), nullptr));
  }
  out.columns = {values};
  out.labels = {"Predicted class"};
  return out;
}

Prediction predict_wrapper(const Fitted& fitted, const std::string& kind, const std::string& what, const Table& at, int n, const Options& options, int threads) {
  const bart_wrapper* const w = fitted.wrapper.get();
  const double conf_level = options.conf_level();
  if (options.has("verbose")) {
    say_text([&](char* buffer, std::size_t* bytes) { return bart_wrapper_new_data_warning(w, at.get(), buffer, bytes); });
  }
  bart_results* results = nullptr;
  if (kind == "causal") {
    check(bart_wrapper_causal_effects(w, at.get(), nullptr, conf_level, threads, &results));
    const Results r(results);
    if (what == "credible") {
      return {{r["cate_lower"], r["cate_upper"]}, {"CATE, lower end", "CATE, upper end"}};
    }
    return what == "cate"  ? Prediction{{r["cate_mean"]}, {"Conditional average treatment effect"}}
           : what == "mu0" ? Prediction{{r["mu_0"]}, {"E(y | x, untreated)"}}
                           : Prediction{{r["mu_1"]}, {"E(y | x, treated)"}};
  }
  if (kind == "hurdle") {
    check(bart_wrapper_hurdle(w, at.get(), conf_level, nullptr, 0, threads, &results));
    const Results r(results);
    if (what == "credible") {
      return {{r["lower"], r["upper"]}, {"E(y | x), lower end", "E(y | x), upper end"}};
    }
    if (what == "prediction") {
      return {{r["pi_lower"], r["pi_upper"]}, {"Prediction interval, lower end", "Prediction interval, upper end"}};
    }
    return what == "mean"       ? Prediction{{r["mean"]}, {"E(y | x)"}}
           : what == "probzero" ? Prediction{{r["prob_zero"]}, {"Pr(y = 0 | x)"}}
                                : Prediction{{r["positive_mean"]}, {"E(y | x, y > 0)"}};
  }
  check(bart_wrapper_event_curves(w, at.get(), options.number("horizon", NONE), conf_level, threads, &results));
  const Results r(results);
  if (what == "survival") {
    const int position = options.integer("survival", 1);
    const Numbers times = r["times"], curves = r["survival_mean"];
    const int num_times = static_cast<int>(times.size());
    if (position < 1 || position > num_times) {
      throw Fail(198, "the option survival takes a position in the grid of times, from 1 to " + std::to_string(num_times));
    }
    Numbers values;
    for (int i = 0; i < n; i++) {
      values.push_back(curves[size(position - 1) + size(num_times, i)]);
    }
    return {{values}, {"Survival at t = " + shortest(times[size(position - 1)])}};
  }
  if (what == "credible") {
    return {{r["rmst_lower"], r["rmst_upper"]}, {"RMST, lower end", "RMST, upper end"}};
  }
  return what == "rmst" ? Prediction{{r["rmst_mean"]}, {"Restricted mean survival time"}} : Prediction{{r["median_estimate"]}, {"Median survival time"}};
}

// predict after a multiclass model (pr: a new variable per class; class) or a model built on the fits
void predict_other(const Fitted& fitted) {
  const Texts newvars = session().words("newvars");
  const std::string kind = fitted.kind();
  const std::map<std::string, Texts> kinds = {{"multiclass", {"pr", "class"}},
                                              {"causal", {"cate", "credible", "mu0", "mu1"}},
                                              {"survival", {"rmst", "credible", "median", "survival"}},
                                              {"competing_risks", {"rmst", "credible", "median", "survival"}},
                                              {"hurdle", {"mean", "credible", "prediction", "probzero", "positive"}}};
  if (kinds.count(kind) == 0) {
    throw Fail(198, "predict does not take a " + kind + " model");
  }
  Kinds own = {{"threads", "int"}, {"verbose", "flag"}};
  for (const std::string& k : kinds.at(kind)) {
    own[k] = "flag";
  }
  if (kind != "multiclass") {
    own["level"] = "real";
  }
  if (own.count("survival") > 0) {
    own["survival"] = "int";
    own["horizon"] = "real";
  }
  const Options options = read_options(own, false);
  const std::string what = chosen_kind(options, kinds.at(kind));
  const std::size_t wanted = what == "pr" ? size(bart_multiclass_num_classes(fitted.multiclass.get())) : what == "credible" || what == "prediction" ? 2 : 1;
  if (newvars.size() != wanted) {
    throw Fail(newvars.size() > wanted ? 103 : 102, format("%s needs %d new variable%s", what.c_str(), static_cast<int>(wanted), wanted != 1 ? "s" : ""));
  }
  check_new_names(newvars);
  const int threads = options.threads();
  const NewData data = new_data(fitted);
  Prediction out;
  if (!data.keep.empty()) {
    const Table at(data.x, true);
    out = kind == "multiclass" ? predict_classes(fitted, what, at, data.x.num_rows, threads, options.has("verbose"))
                               : predict_wrapper(fitted, kind, what, at, data.x.num_rows, options, threads);
  }
  new_variables(newvars, out.columns, data.keep, data.rows);
  set_labels(out.labels);
  say_skipped(data.skipped);
}

// predict newvar(s) [if] [in] [, mean | pr | class | credible | prediction | draws  level(#) probrule(#) average(names) threads(#) verbose]
void predict() {
  Session& s = session();
  const Fitted& fitted = current(true);
  if (fitted.model == nullptr) {
    predict_other(fitted);
    return;
  }
  const bart_model* const model = fitted.model.get();
  const bool classification = fitted.classification();
  const Texts newvars = s.words("newvars");
  if (newvars.size() > 2) {
    throw Fail(103, "too many variables specified");
  }
  const Texts kinds = {"mean", "pr", "class", "credible", "prediction", "draws"};
  Kinds own = {{"level", "real"}, {"probrule", "real"}, {"average", "words"}, {"threads", "int"}, {"verbose", "flag"}};
  for (const std::string& kind : kinds) {
    own[kind] = "flag";
  }
  const Options options = read_options(own, false);
  std::string kind = chosen_kind(options, kinds);
  if ((kind == "pr" || kind == "class") && !classification) {
    throw Fail(198, "option " + kind + " is for classifications; the model is a regression");
  }
  kind = kind == "pr" ? "mean" : kind;
  if (kind == "class" && fitted.classes.empty()) {
    throw Fail(198, "the model was loaded without its classes: give bartmachine_use the option classes()");
  }
  if (kind == "prediction" && classification) {
    throw Fail(198, "prediction intervals are for regressions; the model is a classification");
  }
  if (options.has("probrule") && kind != "class") {
    throw Fail(198, "option probrule() needs option class");
  }
  // average(names): the average of the posterior means of these models, by the engine (R's predict() of a bartMachineArr)
  std::vector<const bart_model*> averaged;
  if (options.has("average")) {
    if (kind != "mean") {
      throw Fail(198, "option average() gives the average of posterior means (or probabilities): not with " + kind);
    }
    for (const std::string& name : options.mine["average"].texts()) {
      const Fitted& other = model_named(name);
      if (other.classification() != classification) {
        throw Fail(198, "the model " + name + " is a " + other.kind() + ", and " + s.get("model") + " is not");
      }
      averaged.push_back(other.model.get());
    }
  }
  const std::size_t wanted = kind == "credible" || kind == "prediction" ? 2 : 1;
  if (newvars.size() != wanted) {
    throw Fail(newvars.size() > wanted ? 103 : 102,
               "option " + kind + " needs " + (wanted == 2 ? "two new variables, for the lower and the upper end" : "one new variable"));
  }
  const std::string percent = shortest(options.level());
  const double conf_level = options.conf_level();
  const int threads = options.threads(), draws = bart_num_samples(model);
  Texts names = newvars;
  if (kind == "draws") {
    names.clear();
    for (int j = 1; j <= draws; j++) {
      names.push_back(newvars[0] + std::to_string(j));
    }
  }
  check_new_names(names);
  const NewData data = new_data(fitted);
  Rows columns;
  if (!data.keep.empty()) {
    const Table at(data.x, true);
    const int n = data.x.num_rows;
    if (options.has("verbose")) {  // of the levels of factors only: predict takes no other variables than the model's
      say_text([&](char* buffer, std::size_t* bytes) { return bart_new_data_warning(model, at.get(), buffer, bytes); });
    }
    if (kind == "mean" || kind == "class") {
      Numbers mean(size(n));
      if (averaged.empty()) {
        check(bart_predict(model, at.get(), threads, mean.data()));
      } else {
        check(bart_average_prediction(averaged.data(), static_cast<int32_t>(averaged.size()), at.get(), threads, mean.data()));
      }
      if (kind == "class") {
        for (double& v : mean) {
          v = fitted.classes[v > options.number("probrule", 0.5) ? 1 : 0];
        }
      }
      columns = {mean};
    } else if (kind == "draws") {
      Numbers all(size(n, draws));
      check(bart_posterior(model, at.get(), threads, all.data()));
      columns = columns_of(all, n, draws);
    } else {
      Numbers ends(size(n, 2));
      check(kind == "credible" ? bart_credible_intervals(model, at.get(), conf_level, threads, ends.data())
                               : bart_prediction_intervals(model, at.get(), conf_level, 0, threads, ends.data()));
      columns = columns_of(ends, n, 2);
    }
  }
  Texts labels;
  if (kind == "mean") {
    std::string label = classification ? "Pr(second class)" : "Posterior mean";
    if (!fitted.classes.empty()) {
      label = "Pr(" + (fitted.depvar.empty() ? "y" : fitted.depvar) + " = " + shortest(fitted.classes[1]) + ")";
    }
    if (!averaged.empty()) {
      label[0] = static_cast<char>(std::tolower(static_cast<unsigned char>(label[0])));
      label = "Average of " + label + " over " + std::to_string(averaged.size()) + " models";
    }
    labels = {label};
  } else if (kind == "class") {
    labels = {"Predicted class"};
  } else if (kind == "credible" || kind == "prediction") {
    const std::string of = kind == "prediction" ? "" : classification ? " of Pr" : " of f";
    for (const char* end : {"lower end", "upper end"}) {
      labels.push_back(percent + "% " + kind + " interval" + of + ", " + end);
    }
  }
  new_variables(names, columns, data.keep, data.rows);
  set_labels(labels);
  say_skipped(data.skipped);
  if (kind == "draws") {
    say(format("(%d variables created: %s to %s, one for each posterior draw)", draws, names.front().c_str(), names.back().c_str()));
  }
}

// ---- The models built on the fits

void wrapper_results(const std::string& name, const Fitted& fitted) {
  Session& s = session();
  const bart_wrapper* const w = fitted.wrapper.get();
  bart_results* out = nullptr;
  check(bart_wrapper_summary(w, &out));
  const Results summary(out);
  Texts roles;
  for (int j = 0; j < bart_wrapper_num_roles(w); j++) {
    roles.emplace_back(bart_wrapper_role(w, j));
  }
  const std::string kind = fitted.kind();
  s.set("name", name);
  s.set("kind", kind);
  s.set("n", fitted.num_rows < 0 ? NONE : fitted.num_rows);
  s.set("num_trees", static_cast<double>(bart_wrapper_num_trees(w, 0)));
  s.set("num_samples", static_cast<double>(bart_wrapper_num_samples(w)));
  s.set("roles", join(roles));
  s.set("engine", bart_version());
  s.set("depvar_out", fitted.depvar);
  s.set("secondvar_out", fitted.second);
  s.set("indepvars_out", join(fitted.indepvars));
  s.set("factorvars_out", join(fitted.factorvars));
  s.set("usemissing", fitted.use_missing() ? 1.0 : 0.0);
  s.set("level", 100 * summary["conf_level"].at(0));
  s.set("num_flagged", NONE);
  s.set("num_treated", NONE);
  if (kind == "causal") {
    const Numbers e = summary["estimates"], averaged = summary["num_averaged"];  // e: 3 x 4
    Rows rows;
    for (std::size_t i = 0; i < 3; i++) {
      rows.push_back({e.at(i), e.at(i + 3), e.at(i + 6), e.at(i + 9), averaged.at(i)});
    }
    s.add_matrix("m_results", rows, {"ATE", "ATT", "ATC"}, {"estimate", "sd", "lower", "upper", "n"});
    s.set("num_flagged", summary["num_flagged"].at(0));
    s.set("num_treated", summary["num_treated"].at(0));
  } else if (kind == "hurdle") {
    s.add_matrix("m_results", {{summary["num_rows"].at(0), summary["num_zeros"].at(0)}}, {"count"}, {"rows", "zeros"});
  } else {
    const Numbers times = summary["times"];
    Texts columns;
    for (std::size_t j = 0; j < times.size(); j++) {
      columns.push_back("t" + std::to_string(j + 1));
    }
    s.add_matrix("m_results", {times}, {"time"}, columns);
  }
}

// The codes of the event variable: 0 for censored, else the type of event
std::vector<int32_t> event_codes(const std::string& kind, const std::string& variable, const Numbers& given) {
  std::vector<int32_t> out;
  double most = 0;
  for (const double v : given) {
    if (v != std::floor(v) || std::fabs(v) > 1e6) {
      throw Fail(198, "the event variable " + variable + " must be whole numbers: 0 for censored, else the type of event");
    }
    if (kind == "survival" && v != 0 && v != 1) {
      throw Fail(198, "event must be 0 (censored) or 1: for more types of event, use bartmachine_competing_risks");
    }
    most = std::max(most, v);
    out.push_back(static_cast<int32_t>(v));
  }
  if (kind == "competing_risks" && most < 2) {
    throw Fail(198, "competing risks need at least two types of event (codes 1 and 2): for one, use bartmachine_survival");
  }
  return out;
}

void wrapper_fit(const std::string& kind) {
  Session& s = session();
  const std::string depvar = s.get("depvar"), second = s.get("secondvar");
  const Texts indepvars = s.words("indepvars"), factorvars = s.words("factorvars");
  Kinds own = with({{"name", "word"}, {"level", "real"}, {"verbose", "flag"}}, COMMON);  // verbose: R prints nothing when it builds these models
  if (kind == "causal") {
    own = with(own, {{"propensity", "word"}, {"nopropensity", "flag"}, {"binary", "flag"}, {"overlaprule", "word"}, {"overlapcut", "real"}, {"excludeflagged", "flag"}});
  } else if (kind == "hurdle") {
    own["nologtransform"] = "flag";
  } else {
    own["timepoints"] = "int";
  }
  const Options options = read_options(own);
  const std::string name = new_model_name(options);
  if (indepvars.empty()) {
    throw Fail(102, "too few variables specified: give at least one covariate");
  }
  for (const std::string& v : {depvar, second}) {
    if (!v.empty() && contains(indepvars, v)) {
      throw Fail(198, v + " is also a covariate");
    }
  }
  if (options.has("propensity") && options.has("nopropensity")) {
    throw Fail(198, "only one of propensity() and nopropensity is allowed");
  }
  bart_wrapper_options w;
  bart_wrapper_options_default(&w, sizeof w);
  if (options.has("level")) {
    w.conf_level = options.conf_level();
  }
  if (options.has("overlaprule")) {
    const std::string rule = options.mine["overlaprule"].text();
    if (rule != "sd" && rule != "chisq") {
      throw Fail(198, "overlaprule() must be sd or chisq");
    }
    w.overlap_chisq = rule == "chisq" ? 1 : 0;
  }
  w.overlap_cut = options.number("overlapcut", w.overlap_cut);
  w.binary = options.has("binary") ? 1 : w.binary;
  w.exclude_flagged = options.has("excludeflagged") ? 1 : w.exclude_flagged;
  w.num_time_points = options.integer("timepoints", w.num_time_points);
  w.log_transform = options.has("nologtransform") ? 0 : w.log_transform;
  w.propensity = options.has("nopropensity") ? BART_PROPENSITY_NONE : options.has("propensity") ? BART_PROPENSITY_GIVEN : w.propensity;
  const int threads = options.threads();

  // the columns that the model adds after the covariates, which the interaction constraints may name
  Texts names = indepvars, added;
  if (kind == "causal") {
    added = options.has("nopropensity") ? Texts{"treatment"} : Texts{"treatment", "propensity_score"};
  } else if (kind != "hurdle") {
    added = {"time"};
  }
  for (const std::string& v : added) {
    if (contains(indepvars, v)) {
      throw Fail(198, "a covariate is called " + v + ", as a column that the model adds: rename it");
    }
    names.push_back(v);
  }

  const std::string scores_variable = options.word("propensity", "");
  need_all(indepvars, {depvar, second, scores_variable}, factorvars);
  const std::vector<int> rows = estimation_rows();
  const Predictors x = predictors(indepvars, factorvars, rows);
  refuse_missing(x, options.engine, "covariates", "Give the option usemissing, or leave those observations out with if");
  const Numbers y = response(depvar, rows);
  if (y.empty()) {
    throw Fail(2000, "no observations");
  }
  const Numbers other = second.empty() ? Numbers() : response(second, rows);
  const Numbers scores = scores_variable.empty() ? Numbers() : response(scores_variable, rows);
  w.propensity_scores = scores.empty() ? nullptr : scores.data();

  // the weights are those of the covariates only, the constraints name the added columns too
  const Numbers weights = options.engine["cov_prior_vec"].numbers();
  if (!weights.empty() && weights.size() != indepvars.size()) {
    throw Fail(198, "bartmachine: cov_prior_vec must have a weight per covariate (" + std::to_string(indepvars.size()) + "), and has " + std::to_string(weights.size()));
  }
  Json without_weights = options.engine;
  without_weights.erase("cov_prior_vec");
  const EngineOptions engine(without_weights, names, false);
  bart_options o = *engine.get();
  o.cov_prior_vec = weights.empty() ? nullptr : weights.data();
  const Table table(x, false);
  const std::vector<int32_t> events = kind == "survival" || kind == "competing_risks" ? event_codes(kind, second, other) : std::vector<int32_t>();
  bart_wrapper* out = nullptr;
  {
    Progress progress(options.log());
    check(kind == "causal"   ? bart_fit_causal(table.get(), other.data(), y.data(), &o, &w, threads, &Progress::report, &progress, &out)
          : kind == "hurdle" ? bart_fit_hurdle(table.get(), y.data(), &o, &w, threads, &Progress::report, &progress, &out)
                             : bart_fit_events(table.get(), y.data(), events.data(), &o, &w, threads, &Progress::report, &progress, &out));
  }
  auto fitted = std::make_shared<Fitted>();
  fitted->wrapper.reset(out);
  fitted->depvar = depvar;
  fitted->second = second;
  fitted->indepvars = indepvars;
  fitted->factorvars = factorvars;
  fitted->options = options.engine;
  fitted->num_rows = x.num_rows;
  models()[name] = fitted;
  wrapper_results(name, *fitted);
}

// ---- Importance, interactions, selection, tests

Texts features_of(const Table& table, const EngineOptions& options) {
  std::size_t bytes = 0;
  check(bart_feature_names_of(table.get(), options.get(), nullptr, &bytes));
  std::string all(bytes, 0);
  check(bart_feature_names_of(table.get(), options.get(), &all[0], &bytes));
  Texts out;
  for (std::size_t at = 0; at < bytes; at += out.back().size() + 1) {
    out.emplace_back(all.c_str() + at);
  }
  return out;
}

std::vector<const char*> pointers(const Texts& texts) {
  std::vector<const char*> out;
  for (const std::string& t : texts) {
    out.push_back(t.c_str());
  }
  return out;
}

// The rows of an n x m column-major matrix
template <class T>
Rows rows_of(const std::vector<T>& x, int n, int m) {
  Rows out(size(n), Numbers(size(m)));
  for (int i = 0; i < n; i++) {
    for (int j = 0; j < m; j++) {
      out[size(i)][size(j)] = static_cast<double>(x[size(i) + size(n, j)]);
    }
  }
  return out;
}

// The options and data with which bartmachine_importance and bartmachine_interactions fit models again: 20 trees unless they are given, as few trees make the
// features compete for the splits
Json few_trees(Json options) {
  if (!options.has("num_trees")) {
    options.set("num_trees", Json(20));
  }
  return options;
}

int replicates_of(const Options& options, int otherwise, int least) {
  const int out = options.integer("replicates", otherwise);
  if (out < least) {
    throw Fail(198, "replicates() must be at least " + std::to_string(least));
  }
  return out;
}

// bartmachine_importance [if] [in] [, replicates(#) counttrees splitprobs options]
void importance() {
  Session& s = session();
  Fitted& fitted = current();
  const Options options = read_options(with({{"replicates", "int"}, {"counttrees", "flag"}, {"splitprobs", "flag"}}, COMMON));
  if (!options.has("replicates")) {
    if (!options.engine.members().empty()) {
      throw Fail(198, "options of the models need replicates(#), with which models are fitted again");
    }
    Rows columns = {inclusion_proportions(fitted.model.get(), options.has("counttrees"))};
    Texts names = {"proportion"};
    if (options.has("splitprobs")) {  // the posterior means of the split probabilities of the sparse prior
      columns.emplace_back(columns[0].size());
      check(bart_split_probabilities(fitted.model.get(), columns[1].data()));
      names.push_back("split_prob");
    }
    s.add_matrix("m_importance", across(columns), fitted.features(), names);
    s.set("replicated", 0.0);
    s.set("features", join(fitted.features()));
    return;
  }
  if (options.has("splitprobs")) {
    throw Fail(198, "splitprobs is of the fitted model: not with replicates()");
  }
  const int replicates = replicates_of(options, 5, 2);
  const Json refit = few_trees(refit_options(fitted, options));
  const Training data = training_data(fitted, refit);
  const Table table(data.x, false);
  const EngineOptions engine(refit, data.x.names, data.classification);
  const Texts features = features_of(table, engine);
  const int p = static_cast<int>(features.size());
  Numbers shares(size(replicates, p));
  {
    Progress progress(options.log());
    check(bart_replicate_inclusion(table.get(), data.y.data(), engine.get(), replicates, options.has("counttrees") ? 1 : 0, options.threads(), &Progress::report,
                                   &progress, shares.data()));
  }
  const Numbers mean = average_columns(shares, replicates, p);
  Numbers sd;
  Rows rows;
  for (int j = 0; j < p; j++) {
    double squares = 0;
    for (int r = 0; r < replicates; r++) {
      const double e = shares[size(r) + size(replicates, j)] - mean[size(j)];
      squares += e * e;
    }
    sd.push_back(std::sqrt(squares / (replicates - 1)));
    rows.push_back({mean[size(j)], sd.back()});
  }
  fitted.figures["importance"] = [=](int num_plot) {
    bart_figure* out = nullptr;
    check(bart_plot_var_importance(pointers(features).data(), mean.data(), sd.data(), p, replicates, num_plot < 0 ? p : num_plot, &out));
    return out;
  };
  s.add_matrix("m_importance", rows, features, {"mean", "sd"});
  s.set("replicated", 1.0);
  s.set("features", join(features));
}

// bartmachine_interactions [if] [in] [, replicates(#) options]
void interactions() {
  Session& s = session();
  Fitted& fitted = current();
  const Options options = read_options(with({{"replicates", "int"}}, COMMON));
  if (!options.has("replicates")) {
    if (!options.engine.members().empty()) {
      throw Fail(198, "options of the models need replicates(#), with which models are fitted again");
    }
    const Texts features = fitted.features();
    const int p = static_cast<int>(features.size());
    std::vector<int32_t> counts(size(p, p));
    check(bart_interaction_counts(fitted.model.get(), counts.data()));
    s.add_matrix("m_mean", rows_of(counts, p, p), features, features);
    s.set("replicated", 0.0);
    s.set("features", join(features));
    return;
  }
  const int replicates = replicates_of(options, 5, 2);
  const Json refit = few_trees(refit_options(fitted, options));
  const Training data = training_data(fitted, refit);
  const Table table(data.x, false);
  const EngineOptions engine(refit, data.x.names, data.classification);
  const Texts features = features_of(table, engine);
  const int p = static_cast<int>(features.size());
  Numbers mean(size(p, p)), sd(size(p, p));
  {
    Progress progress(options.log());
    check(bart_replicate_interactions(table.get(), data.y.data(), engine.get(), replicates, options.threads(), &Progress::report, &progress, mean.data(), sd.data()));
  }
  fitted.figures["interactions"] = [=](int num_plot) {
    bart_figure* out = nullptr;
    check(bart_plot_interactions(pointers(features).data(), mean.data(), sd.data(), p, replicates, num_plot < 0 ? 50 : num_plot, &out));
    return out;
  };
  s.add_matrix("m_mean", rows_of(mean, p, p), features, features);
  s.add_matrix("m_sd", rows_of(sd, p, p), features, features);
  s.set("replicated", 1.0);
  s.set("features", join(features));
}

// bartmachine_select [if] [in] [, replicates(#) permutations(#) seltrees(#) selalpha(#) options]
void select() {
  Session& s = session();
  Fitted& fitted = current();
  const Options options = read_options(with({{"replicates", "int"}, {"permutations", "int"}, {"seltrees", "int"}, {"selalpha", "real"},
                                            {"verbose", "flag"}}, COMMON));
  Json refit = refit_options(fitted, options);
  refit.erase("num_trees");  // the number of trees of the selection is its own (seltrees()), not that of the model
  const Training data = training_data(fitted, refit);
  const Table table(data.x, false);
  const EngineOptions engine(refit, data.x.names, data.classification);
  const Texts features = features_of(table, engine);
  const int p = static_cast<int>(features.size());
  Numbers inclusion(size(p)), local(size(p)), global_se(size(p));
  double global_max = NONE;
  std::vector<int32_t> chosen(size(p, 3));
  say_permutations(options, options.integer("permutations", 100), options.number("selalpha", 0.05));
  {
    Progress progress(options.log());
    check(bart_select_variables_with_cutoffs(table.get(), data.y.data(), engine.get(), options.integer("replicates", 10), options.integer("permutations", 100),
                                             options.integer("seltrees", 20), options.number("selalpha", 0.05), options.threads(), &Progress::report, &progress,
                                             inclusion.data(), chosen.data(), local.data(), &global_max, global_se.data()));
  }
  fitted.figures["select"] = [=](int num_plot) {
    bart_figure* out = nullptr;
    check(bart_plot_variable_selection(pointers(features).data(), p, inclusion.data(), chosen.data(), local.data(), global_max, global_se.data(),
                                       num_plot < 0 ? p : num_plot, &out));
    return out;
  };
  Rows rows;
  Texts by_rule[3];  // local, global max, global SE
  for (int j = 0; j < p; j++) {
    const std::size_t i = size(j);
    rows.push_back({inclusion[i], local[i], global_max, global_se[i]});
    for (int rule = 0; rule < 3; rule++) {
      const bool is_chosen = chosen[i + size(p, rule)] != 0;
      rows.back().push_back(is_chosen ? 1 : 0);
      if (is_chosen) {
        by_rule[rule].push_back(features[i]);
      }
    }
  }
  s.add_matrix("m_select", rows, features, {"proportion", "local_cutoff", "global_max_cutoff", "global_se_cutoff", "local", "global_max", "global_se"});
  s.set("features", join(features));
  s.set("local", join(by_rule[0]));
  s.set("global_max", join(by_rule[1]));
  s.set("global_se", join(by_rule[2]));
  s.set("global_max_cutoff", global_max);
  const auto shown = [](const Texts& names) { return names.empty() ? std::string("(none)") : join(names); };
  say("Variables selected (features of the model: a factor has one per level)");
  say("  local rule:      " + shown(by_rule[0]));
  say("  global SE rule:  " + shown(by_rule[2]));
  say("  global max rule: " + shown(by_rule[1]));
}

// bartmachine_select_cv [if] [in] [, folds(#) foldvar(varname) genfolds(newvar) replicates(#) permutations(#) seltrees(#) selalpha(#) finaltrees(#)
// probrule(#) options]: R's var_selection_by_permute_cv(): the rule of bartmachine_select whose features predict best out of fold
void select_cv() {
  Session& s = session();
  const Fitted& fitted = current();
  const Options options = read_options(with({{"folds", "int"}, {"foldvar", "word"}, {"genfolds", "word"}, {"replicates", "int"}, {"permutations", "int"},
                                             {"seltrees", "int"}, {"selalpha", "real"}, {"finaltrees", "int"}, {"probrule", "real"}, {"verbose", "flag"}}, COMMON));
  check_new_names(options.has("genfolds") ? Texts{options.word("genfolds", "")} : Texts());
  Json refit = refit_options(fitted, options);
  refit.erase("num_trees");
  const Training data = training_data(fitted, refit, {options.word("foldvar", "")});
  const std::vector<int> rows = estimation_rows();
  const Folds folds = folds_of(options, rows);
  const Table table(data.x, false);
  const EngineOptions engine(refit, data.x.names, data.classification);
  const Texts features = features_of(table, engine);
  const int p = static_cast<int>(features.size()), permutations = options.integer("permutations", 100);
  const double alpha = options.number("selalpha", 0.05);
  say_permutations(options, permutations, alpha);
  bart_results* out = nullptr;
  {
    Progress progress(options.log());
    check(bart_select_variables_cv(table.get(), data.y.data(), engine.get(), folds.data(), folds.count, options.integer("replicates", 5), permutations,
                                   options.integer("seltrees", 20), alpha, options.integer("finaltrees", 50), options.number("probrule", 0.5), options.threads(),
                                   &Progress::report, &progress, &out));
  }
  const Results r(out);
  const Texts rules = {"local", "global_max", "global_se"};
  const Numbers errors = r["error_by_method"], inclusion = r["inclusion"], chosen = r["chosen"];
  Rows selection;
  for (int j = 0; j < p; j++) {
    selection.push_back({inclusion[size(j)], chosen[size(j)], chosen[size(j) + size(p)], chosen[size(j) + size(p, 2)]});
  }
  Texts important;
  for (const double j : r["important_vars_cv"]) {
    important.push_back(features.at(static_cast<std::size_t>(j)));
  }
  s.add_matrix("m_select", selection, features, {"proportion", "local", "global_max", "global_se"});
  s.add_matrix("m_errors", rows_of(errors, folds.count, 3), numbered("fold", size(folds.count)), rules);
  const std::string best = rules.at(static_cast<std::size_t>(r["best_method"].at(0)));
  s.set("best_method", best);
  s.set("important_vars", join(important));
  s.set("features", join(features));
  s.set("num_folds", static_cast<double>(folds.count));
  folds_variable(options, r, rows);
  say("Variable selection by cross-validation: the " + best + " rule predicts best out of fold");
  say("  variables selected: " + (important.empty() ? std::string("(none)") : join(important)));
}

// The permutation test of bartmachine_permtest and bartmachine_linearity, with what they return and show; with linearity, y is the response and the
// null draws are the engine's sign flips of the residuals of its least-squares regression (bart_linearity_test), not permutations
void test_by_permutation(Fitted& fitted, const Options& options, const Json& refit, const Predictors& x, const Numbers& y, bool classification, const Texts& columns,
                         const std::string& title, bool linearity = false) {
  Session& s = session();
  const Table table(x, false);
  const EngineOptions engine(refit, x.names, classification);
  std::vector<int32_t> numbers;
  for (const std::string& v : columns) {
    numbers.push_back(static_cast<int32_t>(std::find(x.names.begin(), x.names.end(), v) - x.names.begin()));
  }
  const int permutations = options.integer("permutations", 100);
  int32_t stop_after = 0, done = 0;
  if (options.has("stopalpha")) {
    check(bart_permutation_stop_after(options.mine["stopalpha"].number(), permutations, &stop_after));
  }
  Numbers fits(size(std::max(permutations, 1)));
  double fit_of_model = NONE, p_value = NONE;
  {
    Progress progress(options.log());
    if (linearity) {
      check(bart_linearity_test(table.get(), y.data(), engine.get(), permutations, stop_after, options.threads(), &Progress::report, &progress, &fit_of_model,
                                fits.data(), &done, &p_value));
    } else {
      check(bart_permutation_test_ex(table.get(), y.data(), engine.get(), numbers.empty() ? nullptr : numbers.data(), static_cast<int32_t>(numbers.size()),
                                     permutations, stop_after, options.threads(), &Progress::report, &progress, &fit_of_model, fits.data(), &done, &p_value));
    }
  }
  fits.resize(size(done));
  const int n = x.num_rows;
  const bool all = columns.empty();
  fitted.figures["permtest"] = [=](int) {
    bart_figure* out = nullptr;
    check(bart_plot_permutation_test(fit_of_model, fits.data(), static_cast<int32_t>(fits.size()), p_value, classification ? 1 : 0, n,
                                     all ? "bartMachine omnibus test for covariate importance" : "bartMachine test for importance of covariate(s)", &out));
    return out;
  };
  s.set("p", p_value);
  s.set("fit", fit_of_model);
  s.set("num_permutations", static_cast<double>(done));
  s.set("tested", join(columns));
  s.set("has_matrix", 0.0);
  if (!fits.empty() && fits.size() <= MATRIX_ROWS) {
    Rows rows;
    Texts names;
    for (std::size_t j = 0; j < fits.size(); j++) {
      rows.push_back({fits[j]});
      names.push_back("p" + std::to_string(j + 1));
    }
    s.add_matrix("m_permuted", rows, names, {"fit"});
    s.set("has_matrix", 1.0);
  }
  say(title);
  say(format("  %s of the model: %.4f", classification ? "share misclassified" : "pseudo R-squared", fit_of_model));
  say(format("  permutations: %d    p-value: %.4f", static_cast<int>(done), p_value));
}

// bartmachine_permtest [varlist] [if] [in] [, permutations(#) stopalpha(#) options]
void permtest() {
  Fitted& fitted = current();
  const Options options = read_options(with({{"permutations", "int"}, {"stopalpha", "real"}}, COMMON));
  Texts columns;
  for (const std::string& term : session().words("vars")) {
    columns.push_back(term.compare(0, 2, "i.") == 0 ? term.substr(2) : term);
    if (!contains(fitted.indepvars, columns.back())) {
      throw Fail(198, columns.back() + " is not a predictor of the model: they are " + join(fitted.indepvars));
    }
  }
  const Json refit = refit_options(fitted, options);
  const Training data = training_data(fitted, refit);
  test_by_permutation(fitted, options, refit, data.x, data.y, data.classification, columns,
                      "Permutation test of " + (columns.empty() ? std::string("all predictors") : join(columns)));
}

// bartmachine_linearity [if] [in] [, permutations(#) stopalpha(#) options]: R's linearity_test() of the response of the model on its predictors: a model of the
// residuals of the least-squares regression, compared with models of sign flips of them (bart_linearity_test)
void linearity() {
  Fitted& fitted = current();
  if (fitted.classification()) {
    throw Fail(198, "the linearity test is for regressions; the model is a classification");
  }
  const Options options = read_options(with({{"permutations", "int"}, {"stopalpha", "real"}}, COMMON));
  const Json refit = refit_options(fitted, options);
  const Training data = training_data(fitted, refit);
  test_by_permutation(fitted, options, refit, data.x, data.y, false, {},
                      "Linearity test: sign-flip test of all predictors in a model of the residuals of the linear regression", true);
}

// ---- Convergence, nodes, weights

// bartmachine_convergence [if] [in] [, numrows(#) rows(numlist) rhatthreshold(#) gewekefrac1(#) gewekefrac2(#) gewekezthreshold(#) maxrowsshown(#) threads(#)]:
// R's bart_machine_convergence_diagnostics() and its print()
void convergence() {
  Session& s = session();
  const Fitted& fitted = current(true);
  if (fitted.wrapper != nullptr) {
    throw Fail(198, "the model is a " + fitted.kind() + " model: the diagnostics are for the models of bartmachine");
  }
  const bart_multiclass* const classes = fitted.multiclass.get();  // null: a regression or classification
  const Options options = read_options({{"numrows", "int"}, {"rows", "ints"}, {"rhatthreshold", "real"}, {"gewekefrac1", "real"}, {"gewekefrac2", "real"},
                                        {"gewekezthreshold", "real"}, {"maxrowsshown", "int"}, {"threads", "int"}}, false);
  // 0 for a loaded model; the engine refuses a loaded multiclass model, which has no record of its chains
  const int num_fitted = classes != nullptr ? std::max(fitted.num_rows, 0) : bart_num_rows(fitted.model.get());
  Predictors x;
  std::unique_ptr<Table> training;
  if (num_fitted > 0 && options.integer("numrows", 50) != 0) {
    // the training data: the estimation sample, or the observations of if and in, which must be those of the fit
    need_all(fitted.indepvars, {}, fitted.factorvars);
    x = predictors_of(fitted, estimation_rows());
    if (x.num_rows != num_fitted) {
      throw Fail(198, format("the model was fitted to %d observations and %d are selected: give those of the fit (if, in)", num_fitted, x.num_rows));
    }
    training = std::make_unique<Table>(x, true);
  } else if (options.has("rows")) {
    throw Fail(198, "rows() needs the training data, which a model loaded from a file does not have");
  }
  std::vector<int32_t> chosen;
  for (const double v : options.mine["rows"].numbers()) {
    chosen.push_back(static_cast<int32_t>(v));
  }
  const int count = !chosen.empty() ? static_cast<int>(chosen.size()) : options.integer("numrows", training == nullptr ? 0 : 50);
  if (count > 0 && training == nullptr) {
    throw Fail(198, "numrows() needs the training data, which a model loaded from a file does not have");
  }
  bart_results* out = nullptr;
  const auto diagnose = [&](auto f, const auto* model) {
    check(f(model, training == nullptr ? nullptr : training->get(), count, chosen.empty() ? nullptr : chosen.data(), options.number("rhatthreshold", 1.01),
            options.number("gewekefrac1", 0.1), options.number("gewekefrac2", 0.5), options.number("gewekezthreshold", 1.96), options.threads(), &out));
  };
  if (classes != nullptr) {
    diagnose(bart_multiclass_convergence_diagnostics, classes);
  } else {
    diagnose(bart_convergence_diagnostics, fitted.model.get());
  }
  const Results r(out);
  Texts names = {"quantity", "row", "rhat", "ess_bulk", "ess_tail", "flag", "geweke_z_max", "geweke_flag"};
  Rows columns;
  for (const std::string& name : names) {
    columns.push_back(r[name.c_str()]);
  }
  Texts of_class(columns[0].size());  // of a multiclass model, "_<class>"
  if (classes != nullptr) {
    names.push_back("class");
    columns.push_back(r["class"]);
    const Texts labels = class_labels(classes);
    for (std::size_t i = 0; i < of_class.size(); i++) {
      of_class[i] = "_" + class_text(labels.at(static_cast<std::size_t>(columns.back()[i])));
      columns.back()[i] += 1;  // numbered from 1 here
    }
  }
  s.set("has_matrix", 0.0);
  if (columns[0].size() <= MATRIX_ROWS) {
    Texts stripe;
    const char* const labels[] = {"sigsq", "k", "num_leaves"};
    for (std::size_t i = 0; i < columns[0].size(); i++) {
      const int quantity = static_cast<int>(columns[0][i]);  // 3 and, of a multiclass model, 4: at a row
      stripe.push_back((quantity >= 3 ? "row" + shortest(columns[1][i]) : labels[quantity]) + of_class[i]);
    }
    s.add_matrix("m_diagnostics", across(columns), stripe, names);
    s.set("has_matrix", 1.0);
  }
  for (const char* name : {"max_rhat", "converged", "num_chains", "draws_per_chain"}) {
    s.set(name, r[name].at(0));
  }
  Texts rows_checked;
  for (const double v : r["rows"]) {
    rows_checked.push_back(shortest(v));
  }
  s.set("rows", join(rows_checked));
  const int max_rows_shown = options.integer("maxrowsshown", 10);
  say_text([&](char* buffer, std::size_t* bytes) {
    return classes != nullptr ? bart_multiclass_convergence_text(classes, r.get(), max_rows_shown, buffer, bytes)
                              : bart_convergence_text(r.get(), max_rows_shown, buffer, bytes);
  });
}

// bartmachine_nodes [if] [in] [, sample(#)]: R's extract_raw_node_data(g = #), a row per node of the trees of posterior sample #; with the training data (the
// estimation sample) the numbers of records and the posterior moments of the leaves
void nodes() {
  Session& s = session();
  const Fitted& fitted = current();
  const Options options = read_options({{"sample", "int"}}, false);
  const int sample = options.integer("sample", 1), draws = bart_num_samples(fitted.model.get());
  if (sample < 1 || sample > draws) {
    throw Fail(198, "sample() must be between 1 and " + std::to_string(draws));
  }
  Predictors x;
  std::unique_ptr<Table> training;
  if (bart_num_rows(fitted.model.get()) > 0) {
    need_all(fitted.indepvars, {}, fitted.factorvars);
    x = predictors_of(fitted, estimation_rows());
    if (x.num_rows == fitted.num_rows) {
      training = std::make_unique<Table>(x, true);
    }
  }
  bart_results* out = nullptr;
  check(bart_node_table(fitted.model.get(), training == nullptr ? nullptr : training->get(), sample - 1, &out));
  const Results r(out);
  Texts names, stripe;
  Rows columns;
  for (int j = 0; j < bart_results_count(r.get()); j++) {
    names.emplace_back(bart_results_name(r.get(), j));
    columns.push_back(r[names.back().c_str()]);
  }
  const int count = static_cast<int>(columns.at(0).size());
  if (size(count) > MATRIX_ROWS) {
    throw Fail(198, format("the trees of the sample have %d nodes, more than a matrix holds (%d)", count, static_cast<int>(MATRIX_ROWS)));
  }
  for (int i = 1; i <= count; i++) {
    stripe.push_back("n" + std::to_string(i));
  }
  const Numbers is_leaf = r["is_leaf"];
  const int leaves = static_cast<int>(std::accumulate(is_leaf.begin(), is_leaf.end(), 0.0));
  s.add_matrix("m_nodes", across(columns), stripe, names);
  s.set("num_nodes", static_cast<double>(count));
  s.set("num_leaves", static_cast<double>(leaves));
  s.set("sample", static_cast<double>(sample));
  s.set("with_data", training == nullptr ? 0.0 : 1.0);
  say(format("Nodes of the trees of posterior sample %d: %d (%d leaves) in r(nodes)", sample, count, leaves) +
      (training != nullptr ? "" : "; without the training data, no numbers of records or posterior moments"));
}

// bartmachine_weights [if] [in] [, regressionkludge threads(#)]: R's get_projection_weights(): the weight of every training observation (the estimation sample)
// in the prediction at each observation of if and in; regressionkludge: R's regression_kludge
void weights() {
  Session& s = session();
  const Fitted& fitted = current();
  if (fitted.num_rows <= 0 || s.get("esample").empty()) {
    throw Fail(198, "the projection weights need the training data: the estimation sample of a fit in this session");
  }
  const Options options = read_options({{"regressionkludge", "flag"}, {"threads", "int"}}, false);
  const bool scaled = options.has("regressionkludge");
  need_all(fitted.indepvars, {s.get("esample"), scaled ? fitted.depvar : ""}, fitted.factorvars);
  const Predictors x = predictors_of(fitted, s.selected(s.get("esample"))), x_new = predictors_of(fitted, estimation_rows());
  if (x.num_rows != fitted.num_rows) {
    throw Fail(198, "the estimation sample changed since the fit");
  }
  const int rows = x_new.num_rows, n = x.num_rows;
  if (size(rows) > MATRIX_ROWS || size(n) > MATRIX_ROWS) {
    throw Fail(198, format("r(weights) would have more than %d rows or columns: select fewer observations with if or in", static_cast<int>(MATRIX_ROWS)));
  }
  if (rows == 0) {
    throw Fail(2000, "no observations");
  }
  const Table training(x, true), at(x_new, true);
  Numbers w(size(rows, n));
  if (scaled) {
    const Numbers y = response(fitted.depvar, s.selected(s.get("esample")));
    check(bart_scaled_projection_weights(fitted.model.get(), training.get(), y.data(), at.get(), options.threads(), w.data()));
  } else {
    check(bart_projection_weights(fitted.model.get(), training.get(), at.get(), options.threads(), w.data()));
  }
  s.add_matrix("m_weights", rows_of(w, rows, n), numbered("r", size(rows)), numbered("t", size(n)));
  s.set("num_rows", static_cast<double>(rows));
  say(format("Projection weights of %d training observations at %d observations in r(weights)", n, rows));
}

// bartmachine_leaves [if] [in] [, sample(#) same tree(#) generate(stub)]: the leaf that each observation of if and in reaches in every tree of a posterior sample
// and, with same, which training observations (the estimation sample) are in the same leaf, R's node_prediction_training_data_indices(). That comes from the
// leaves and not from bart_same_leaf(), which gives all samples at once: hundreds of times the memory.
void leaves() {
  Session& s = session();
  const Fitted& fitted = current();
  const Options options = read_options({{"sample", "int"}, {"same", "flag"}, {"tree", "int"}, {"generate", "word"}}, false);
  const bart_model* const model = fitted.model.get();
  const int sample = options.integer("sample", 1), draws = bart_num_samples(model), trees = bart_num_trees(model), tree = options.integer("tree", 0);
  if (sample < 1 || sample > draws) {
    throw Fail(198, "sample() must be between 1 and " + std::to_string(draws));
  }
  const bool same = options.has("same");
  if (options.has("tree") && (!same || tree < 1 || tree > trees)) {
    throw Fail(198, "tree() goes with same, and must be between 1 and " + std::to_string(trees));
  }
  const std::string stub = options.word("generate", "");
  const Texts new_names = stub.empty() ? Texts() : numbered(stub, size(trees));
  check_new_names(new_names);
  if (same && (fitted.num_rows <= 0 || s.get("esample").empty())) {
    throw Fail(198, "the option same needs the training data: the estimation sample of a fit in this session");
  }
  need_all(fitted.indepvars, {same ? s.get("esample") : ""}, fitted.factorvars);
  const NewData data = new_data(fitted);
  if (data.keep.empty()) {
    throw Fail(2000, "no observations");
  }
  const auto leaves_of = [&](const Predictors& x) {  // of this sample: x.num_rows x trees
    const Table at(x, true);
    std::vector<int32_t> all(size(x.num_rows, draws) * size(trees));
    check(bart_leaves(model, at.get(), all.data()));
    Rows out;
    for (int m = 0; m < trees; m++) {
      const auto from = all.begin() + static_cast<std::ptrdiff_t>(size(x.num_rows) * (size(sample - 1) + size(draws, m)));
      out.emplace_back(from, from + x.num_rows);
    }
    return out;
  };
  const Rows of_new = leaves_of(data.x);
  const std::size_t n = size(data.x.num_rows);
  s.set("has_matrix", 0.0);
  if (n <= MATRIX_ROWS && size(trees) <= MATRIX_ROWS) {
    s.add_matrix("m_leaves", across(of_new), numbered("r", n), numbered("tree", size(trees)));
    s.set("has_matrix", 1.0);
  }
  s.set("has_same", 0.0);
  if (same) {
    const Predictors x = predictors_of(fitted, s.selected(s.get("esample")));
    if (x.num_rows != fitted.num_rows) {
      throw Fail(198, "the estimation sample changed since the fit");
    }
    const std::size_t training = size(x.num_rows);
    if (n > MATRIX_ROWS || training > MATRIX_ROWS) {
      throw Fail(198, format("r(same_leaf) would have more than %d rows or columns: select fewer observations with if or in", static_cast<int>(MATRIX_ROWS)));
    }
    const Rows of_training = leaves_of(x);
    Rows shared(n, Numbers(training, 0.0));
    for (int m = 0; m < trees; m++) {
      if (tree != 0 && m != tree - 1) {
        continue;
      }
      for (std::size_t i = 0; i < n; i++) {
        for (std::size_t j = 0; j < training; j++) {
          shared[i][j] += of_new[size(m)][i] == of_training[size(m)][j] ? 1 : 0;
        }
      }
    }
    s.add_matrix("m_same", shared, numbered("r", n), numbered("t", training));
    s.set("has_same", 1.0);
  }
  s.set("sample", static_cast<double>(sample));
  s.set("num_rows", static_cast<double>(n));
  s.set("num_trees", static_cast<double>(trees));
  if (!stub.empty()) {
    new_variables(new_names, of_new, data.keep, data.rows);
  }
  say(format("The leaves of %d observations in the %d trees of posterior sample %d", static_cast<int>(n), trees, sample));
  say_skipped(data.skipped);
}

// bartmachine_dummify varlist [if] [in], generate(stub) [usemissing missingindicators factororders(#)]: R's dummify_data(): the model matrix that the trees of a
// model of these predictors split on, a new variable per feature, labelled with its name
void dummify() {
  Session& s = session();
  const Texts indepvars = s.words("indepvars"), factorvars = s.words("factorvars");
  const Options options = read_options({{"generate", "word"}, {"usemissing", "flag"}, {"missingindicators", "flag"}, {"factororders", "int"}}, false);
  const std::string stub = options.word("generate", "");
  if (stub.empty()) {
    throw Fail(198, "option generate(stub) is required: the new variables are stub1, stub2, ...");
  }
  need_all(indepvars, {}, factorvars);
  const std::vector<int> rows = estimation_rows();
  const Predictors x = predictors(indepvars, factorvars, rows);
  if (x.num_rows == 0) {
    throw Fail(2000, "no observations");
  }
  Json given = Json::object();
  for (const Json::Member& m : options.mine.members()) {
    if (m.first != "generate") {
      given.set(ENGINE_OPTIONS.at(m.first).name, m.second);
    }
  }
  const Table table(x, false);
  const EngineOptions engine(given, x.names, false);
  const Texts features = features_of(table, engine);
  const int p = static_cast<int>(features.size());
  Numbers matrix(size(x.num_rows, p));
  check(bart_model_matrix(table.get(), engine.get(), matrix.data()));
  const Texts names = numbered(stub, features.size());
  check_new_names(names);
  std::vector<int> keep(rows.size());
  std::iota(keep.begin(), keep.end(), 0);
  new_variables(names, columns_of(matrix, x.num_rows, p), keep, rows);
  set_labels(features);
  s.set("created", join(names));
  s.set("features", join(features));
  s.set("num_features", static_cast<double>(p));
  say(format("%d features in %s to %s: %s", p, names.front().c_str(), names.back().c_str(), join(features).c_str()));
}

// ---- Cross-validation, the number of trees, partial dependence

// The points of the grid of bartmachine_cv
struct Grid {
  Texts names;                  // Stata's names of the numbers of a point
  std::vector<Numbers> points = {{}};

  // every combination of the points so far with these values
  void combine(const Texts& its_names, const std::vector<Numbers>& values) {
    names.insert(names.end(), its_names.begin(), its_names.end());
    std::vector<Numbers> all;
    for (const Numbers& p : points) {
      for (const Numbers& v : values) {
        all.push_back(p);
        all.back().insert(all.back().end(), v.begin(), v.end());
      }
    }
    points = all;
  }
  void add(const Options& options, const std::string& name) {
    if (options.has(name + "grid")) {
      std::vector<Numbers> values;
      for (const double v : options.mine[name + "grid"].numbers()) {
        values.push_back({v});
      }
      combine({name}, values);
    }
  }
  // the values of one name at every point; empty: it is not in the grid
  Numbers column(const std::string& name) const {
    Numbers out;
    const auto found = std::find(names.begin(), names.end(), name);
    if (found != names.end()) {
      for (const Numbers& p : points) {
        out.push_back(p[static_cast<std::size_t>(found - names.begin())]);
      }
    }
    return out;
  }
  std::string settings(std::size_t point) const {
    Texts out;
    for (std::size_t i = 0; i < names.size(); i++) {
      out.push_back(names[i] + "(" + shortest(points[point][i]) + ")");
    }
    return join(out);
  }
};

// bartmachine_cv [if] [in] [, kgrid() qgrid() nugrid() nuqgrid() alphagrid() treesgrid() folds(#) foldvar(varname) genfolds(newvar) loss() probrule(#)
// generate(stub) options]: R's k_fold_cv() at every point
void cv() {
  Session& s = session();
  const Fitted& fitted = current();
  const std::vector<std::pair<std::string, std::string>> in_grid = {{"k", "k"}, {"q", "q"}, {"nu", "nu"}, {"alpha", "alpha"}, {"trees", "num_trees"}};  // Stata's, the engine's
  Kinds own = with({{"nuqgrid", "reals"}, {"folds", "int"}, {"foldvar", "word"}, {"genfolds", "word"}, {"generate", "word"}, {"loss", "word"},
                    {"probrule", "real"}}, COMMON);
  for (const auto& g : in_grid) {
    own[g.first + "grid"] = g.first == "trees" ? "ints" : "reals";
  }
  const Options options = read_options(own);
  Grid grid;  // every combination, the first option slowest
  if (options.has("nuqgrid")) {
    // pairs of nu and q, as R's nu_q_cvs, in R's order: alpha slowest, then k, the pairs, the trees
    const Numbers pairs = options.mine["nuqgrid"].numbers();
    if (pairs.size() % 2 != 0 || options.has("nugrid") || options.has("qgrid")) {
      throw Fail(198, "nuqgrid() takes pairs of nu and q, and not together with nugrid() or qgrid()");
    }
    grid.add(options, "alpha");
    grid.add(options, "k");
    std::vector<Numbers> values;
    for (std::size_t j = 0; j < pairs.size(); j += 2) {
      values.push_back({pairs[j], pairs[j + 1]});
    }
    grid.combine({"nu", "q"}, values);
    grid.add(options, "trees");
  } else {
    for (const auto& g : in_grid) {
      grid.add(options, g.first);
    }
  }
  Json refit = refit_options(fitted, options);
  for (const auto& g : in_grid) {
    if (contains(grid.names, g.first)) {
      refit.erase(g.second);  // the grid has the values of this option
    }
  }
  const Numbers k = grid.column("k"), q = grid.column("q"), nu = grid.column("nu"), alpha = grid.column("alpha"), trees_given = grid.column("trees");
  const std::vector<int32_t> trees(trees_given.begin(), trees_given.end());
  const auto pointer = [](const auto& v) { return v.empty() ? nullptr : v.data(); };
  const int num_points = static_cast<int>(grid.points.size());
  const bart_grid engine_grid = {num_points, pointer(k), pointer(q), pointer(nu), pointer(alpha), pointer(trees)};

  const bool classification = fitted.classification();
  const int32_t loss_code = loss_of(options, classification);
  const std::string loss = options.word("loss", classification ? "brier" : "rmse");
  const std::string foldvar = options.word("foldvar", ""), stub = options.word("generate", "");
  Texts new_names = stub.empty() ? Texts() : numbered(stub, size(num_points));
  if (options.has("genfolds")) {
    new_names.push_back(options.word("genfolds", ""));
  }
  check_new_names(new_names);
  const Training data = training_data(fitted, refit, {foldvar});
  const std::vector<int> rows = estimation_rows();
  const Folds folds = folds_of(options, rows);
  const Table table(data.x, false);
  const EngineOptions engine(refit, data.x.names, classification);
  const int n = data.x.num_rows;
  bart_results* out = nullptr;
  {
    Progress progress(options.log());
    check(bart_k_fold_cv(table.get(), data.y.data(), engine.get(), &engine_grid, folds.data(), folds.count, loss_code, options.number("probrule", 0.5),
                         options.threads(), &Progress::report, &progress, &out));
  }
  const Results r(out);
  const Numbers losses = r["oos_error"];
  const double chosen = r["best"].at(0);  // from 0, NaN if the loss is defined for no point
  const std::size_t best = std::isnan(chosen) ? losses.size() : static_cast<std::size_t>(chosen);
  Rows matrix;
  for (std::size_t j = 0; j < losses.size(); j++) {
    matrix.push_back(grid.points[j]);
    matrix.back().push_back(losses[j]);
  }
  const Texts row_names = numbered("point", losses.size());
  // R's errors of every point and, for a classification, the matrices that R prints: actual by predicted, with the shares of errors in the margins
  const Texts errors = classification ? Texts{"misclassification_error", "brier_score", "log_loss"} : Texts{"L1_err", "L2_err", "rmse", "PseudoRsq"};
  Rows by_error;
  for (const std::string& name : errors) {
    by_error.push_back(r[name.c_str()]);
  }
  s.add_matrix("m_errors", across(by_error), row_names, errors);
  s.set("has_confusion", 0.0);
  if (classification && losses.size() * 3 <= MATRIX_ROWS) {
    const Texts shown = {fitted.labels.empty() ? shortest(fitted.classes[1]) : fitted.labels[0], fitted.labels.empty() ? shortest(fitted.classes[0]) : fitted.labels[1]};
    const Numbers all = r["confusion_matrix"];  // 3 x 3 num_points
    Rows confusion;
    Texts names;
    for (std::size_t j = 0; j < losses.size(); j++) {
      for (std::size_t row = 0; row < 3; row++) {
        confusion.push_back({all[row + 9 * j], all[row + 3 + 9 * j], all[row + 6 + 9 * j]});
        names.push_back("p" + std::to_string(j + 1) + "_" + (row < 2 ? "actual_" + shown[row] : "error"));
      }
    }
    s.add_matrix("m_confusion", confusion, names, {"predicted_" + shown[0], "predicted_" + shown[1], "error"});
    s.set("has_confusion", 1.0);
  }
  Texts column_names = grid.names;
  column_names.push_back(loss);
  s.add_matrix("m_cv", matrix, row_names, column_names);
  s.set("loss", loss);
  s.set("best", chosen + 1);
  s.set("best_loss", best < losses.size() ? losses[best] : NONE);
  s.set("num_points", static_cast<double>(num_points));
  s.set("num_folds", static_cast<double>(folds.count));
  s.set("best_options", best < losses.size() ? grid.settings(best) : "");
  if (!new_names.empty()) {
    Rows columns = stub.empty() ? Rows() : columns_of(r["y_hat"], n, num_points);
    if (options.has("genfolds")) {
      columns.push_back(r["folds"]);
    }
    std::vector<int> keep(rows.size());
    std::iota(keep.begin(), keep.end(), 0);
    new_variables(new_names, columns, keep, rows);
  }
  say(format("Cross-validation: %d point%s of the grid, loss: %s", num_points, num_points != 1 ? "s" : "", loss.c_str()));
  for (std::size_t j = 0; j < grid.points.size(); j++) {
    const std::string shown = grid.names.empty() ? "(the options of the model)" : grid.settings(j);
    say(format("  %3d  %-40s %.7g%s", static_cast<int>(j) + 1, shown.c_str(), losses[j], j == best && num_points > 1 ? "  <- smallest" : ""));
  }
}

// bartmachine_rmse [if] [in] [, treecounts(numlist) replicates(#) insample holdoutshare(#) options]
void rmse() {
  Session& s = session();
  Fitted& fitted = current();
  const Options options = read_options(with({{"treecounts", "ints"}, {"replicates", "int"}, {"insample", "flag"}, {"holdoutshare", "real"}}, COMMON));
  if (fitted.classification()) {
    throw Fail(198, "the RMSE by number of trees is for regressions; the model is a classification");
  }
  if (options.engine.has("num_trees")) {
    throw Fail(198, "the numbers of trees are given in treecounts(), not in trees()");
  }
  Json refit = refit_options(fitted, options);
  refit.erase("num_trees");
  const Numbers given = options.has("treecounts") ? options.mine["treecounts"].numbers() : Numbers{5, 10, 20, 30, 40, 50, 100, 150, 200};
  const std::vector<int32_t> counts(given.begin(), given.end());
  const int replicates = replicates_of(options, 4, 1), num_counts = static_cast<int>(counts.size());
  const bool in_sample = options.has("insample");
  const Training data = training_data(fitted, refit);
  const Table table(data.x, false);
  const EngineOptions engine(refit, data.x.names, false);
  Numbers rmses(size(replicates, num_counts));
  {
    Progress progress(options.log());
    check(bart_rmse_by_num_trees(table.get(), data.y.data(), engine.get(), counts.data(), num_counts, replicates, in_sample ? 1 : 0, options.number("holdoutshare", 0.3),
                                 options.threads(), &Progress::report, &progress, rmses.data()));
  }
  fitted.figures["rmse"] = [=](int) {
    bart_figure* out = nullptr;
    check(bart_plot_rmse_by_num_trees(counts.data(), num_counts, rmses.data(), replicates, in_sample ? 1 : 0, &out));
    return out;
  };
  Texts row_names, column_names, shown;
  for (int j = 1; j <= replicates; j++) {
    row_names.push_back("replicate" + std::to_string(j));
  }
  for (const int32_t m : counts) {
    shown.push_back(std::to_string(m));
    column_names.push_back("trees" + shown.back());
  }
  s.add_matrix("m_rmse", rows_of(rmses, replicates, num_counts), row_names, column_names);
  s.set("treecounts", join(shown));
  s.set("insample", in_sample ? 1.0 : 0.0);
}

// R's quantile() (type 7) of sorted numbers
double quantile(const Numbers& sorted, double p) {
  const double at = p * static_cast<double>(sorted.size() - 1), below = std::floor(at), share = at - below;
  const std::size_t i = static_cast<std::size_t>(below);
  const double a = sorted[i], b = sorted[std::min(i + 1, sorted.size() - 1)];
  return share >= 0.5 ? b - (b - a) * (1 - share) : a + (b - a) * share;
}

std::string description_of(const bart_figure* figure) {
  return text_of([&](char* buffer, std::size_t* bytes) { return bart_figure_json(figure, buffer, bytes); });
}

// bartmachine_pd feature [if] [in] [, values(numlist) level(#) threads(#)]
void pd() {
  Session& s = session();
  Fitted& fitted = current();
  const bart_model* const model = fitted.model.get();
  const Options options = read_options({{"values", "reals"}, {"level", "real"}, {"threads", "int"}}, false);
  const std::string feature = s.get("feature");
  const Texts features = fitted.features();
  if (split_words(feature).size() != 1) {
    throw Fail(198, "give one feature of the model: they are " + join(features));
  }
  const auto found = std::find(features.begin(), features.end(), feature);
  if (found == features.end()) {
    throw Fail(198, feature + " is not a feature of the model: they are " + join(features));
  }
  const double percent = options.level(), conf_level = options.conf_level();
  const NewData data = new_data(fitted);
  if (data.keep.empty()) {
    throw Fail(2000, "no observations");
  }
  Numbers values = {0, 1};  // of an indicator of a level of a factor, or of a missing value
  if (options.has("values")) {
    values = options.mine["values"].numbers();
  } else if (contains(fitted.indepvars, feature) && !contains(fitted.factorvars, feature)) {
    // as R's pd_plot(): these quantiles of the variable
    const auto j = std::find(data.x.names.begin(), data.x.names.end(), feature) - data.x.names.begin();
    Numbers column;
    for (const double v : data.x.numbers[static_cast<std::size_t>(j)]) {
      if (!std::isnan(v)) {
        column.push_back(v);
      }
    }
    if (column.empty()) {
      throw Fail(2000, feature + " has no values in these observations");
    }
    std::sort(column.begin(), column.end());
    values.clear();
    for (const double p : {0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95}) {
      values.push_back(quantile(column, p));
    }
    std::sort(values.begin(), values.end());
    values.erase(std::unique(values.begin(), values.end()), values.end());
  }
  const Table at(data.x, true);
  const int num_values = static_cast<int>(values.size()), draws = bart_num_samples(model);
  Numbers averages(size(num_values, draws));
  check(bart_partial_dependence(model, at.get(), static_cast<int32_t>(found - features.begin()), values.data(), num_values, options.threads(), averages.data()));
  const bool classification = fitted.classification();
  const MakeFigure figure = [=](int) {
    bart_figure* out = nullptr;
    check(bart_plot_partial_dependence(values.data(), num_values, averages.data(), draws, conf_level, feature.c_str(), classification ? 1 : 0, &out));
    return out;
  };
  // the numbers of the figure, which the engine computed: the values, the mean and the ends of the interval
  const FigurePointer drawn(figure(-1));
  const Json description = Json::parse(description_of(drawn.get()));
  Rows columns(4);  // value, mean, lower, upper
  for (const Json& layer : description["panels"].items().at(0)["layers"].items()) {
    if (layer["type"].text() == "ribbon") {
      columns[0] = layer["x"].numbers();
      columns[2] = layer["y"].numbers();
      columns[3] = layer["y_end"].numbers();
    } else if (layer["type"].text() == "points") {
      columns[1] = layer["y"].numbers();
    }
  }
  if (columns[0].empty() || columns[1].size() != columns[0].size()) {
    throw Fail(198, "the figure of the partial dependence is not as this version expects (a bug: please report it)");
  }
  fitted.figures["pd"] = figure;
  Texts row_names;
  for (std::size_t i = 1; i <= columns[0].size(); i++) {
    row_names.push_back("v" + std::to_string(i));
  }
  s.add_matrix("m_pd", across(columns), row_names, {"value", "mean", "lower", "upper"});
  s.set("feature_out", feature);
  s.set("num_values", static_cast<double>(num_values));
  s.set("level", percent);
}

// ---- Files

std::string with_extension(const std::string& path, const std::string& extension) {
  const std::size_t slash = path.find_last_of("/\\"), from = slash == std::string::npos ? 0 : slash + 1;
  const std::size_t name = path.find_first_not_of('.', from), dot = path.find_last_of('.');
  return name != std::string::npos && dot != std::string::npos && dot > name ? path : path + extension;
}

template <class T, class F>
std::string bytes_of(const T* model, F serialize) {
  std::size_t bytes = 0;
  check(serialize(model, nullptr, &bytes));
  std::string out(bytes, 0);
  check(serialize(model, reinterpret_cast<unsigned char*>(&out[0]), &bytes));
  return out;
}

void refuse_to_replace(const std::string& path, const Options& options) {
  if (file_exists(path) && !options.has("replace")) {
    throw Fail(602, "file " + path + " already exists: give the option replace");
  }
}

// bartmachine_save using filename [, replace]
void save() {
  Session& s = session();
  const Fitted& fitted = current(true);
  const Options options = read_options({{"replace", "flag"}}, false);
  const std::string path = with_extension(s.get("file"), ".bart");
  refuse_to_replace(path, options);
  write_file(path, fitted.model != nullptr        ? bytes_of(fitted.model.get(), bart_serialize)
                   : fitted.multiclass != nullptr ? bytes_of(fitted.multiclass.get(), bart_multiclass_serialize)
                                                  : bytes_of(fitted.wrapper.get(), bart_wrapper_serialize));
  // The model file is the engine's and is read by its packages for every language. It holds neither the classes nor which Stata variable was what, so these are
  // written beside it.
  const std::string kind = fitted.kind();
  Json beside = Json::object();
  beside.set("format", Json(1));
  beside.set("written_by", Json(std::string("bartmachine for Stata ") + BARTMACHINE_STATA_VERSION));
  beside.set("kind", Json(kind));
  beside.set("classification", Json(kind == "classification" || kind == "multiclass"));
  beside.set("classes", fitted.classes.empty() ? Json() : Json::array_of(fitted.classes));
  beside.set("depvar", Json(fitted.depvar));
  beside.set("indepvars", Json::array_of(fitted.indepvars));
  beside.set("factorvars", Json::array_of(fitted.factorvars));
  beside.set("secondvar", Json(fitted.second));
  beside.set("options", fitted.options);
  beside.set("num_rows", fitted.num_rows < 0 ? Json() : Json(fitted.num_rows));
  if (!fitted.values.empty()) {
    Json values = Json::object();
    for (const auto& v : fitted.values) {
      values.set(v.first, Json(v.second));
    }
    beside.set("class_values", values);
  }
  write_file(path + ".json", beside.dump() + "\n");
  s.set("file_out", path);
  say("model saved in " + path + ", with the classes and the roles of the variables in " + path + ".json");
}

// The model of a file, of any kind, with its columns
void read_model(const std::string& path, Fitted& fitted) {
  const std::string file = read_file(path);
  const auto* const bytes = reinterpret_cast<const unsigned char*>(file.data());
  int32_t kind = 0;
  bart_status status = bart_kind_of(bytes, file.size(), &kind);
  const auto column = [&](const char* name, int num_levels) {  // the model file has the names of the columns and which are factors
    fitted.indepvars.emplace_back(name);
    if (num_levels > 0) {
      fitted.factorvars.emplace_back(name);
    }
  };
  if (status == BART_OK && kind >= BART_KIND_MULTICLASS_SEQUENTIAL && kind <= BART_KIND_MULTICLASS_PROBIT) {
    bart_multiclass* m = nullptr;
    status = bart_multiclass_deserialize(bytes, file.size(), &m);
    fitted.multiclass.reset(m);
    for (int j = 0; status == BART_OK && j < bart_multiclass_num_columns(m); j++) {
      column(bart_multiclass_column_name(m, j), bart_multiclass_column_num_levels(m, j));
    }
  } else if (status == BART_OK && kind >= BART_KIND_CAUSAL && kind <= BART_KIND_HURDLE) {
    bart_wrapper* w = nullptr;
    status = bart_wrapper_deserialize(bytes, file.size(), &w);
    fitted.wrapper.reset(w);
    for (int j = 0; status == BART_OK && j < bart_wrapper_num_columns(w); j++) {
      column(bart_wrapper_column_name(w, j), bart_wrapper_column_num_levels(w, j));
    }
  } else if (status == BART_OK) {
    bart_model* m = nullptr;
    status = bart_deserialize(bytes, file.size(), &m);
    fitted.model.reset(m);
    for (int j = 0; status == BART_OK && j < bart_num_columns(m); j++) {
      column(bart_column_name(m, j), bart_column_num_levels(m, j));
    }
  }
  if (status != BART_OK) {
    throw Fail(610, path + " is not a model of bartMachine: " + bart_last_error());
  }
}

// Whether a model of another language, whose file does not say so, takes missing values: ask it, with one row of them
bool takes_missing(const Fitted& fitted) {
  Predictors row;
  row.num_rows = 1;
  row.incomplete = {1};
  for (const std::string& v : fitted.indepvars) {
    const bool is_factor = contains(fitted.factorvars, v);
    row.names.push_back(v);
    row.is_factor.push_back(is_factor ? 1 : 0);
    row.numbers.push_back(is_factor ? Numbers() : Numbers{NONE});
    row.factors.push_back(is_factor ? Factor{{}, {-1}} : Factor());
  }
  const Table at(row, true);
  double prediction = 0;
  return bart_predict(fitted.model.get(), at.get(), 1, &prediction) == BART_OK;
}

// bartmachine_use using filename [, name(name) classes(# #) depvar(varname)]
void use() {
  Session& s = session();
  const Options options = read_options({{"name", "word"}, {"classes", "reals"}, {"depvar", "word"}}, false);
  const std::string name = new_model_name(options), path = with_extension(s.get("file"), ".bart");
  if (!file_exists(path)) {
    throw Fail(601, "file " + path + " not found");
  }
  Json beside = Json::object();
  if (file_exists(path + ".json")) {
    const std::string text = read_file(path + ".json");
    try {
      beside = Json::parse(text);
    } catch (const std::runtime_error& e) {
      throw Fail(610, path + ".json: " + e.what());
    }
  }
  Numbers classes = options.has("classes") ? options.mine["classes"].numbers() : beside["classes"].numbers();
  if (!classes.empty() && (classes.size() != 2 || classes[0] == classes[1])) {
    throw Fail(198, "option classes() takes the two values of the response, that whose probability is predicted last");
  }
  auto fitted = std::make_shared<Fitted>();
  read_model(path, *fitted);
  const bool has_options = beside["options"].is_object();
  fitted->depvar = options.word("depvar", beside["depvar"].text());
  fitted->second = beside["secondvar"].text();
  fitted->num_rows = beside["num_rows"].is_number() ? static_cast<int>(beside["num_rows"].number()) : -1;
  fitted->options = has_options ? beside["options"] : Json::object();
  if (fitted->model == nullptr) {
    for (const Json::Member& v : beside["class_values"].members()) {
      fitted->values[v.first] = v.second.number();
    }
    if (!has_options && fitted->wrapper != nullptr && bart_wrapper_use_missing_data(fitted->wrapper.get()) != 0) {
      fitted->options.set("use_missing_data", Json(true));
    }
    models()[name] = fitted;
    if (fitted->multiclass != nullptr) {
      s.set("kind", "multiclass");
      model_results(name, *fitted);
    } else {
      wrapper_results(name, *fitted);
    }
    return;
  }
  s.set("kind", "");
  if (!fitted->classification()) {
    if (options.has("classes")) {
      throw Fail(198, "option classes() is for classifications; the model is a regression");
    }
    classes.clear();
  }
  fitted->classes = classes;
  if (!has_options && takes_missing(*fitted)) {
    fitted->options.set("use_missing_data", Json(true));
  }
  models()[name] = fitted;
  model_results(name, *fitted);
  if (fitted->classification() && classes.empty()) {
    say("note: the file has no classes (it was not saved by Stata): predict gives probabilities of the second class; for the option");
    say("      class of predict, and for the commands that fit again, give classes(# #)");
  }
}

// bartmachine_draws using filename [, sigsq | splits | concentrations  counttrees replace]: the posterior draws as a CSV file
void draws() {
  Session& s = session();
  const Fitted& fitted = current();
  const bart_model* const model = fitted.model.get();
  const Options options = read_options({{"sigsq", "flag"}, {"splits", "flag"}, {"concentrations", "flag"}, {"counttrees", "flag"}, {"replace", "flag"}}, false);
  const std::string what = chosen_kind(options, {"sigsq", "splits", "concentrations"});
  if (options.has("counttrees") && what != "splits") {
    throw Fail(198, "option counttrees needs option splits");
  }
  const std::string path = with_extension(s.get("file"), ".csv");
  refuse_to_replace(path, options);
  const int n = bart_num_samples(model), p = bart_num_features(model);
  Texts header = {"sigsq"};
  Rows rows;
  if (what == "splits") {
    header = stripe_names(fitted.features());
    std::vector<int32_t> counts(size(n, p));
    check(bart_inclusion_counts(model, options.has("counttrees") ? 1 : 0, counts.data()));
    rows = rows_of(counts, n, p);
  } else if (what == "concentrations") {  // of every iteration, the burn-in included: a column per chain
    const int iterations = bart_num_iterations(model) + 1, chains = bart_num_chains(model);
    Numbers all(size(iterations, chains));
    check(bart_split_concentrations(model, all.data()));
    header = numbered("chain", size(chains));
    rows = rows_of(all, iterations, chains);
  } else {
    if (fitted.classification()) {
      throw Fail(198, "a classification has no sigma^2: give the option splits for the numbers of splits");
    }
    Numbers sigsqs(size(n));
    check(bart_sigsqs(model, sigsqs.data()));
    rows = rows_of(sigsqs, n, 1);
  }
  // the first row of the concentrations is the start, iteration 0
  const bool by_iteration = what == "concentrations";
  std::string text = std::string(by_iteration ? "iteration," : "draw,") + join(header, ",") + "\n";
  for (std::size_t g = 0; g < rows.size(); g++) {
    text += std::to_string(by_iteration ? g : g + 1);
    for (const double v : rows[g]) {
      text += "," + (std::isnan(v) ? std::string() : shortest(v));
    }
    text += "\n";
  }
  write_file(path, text);
  s.set("file_out", path);
  s.set("num_draws", static_cast<double>(rows.size()));
  say(std::to_string(rows.size()) + " draws written to " + path + ": read them with import delimited");
}

// bartmachine_drop [name ... | _all]: frees models
void drop() {
  Session& s = session();
  Texts names = s.words("names");
  if (names.empty() && !s.get("model").empty()) {
    names = {s.get("model")};
  }
  if (names == Texts{"_all"}) {
    names.clear();
    for (const auto& m : models()) {
      names.push_back(m.first);
    }
  }
  for (const std::string& name : names) {
    if (models().count(name) == 0) {
      throw Fail(111, "model " + name + " not found");
    }
  }
  for (const std::string& name : names) {
    models().erase(name);
  }
  s.set("dropped", join(names));
}

// ---- Graphs

const Texts GRAPH_KINDS = {"convergence", "errors", "yvsyhat", "sigsq", "pd", "importance", "interactions", "rmse", "permtest", "select"};

struct PlotData {
  Predictors x;
  Numbers y;
};

// The observations of a graph of the data: those that the model can predict, with a response
PlotData plot_data(const Fitted& fitted) {
  if (fitted.depvar.empty()) {
    throw Fail(198, "the model was loaded from a file without its response: give bartmachine_use the option depvar()");
  }
  need_all(fitted.indepvars, {fitted.depvar}, fitted.factorvars);
  const std::vector<int> rows = estimation_rows();
  const Predictors x = predictors_of(fitted, rows);
  const Numbers y = numeric(fitted.depvar, rows);
  std::vector<int> keep;
  PlotData out;
  for (std::size_t i = 0; i < y.size(); i++) {
    if (!std::isnan(y[i]) && (fitted.use_missing() || x.incomplete[i] == 0)) {
      keep.push_back(static_cast<int>(i));
      out.y.push_back(y[i]);
    }
  }
  if (keep.empty()) {
    throw Fail(2000, "no observations");
  }
  out.x = x.at(keep);
  return out;
}

using Figures = std::vector<FigurePointer>;

void add_figure(Figures& parts, const std::function<bart_status(bart_figure**)>& make) {
  bart_figure* out = nullptr;
  check(make(&out));
  parts.emplace_back(out);
}

void convergence_figures(const Fitted& fitted, const Options& options, Figures& parts) {
  using Plot = bart_status (*)(const bart_model*, bart_figure**);
  const std::vector<std::pair<std::string, Plot>> known = {
      {"sigsqs", bart_plot_sigsqs}, {"mhacceptance", bart_plot_acceptance}, {"numnodes", bart_plot_tree_num_nodes}, {"treedepths", bart_plot_tree_depths}};
  Texts names;
  for (const auto& k : known) {
    names.push_back(k.first);
  }
  const Texts wanted = options.has("plots") ? options.mine["plots"].texts() : names;
  for (const std::string& w : wanted) {
    if (!contains(names, w)) {
      throw Fail(198, "option plots() takes any of " + join(names));
    }
  }
  const bart_model* const model = fitted.model.get();
  if (bart_num_iterations(model) == 0) {
    throw Fail(198, "a model that was loaded from a file has no record of its sampler: fit it again for this graph");
  }
  for (const std::string& w : wanted) {
    const Plot plot = std::find_if(known.begin(), known.end(), [&](const auto& k) { return k.first == w; })->second;
    if (!(w == "sigsqs" && fitted.classification())) {
      add_figure(parts, [&](bart_figure** out) { return plot(model, out); });
    }
  }
  if (parts.empty()) {
    throw Fail(198, "a classification has no sigma^2 to plot");
  }
}

void data_figures(const Fitted& fitted, const std::string& kind, const Options& options, Figures& parts) {
  const bart_model* const model = fitted.model.get();
  const std::string against = options.word("against", "fitted"), intervals = options.word("intervals", "none");
  if (against != "fitted" && against != "response") {
    throw Fail(198, "option against() takes fitted or response");
  }
  if (!contains({"none", "credible", "prediction"}, intervals)) {
    throw Fail(198, "option intervals() takes none, credible or prediction");
  }
  const double conf_level = kind == "yvsyhat" ? options.conf_level() : 0.95;
  const int threads = options.threads();
  const PlotData data = plot_data(fitted);
  const Table at(data.x, true);
  const int n = data.x.num_rows;
  Numbers y_hat(size(n));
  check(bart_predict(model, at.get(), threads, y_hat.data()));
  if (kind == "errors") {
    Numbers residuals;
    for (std::size_t i = 0; i < y_hat.size(); i++) {
      residuals.push_back(data.y[i] - y_hat[i]);
    }
    const bool by_fit = against == "fitted";
    add_figure(parts, [&](bart_figure** out) { return bart_plot_residuals_qq(residuals.data(), n, out); });
    add_figure(parts, [&](bart_figure** out) { return bart_plot_residuals_vs(by_fit ? y_hat.data() : data.y.data(), residuals.data(), n, by_fit ? 1 : 0, out); });
    return;
  }
  Numbers ends(size(n, 2));
  const int which = intervals == "none" ? 0 : intervals == "credible" ? 1 : 2;
  if (which > 0) {
    check(which == 1 ? bart_credible_intervals(model, at.get(), conf_level, threads, ends.data())
                     : bart_prediction_intervals(model, at.get(), conf_level, 0, threads, ends.data()));
  }
  add_figure(parts, [&](bart_figure** out) {
    return bart_plot_y_vs_yhat(data.y.data(), y_hat.data(), which > 0 ? ends.data() : nullptr, which > 0 ? ends.data() + n : nullptr, n, which, conf_level,
                               options.has("outofsample") ? 0 : 1, out);
  });
}

Drawing& pending() {
  static auto* const drawing = new Drawing;
  return *drawing;
}

// bartmachine_graph kind [if] [in] [, options]: computes the figure. The ado file then empties the dataset (under preserve) and runs graph_data, which fills it
// with the numbers of the figure; graph_command <i> gives the commands that draw it.
void graph() {
  Session& s = session();
  Fitted& fitted = current();
  const std::string kind = lowercase(s.get("kind"));
  const Options options = read_options({{"name", "word"}, {"threads", "int"}, {"level", "real"}, {"intervals", "word"}, {"against", "word"}, {"sigma", "flag"},
                                        {"plots", "words"}, {"numplot", "int"}, {"outofsample", "flag"}}, false);
  if (split_words(kind).size() != 1) {
    throw Fail(198, "give one kind of graph: " + join(GRAPH_KINDS));
  }
  if (!contains(GRAPH_KINDS, kind)) {
    throw Fail(198, "there is no graph " + kind + ": they are " + join(GRAPH_KINDS));
  }
  const std::map<std::string, Texts> allowed = {{"convergence", {"plots"}}, {"errors", {"against"}}, {"yvsyhat", {"intervals", "level", "outofsample"}},
                                                {"sigsq", {"level", "sigma"}}, {"importance", {"numplot"}}, {"interactions", {"numplot"}}, {"select", {"numplot"}}};
  for (const Json::Member& m : options.mine.members()) {
    if (m.first != "name" && m.first != "threads" && (allowed.count(kind) == 0 || !contains(allowed.at(kind), m.first))) {
      throw Fail(198, "option " + m.first + " is not allowed with the graph " + kind);
    }
  }
  const std::map<std::string, std::string> for_regressions = {
      {"errors", "the check of the errors"}, {"yvsyhat", "the plot of y against its fit"}, {"sigsq", "the histogram of sigma^2"}};
  if (fitted.classification() && for_regressions.count(kind) > 0) {
    throw Fail(198, for_regressions.at(kind) + " is for regression models");
  }
  Figures parts;
  if (kind == "convergence") {
    convergence_figures(fitted, options, parts);
  } else if (kind == "errors" || kind == "yvsyhat") {
    data_figures(fitted, kind, options, parts);
  } else if (kind == "sigsq") {
    const double conf_level = options.conf_level();
    add_figure(parts, [&](bart_figure** out) { return bart_plot_sigsq_histogram(fitted.model.get(), conf_level, options.has("sigma") ? 1 : 0, out); });
  } else {
    const std::map<std::string, std::string> commands = {{"pd", "bartmachine_pd"}, {"importance", "bartmachine_importance, replicates(#)"},
                                                         {"interactions", "bartmachine_interactions, replicates(#)"}, {"rmse", "bartmachine_rmse"},
                                                         {"permtest", "bartmachine_permtest"}, {"select", "bartmachine_select"}};
    const auto found = fitted.figures.find(kind);
    if (found == fitted.figures.end()) {
      throw Fail(198, "run " + commands.at(kind) + " first: this graph shows its last result");
    }
    parts.emplace_back(found->second(options.integer("numplot", -1)));
  }
  std::vector<Json> descriptions;
  for (const FigurePointer& part : parts) {
    descriptions.push_back(Json::parse(description_of(part.get())));
  }
  // the convergence plots are two side by side; opacity needs Stata 15
  pending() = draw(descriptions, options.word("name", "bartmachine"), kind == "convergence" ? 2 : 1, s.stata_version() >= 15);
  s.set("num_commands", static_cast<double>(pending().commands.size()));
}

void graph_data() {
  if (pending().names.empty()) {
    throw Fail(198, "there is no graph to draw (a bug: please report it)");
  }
  NewVariables& v = session().variables;
  v.names = std::move(pending().names);
  v.columns = std::move(pending().columns);
  v.num_obs = static_cast<int>(v.columns.at(0).size());
  v.rows.resize(size(v.num_obs));
  std::iota(v.rows.begin(), v.rows.end(), 0);
  pending().names.clear();
  pending().columns.clear();
}

// ---- Errors, the summary, the check of the installation

// bartmachine_errors depvar prediction [if] [in] [, classification positive(#) probrule(#)]: the errors of predictions, as R computes them
void errors() {
  Session& s = session();
  const Options options = read_options({{"classification", "flag"}, {"positive", "real"}, {"probrule", "real"}}, false);
  const Texts names = s.words("varlist");
  if (names.size() != 2) {
    throw Fail(198, "give two variables: the outcome and its prediction (or, with classification, the probability)");
  }
  const bool classification = options.has("classification");
  if (!classification && (options.has("positive") || options.has("probrule"))) {
    throw Fail(198, "positive() and probrule() are for classification");
  }
  const double rule = options.number("probrule", 0.5);
  if (!(rule >= 0 && rule <= 1)) {
    throw Fail(198, "probrule() must be between 0 and 1");
  }
  need_all(names, {}, {});
  const std::vector<int> rows = estimation_rows();
  const Numbers all_y = numeric(names[0], rows), all_predictions = numeric(names[1], rows);
  Numbers y, prediction;
  for (std::size_t i = 0; i < all_y.size(); i++) {
    if (!std::isnan(all_y[i]) && !std::isnan(all_predictions[i])) {
      y.push_back(all_y[i]);
      prediction.push_back(all_predictions[i]);
    }
  }
  if (y.empty()) {
    throw Fail(2000, "no observations");
  }
  const int n = static_cast<int>(y.size());
  double e[4];
  s.set("n", static_cast<double>(n));
  s.set("classification", classification ? 1.0 : 0.0);
  if (!classification) {
    check(bart_regression_errors(y.data(), prediction.data(), n, e));
    s.set("L1_err", e[0]);
    s.set("L2_err", e[1]);
    s.set("rmse", e[2]);
    s.set("PseudoRsq", e[3]);
    say(format("Errors of %s for %s (%d observations), as R's:", names[1].c_str(), names[0].c_str(), n));
    say(format("  L1_err = %.7g   L2_err = %.7g   rmse = %.7g   PseudoRsq = %.7g", e[0], e[1], e[2], e[3]));
    return;
  }
  // the class of the probabilities (R's first level) is 1, the others 0; it is predicted where its probability is above probrule (prob_rule_class)
  const double positive = options.number("positive", 1);
  for (double& v : y) {
    v = v == positive ? 1 : 0;
  }
  int32_t counts[4];
  check(bart_classification_errors(y.data(), prediction.data(), n, rule, counts, e));
  const Numbers c(counts, counts + 4);
  s.add_matrix("m_counts", {{c[0], c[1]}, {c[2], c[3]}}, {"positive", "other"}, {"positive", "other"});
  s.set("misclassification_error", e[0]);
  s.set("brier_score", e[1]);
  s.set("log_loss", e[2]);
  say(format("Errors of the probabilities %s of %s == %s (%d observations), as R's:", names[1].c_str(), names[0].c_str(), shortest(positive).c_str(), n));
  say("  actual by predicted (that class first): " + shortest(c[0]) + " " + shortest(c[1]) + " / " + shortest(c[2]) + " " + shortest(c[3]));
  say(format("  misclassification_error = %.7g   brier_score = %.7g   log_loss = %.7g", e[0], e[1], e[2]));
}

// After a fit, bartmachine_use and on replay (bartmachine [, probrule(#)]): R's summary() (print()) of the model, line for line, from the engine. probrule() is
// for a classification of two classes.
void summary() {
  const Fitted& fitted = current(true);
  const std::string& given = session().get("probrule");
  const double rule = given.empty() ? 0.5 : number_option("probrule", given);
  if (!(rule >= 0 && rule <= 1)) {
    throw Fail(198, "probrule() must be between 0 and 1");
  }
  Texts labels = fitted.labels;
  if (labels.empty() && !fitted.classes.empty()) {
    labels = {shortest(fitted.classes[1]), shortest(fitted.classes[0])};
  }
  const std::string text = text_of([&](char* buffer, std::size_t* bytes) {
    return fitted.multiclass != nullptr ? bart_multiclass_summary(fitted.multiclass.get(), buffer, bytes)
           : fitted.wrapper != nullptr  ? bart_wrapper_summary_text(fitted.wrapper.get(), buffer, bytes)
                                        : bart_summary(fitted.model.get(), labels.empty() ? nullptr : labels[0].c_str(), labels.empty() ? nullptr : labels[1].c_str(),
                                                       rule, buffer, bytes);
  });
  say();
  say_lines(text);
}

// bartmachine, setup: that the engine of the plugin works, by a tiny fit
void setup() {
  Session& s = session();
  s.set("setup_version", BARTMACHINE_STATA_VERSION);
  s.set("setup_engine", bart_version());
  Predictors x;
  x.names = {"x"};
  x.is_factor = {0};
  x.numbers.resize(1);
  x.factors.resize(1);
  x.num_rows = 20;
  Numbers y;
  for (int i = 0; i < x.num_rows; i++) {
    x.numbers[0].push_back(i / 19.0);
    y.push_back(2 * i / 19.0);
  }
  const Json small = Json::parse("{\"num_trees\": 5, \"num_burn_in\": 10, \"num_samples\": 10, \"num_chains\": 1, \"seed\": 1}");
  const Table table(x, false);
  const EngineOptions engine(small, x.names, false);
  bart_model* out = nullptr;
  check(bart_fit(table.get(), y.data(), engine.get(), 1, nullptr, nullptr, &out));
  const ModelPointer model(out);
  check(bart_predict(model.get(), table.get(), 1, y.data()));
}

// For the tests, which drive the plugin without Stata (tests/host.py): the names of what there is, and the drawing of a figure that is given in options() as JSON
extern const std::map<std::string, std::function<void()>> COMMANDS;

void describe() {
  Json out = Json::object(), engine = Json::object();
  for (const auto& option : ENGINE_OPTIONS) {
    engine.set(option.first, Json::array_of(Texts{option.second.name, option.second.kind}));
  }
  Texts commands, common, names;
  for (const auto& command : COMMANDS) {
    commands.push_back(command.first);
  }
  for (const auto& option : COMMON) {
    common.push_back(option.first);
  }
  for (const auto& model : models()) {
    names.push_back(model.first);
  }
  out.set("version", Json(BARTMACHINE_STATA_VERSION));
  out.set("engine_options", engine);
  out.set("common_options", Json::array_of(common));
  out.set("commands", Json::array_of(commands));
  out.set("graph_kinds", Json::array_of(GRAPH_KINDS));
  out.set("models", Json::array_of(names));
  session().set("description", out.dump());
}

void draw_figure() {
  const Json given = Json::parse(session().get("options"));
  pending() = draw(given["parts"].items(), given["name"].text(), static_cast<int>(given["columns"].number()), session().stata_version() >= 15);
  session().set("num_commands", static_cast<double>(pending().commands.size()));
}

const std::map<std::string, std::function<void()>> COMMANDS = {
    {"fit", fit}, {"predict", predict}, {"importance", importance}, {"interactions", interactions}, {"select", select}, {"permtest", permtest}, {"cv", cv},
    {"fit_cv", fit_cv}, {"select_cv", select_cv}, {"leaves", leaves}, {"dummify", dummify}, {"rmse", rmse}, {"pd", pd}, {"save", save}, {"use", use}, {"draws", draws}, {"drop", drop}, {"graph", graph}, {"graph_data", graph_data},
    {"causal", [] { wrapper_fit("causal"); }}, {"survival", [] { wrapper_fit("survival"); }}, {"competing_risks", [] { wrapper_fit("competing_risks"); }},
    {"hurdle", [] { wrapper_fit("hurdle"); }}, {"errors", errors}, {"summary", summary}, {"setup", setup}, {"linearity", linearity}, {"convergence", convergence},
    {"nodes", nodes}, {"weights", weights}, {"describe", describe}, {"draw", draw_figure}};

}  // namespace

std::string graph_command(std::size_t number) { return pending().commands.at(number - 1); }

void run_command(Session& s) {
  const auto found = COMMANDS.find(s.command);
  if (found == COMMANDS.end()) {
    throw Fail(198, "the plugin does not know the command " + s.command + ": the files of bartmachine are of different versions; install it again and restart Stata");
  }
  // Break ends every call of the engine, also the predictions, which report no progress
  struct Interruptible {
    Interruptible() { bart_set_interrupt([](void*) { return break_pressed() ? 1 : 0; }, nullptr); }
    ~Interruptible() { bart_set_interrupt(nullptr, nullptr); }
  } interruptible;
  found->second();
}
