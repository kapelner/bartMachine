// What the ado files do, on the engine. Every function here is a command (COMMANDS, at the end): it reads the local macros of its ado file from the session,
// asks for its data, computes with the engine, and gives back macros, matrices and new variables (host.hpp). The package computes no statistics itself but
// the standard deviations of investigate_var_importance and the quantiles at which pd_plot evaluates a variable, which are those of R's pd_plot().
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
    {"num_trees", {"num_trees", "int"}},
    {"num_burn_in", {"num_burn_in", "int"}},
    {"num_samples", {"num_samples", "int"}},
    {"alpha", {"alpha", "real"}},
    {"beta", {"beta", "real"}},
    {"k", {"k", "real"}},
    {"q", {"q", "real"}},
    {"nu", {"nu", "real"}},
    {"mh_prob_steps", {"mh_prob_steps", "reals"}},
    {"num_chains", {"num_chains", "int"}},
    {"thin", {"thin", "int"}},
    {"num_cuts", {"num_cuts", "int"}},
    {"dispersed_starts", {"dispersed_starts", "flag"}},
    {"change_any_node", {"change_any_node", "flag"}},
    {"sample_k", {"sample_k", "flag"}},
    {"sparse", {"sparse", "flag"}},
    {"num_warm_start", {"num_warm_start", "int"}},
    {"factor_orders", {"factor_orders", "int"}},
    {"use_missing_data", {"use_missing_data", "flag"}},
    {"missing_indicators", {"missing_indicators", "flag"}},
    {"s_sq_y", {"s_sq_y", "word"}},
    {"sig_sq_est", {"sig_sq_est", "real"}},
    {"seed", {"seed", "int"}},
    {"cov_prior_vec", {"cov_prior_vec", "reals"}},
    {"interaction_constraints", {"interaction_constraints", "groups"}},
    {"keep_leaf_y_avg", {"keep_leaf_y_avg", "flag"}},
    {"response_transform", {"response_transform", "word"}},
    {"quantile", {"quantile", "real"}},
    {"nonparametric_errors", {"nonparametric_errors", "flag"}},
    {"error_prior", {"error_prior", "parts"}},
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
  if (kind == "parts") {  // error_prior(nu(3) q(0.9)): numbers by name
    Json out = Json::object();
    for (const GivenOption& part : split_options(given.value)) {
      if (!part.has_value) {
        throw Fail(198, "option " + name + "() takes parts with their values, such as nu(3) q(0.9)");
      }
      if (out.has(part.name)) {
        throw Fail(198, "option " + name + "(): " + part.name + " given twice");
      }
      out.set(part.name, Json(number_option(part.name, part.value)));
    }
    return out;
  }
  // groups: interaction_constraints(x1 x2, x3 group), the groups of variables that may interact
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
  bool of_log() const { return engine.has("response_transform") && engine["response_transform"].text() == "log"; }  // the model is one of log(y)
  bool nonparametric_errors() const { return engine["nonparametric_errors"].truth(); }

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

// A number that differs for other predictors, or the same in another order (FNV-1a); never 0
std::uint64_t mark_of(const Predictors& x) {
  std::uint64_t mark = 14695981039346656037U;
  const auto add = [&mark](const void* bytes, std::size_t count) {
    for (std::size_t i = 0; i < count; i++) {
      mark = (mark ^ static_cast<const unsigned char*>(bytes)[i]) * 1099511628211U;
    }
  };
  for (std::size_t j = 0; j < x.names.size(); j++) {
    add(x.names[j].c_str(), x.names[j].size() + 1);
    for (const double v : x.numbers[j]) {
      const double one = std::isnan(v) ? NONE : v;  // every missing value is the same
      add(&one, sizeof one);
    }
    for (const std::string& level : x.factors[j].levels) {
      add(level.c_str(), level.size() + 1);
    }
    add(x.factors[j].codes.data(), x.factors[j].codes.size() * sizeof(int32_t));
  }
  return mark == 0 ? 1 : mark;
}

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
    throw Fail(301, "last estimates not found: fit a model with bart_machine, or load one with bart_machine_load");
  }
  const auto found = models().find(name);
  if (found == models().end()) {
    throw Fail(301, "the model " + name + " is not in memory: models are lost by bartmachine_drop and when Stata exits. Fit it again, or load it with bart_machine_load");
  }
  Fitted& fitted = *found->second;
  if (!any_kind && fitted.model == nullptr) {
    throw Fail(198, "the model is a " + fitted.kind() + " model: this command is for the regressions and classifications of bart_machine");
  }
  return fitted;
}

Fitted& current(bool any_kind = false) { return model_named(session().get("model"), any_kind); }  // that of e(model_name)

// The current model if it is a regression or classification, also one of the logarithm or of a quantile of the response without a linear part, random intercepts or
// censoring, which cross-validation can fit again, and a heteroskedastic one
Fitted& current_or_log() {
  Fitted& fitted = current(true);
  const bart_extended* const m = fitted.extended.get();
  return (fitted.of_log() || !std::isnan(fitted.quantile()) || fitted.heteroskedastic()) && bart_extended_num_linear_covariates(m) == 0 && bart_extended_random_intercepts(m) == nullptr &&
                 bart_extended_is_censored(m) == 0
             ? fitted
             : current();
}

// The current model if it has trees of one kind: a regression or classification, also with a linear part, random intercepts, ...
Fitted& current_trees() {
  Fitted& fitted = current(true);
  return fitted.trees() != nullptr ? fitted : current();
}

// The current model if it is of three or more classes, or a regression or classification without additions
Fitted& current_or_classes() {
  Fitted& fitted = current(true);
  return fitted.multiclass != nullptr ? fitted : current();
}

// The current model if it is ordinal, or a regression or classification without additions
Fitted& current_or_ordinal() {
  Fitted& fitted = current(true);
  return fitted.ordinal() ? fitted : current();
}

// Models that are built in the background, by the names that they will have: option nowait of the commands that build a model. The engine's thread, which has a copy of the
// data, never calls Stata; what a plugin does, it does during a command
struct Building {
  BuildPointer build;
  std::shared_ptr<Fitted> fitted;  // what is known of it before there is a model
  Options options;
  std::string command;  // the ado file that began it, which posts its results
  bool by_cv = false;
  bool complete = false;  // whether fitted has the model
};

std::map<std::string, Building>& builds() {
  static auto* const all = new std::map<std::string, Building>;  // never destroyed, as models()
  return *all;
}

// The model takes the place of one of its name, and of a build
void keep_model(const std::string& name, const std::shared_ptr<Fitted>& fitted) {
  builds().erase(name);
  models()[name] = fitted;
}

// Starts a build: start(&out) is a function of the engine that ends in _start
template <class F>
BuildPointer started(F start) {
  bart_build* out = nullptr;
  check(start(&out));
  return BuildPointer(out);
}

// Of the option nowait: the model of that name is being built
void keep_build(const std::string& name, BuildPointer build, const std::shared_ptr<Fitted>& fitted, const Options& options) {
  Session& s = session();
  Building b;
  b.build = std::move(build);
  b.fitted = fitted;
  b.options = options;
  b.by_cv = s.command == "fit_cv";
  b.command = s.command == "fit" ? "bart_machine" : b.by_cv ? "bart_machine_cv" : "bart_machine_" + s.command;
  builds()[name] = std::move(b);
  s.set("building", 1.0);
  say("The model " + name + " is being built in the background: bart_machine_progress tells how far it is, bart_machine_stop ends it");
  say("early, and bart_machine_wait waits for it and makes it the current model.");
}

// generate() and genfolds() make variables of results, which there are only when the data may be others
void refuse_variables_with_nowait(const Options& options, const std::string& name, const std::string& advice) {
  if (options.has("nowait") && options.has(name)) {
    throw Fail(198, "options nowait and " + name + "() do not go together, as the data may be others when the model is built: " + advice);
  }
}

void say_background_cv(const Options& options) {
  if (options.has("verbose")) {
    say("bartMachine cross-validates in the background...");
  }
}

void refuse_to_refit(const Fitted& fitted) {
  if (fitted.ordinal()) {
    return;
  }
  if (fitted.model == nullptr) {
    throw Fail(198, "the model is a " + fitted.kind() + " model: fitting models again is for the regressions, classifications and ordinal models of bart_machine");
  }
}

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

// The option summarize_posterior_via(mean|median|mode): BART_SUMMARIZE_VIA_...
int32_t summary_of(const Options& options) {
  const Texts known = {"mean", "median", "mode"};
  const std::string given = options.word("summarize_posterior_via", "mean");
  const auto found = std::find(known.begin(), known.end(), given);
  if (found == known.end()) {
    throw Fail(198, "summarize_posterior_via() must be mean, median or mode");
  }
  return static_cast<int32_t>(found - known.begin());
}

// R's warning about means of a model of the logarithm of the response that a few extreme draws rule, if the results have any: always, not only with verbose, as in R, since such a
// mean can be wrong by many orders of magnitude
void say_unreliable_means(const Results& r, std::size_t rows) {
  if (bart_results_index(r.get(), "unreliable_means") < 0) {
    return;
  }
  const Numbers counts = r["unreliable_means"];
  say_text([&](char* buffer, std::size_t* bytes) {
    return bart_unreliable_means_warning(static_cast<int32_t>(*std::max_element(counts.begin(), counts.end())), static_cast<int32_t>(rows), buffer, bytes);
  });
}

// The warning of a fit, always: covariates that have the name of a column that the model adds have another in the trees
void say_fit_warning(const Fitted& fitted) {
  if (fitted.wrapper != nullptr) {
    say_text([&](char* buffer, std::size_t* bytes) { return bart_wrapper_fit_warning(fitted.wrapper.get(), buffer, bytes); });
  } else if (fitted.bcf != nullptr) {
    say_text([&](char* buffer, std::size_t* bytes) { return bart_bcf_fit_warning(fitted.bcf.get(), buffer, bytes); });
  }
}

// R's messages before the sampler starts. The level whose probability is predicted is named by its value label, if it has one.
void say_fit_messages(const Table& table, const EngineOptions& engine, const std::string& target) {
  const int32_t whole = engine.get()->response_transform == BART_TRANSFORM_NONE && session().get("integer") == "1" ? 1 : 0;  // the storage type of the response
  say_text([&](char* buffer, std::size_t* bytes) {
    return bart_fit_messages(table.get(), engine.get(), target.empty() ? nullptr : target.c_str(), whole, buffer, bytes);
  });
}

// The option print_tree_illustrations: the trees of a model that was just built, a PNG file per posterior sample in Stata's working directory
void illustrate(const Options& options, const bart_model* trees) {
  if (!options.has("print_tree_illustrations")) {
    return;
  }
  if (options.has("verbose")) {
    say_text([&](char* buffer, std::size_t* bytes) { return bart_tree_illustrations_message(trees, buffer, bytes); });
  }
  check(bart_print_tree_illustrations(trees, nullptr, nullptr, nullptr));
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

// What bart_machine and bart_machine_load post to e()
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
    const char* const methods[] = {"sequential", "probit_independent", "probit", "logit"};
    s.set("num_classes", static_cast<double>(classes.size()));
    s.set("method", methods[bart_multiclass_method(m)]);
    s.set("classes", join(classes));
    s.add_matrix("m_inclusion", {{NONE}}, {"proportion"}, {"none"});  // a multiclass model has no single inclusion proportions
    return;
  }
  const bart_model* const m = fitted.trees();
  const bool classification = fitted.classification() || fitted.ordinal();
  double convergence[3];
  check(bart_convergence(m, convergence));
  Texts classes;  // of an ordinal model: from the lowest
  for (int k = 0; fitted.ordinal() && k < bart_extended_num_labels(fitted.extended.get()); k++) {
    classes.push_back(class_text(bart_extended_label(fitted.extended.get(), k)));
  }
  s.set("num_classes", fitted.ordinal() ? static_cast<double>(classes.size()) : classification ? 2 : NONE);
  s.set("method", fitted.extended != nullptr ? fitted.kind() : "");
  s.set("classes", join(classes));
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
  double sigsq = NONE;  // also of a heteroskedastic model, where it is a constant that says nothing of the noise
  if (!classification && !(fitted.extended != nullptr && bart_extended_is_heteroskedastic(fitted.extended.get()))) {
    Numbers draws(size(bart_num_samples(m)));
    check(bart_sigsqs(m, draws.data()));
    sigsq = average_columns(draws, bart_num_samples(m), 1)[0];
  }
  s.set("sigsq_mean", sigsq);
  s.add_matrix("m_inclusion", {inclusion_proportions(m)}, {"proportion"}, features);
}

// The names of the two classes of a classification, that whose probability is predicted first: the value labels of the response, else its values
Texts names_of_two(const Fitted& fitted) {
  return !fitted.labels.empty() ? fitted.labels : fitted.classes.empty() ? Texts() : Texts{shortest(fitted.classes[1]), shortest(fitted.classes[0])};
}

// The engine writes them into the file of the model, from which every language has them. An error if the model has others, or these in the other order.
void give_labels(const Fitted& fitted) {
  const Texts names = names_of_two(fitted);
  if (fitted.model != nullptr && !names.empty()) {
    const char* const pointers[] = {names[0].c_str(), names[1].c_str()};
    check(bart_set_labels(fitted.model.get(), pointers));
  }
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

// The folds of folds_vec(), 1, 2, ..., or none; num_folds: k_folds(), else as many as folds_vec() has, else 5
struct Folds {
  std::vector<int32_t> of_rows;
  int count = 5;
  const int32_t* data() const { return of_rows.empty() ? nullptr : of_rows.data(); }
};

Folds folds_of(const Options& options, const std::vector<int>& rows) {
  Folds out;
  const std::string foldvar = options.word("folds_vec", "");
  if (!foldvar.empty()) {
    for (const double v : numeric(foldvar, rows)) {
      if (!(v >= 1 && v <= 1e6) || v != std::floor(v)) {
        throw Fail(198, "folds_vec(): " + foldvar + " must hold the fold of every observation, 1, 2, ...");
      }
      out.of_rows.push_back(static_cast<int32_t>(v));
    }
    out.count = out.of_rows.empty() ? 0 : *std::max_element(out.of_rows.begin(), out.of_rows.end());
  }
  out.count = options.integer("k_folds", out.count);
  return out;
}

// loss_function(): what the choice among settings minimizes, by the engine's numbers. A regression without it: the engine's default, the RMSE unless heteroskedastic
// models are compared with others
int32_t loss_of(const Options& options, bool classification, bool ordinal = false) {
  if (ordinal) {
    const std::string loss = options.word("loss_function", "rps");
    const Texts known = {"brier", "log", "misclassification", "rps"};  // in the order of the engine's numbers
    if (!contains(known, loss)) {
      throw Fail(198, "loss_function() must be rps, brier, log or misclassification for an ordinal response");
    }
    return static_cast<int32_t>(std::find(known.begin(), known.end(), loss) - known.begin());
  }
  const std::string loss = options.word("loss_function", classification ? "brier" : "rmse");
  const Texts known = classification ? Texts{"brier", "log", "misclassification"} : Texts{"rmse", "log_density"};  // in the order of the engine's numbers
  if (!contains(known, loss)) {
    throw Fail(198, "loss_function() must be brier, log or misclassification for a classification, and rmse or log_density for a regression");
  }
  if (!classification) {
    return !options.has("loss_function") ? BART_LOSS_BRIER : loss == "rmse" ? BART_LOSS_RMSE : BART_LOSS_LOG_DENSITY;
  }
  return static_cast<int32_t>(std::find(known.begin(), known.end(), loss) - known.begin());
}

// The options of R's bartMachineCV() besides those of the model; what is not given has the engine's default
class CvOptions {
 public:
  CvOptions(const Options& options, Folds folds, bool classification, bool ordinal = false) : folds_(std::move(folds)) {
    bart_cv_options_default(&o_, sizeof o_);
    const auto whole = [&](const char* name) {
      const Numbers given = options.mine[name].numbers();
      return std::vector<int32_t>(given.begin(), given.end());
    };
    trees_ = whole("num_trees_cvs");
    cuts_ = whole("num_cuts_cvs");
    drawn_ = whole("sample_k_cvs");
    sparse_ = whole("sparse_cvs");
    varying_ = whole("heteroskedastic_cvs");
    if (options.has("heteroskedastic")) {
      if (!varying_.empty()) {
        throw Fail(198, "give heteroskedastic_cvs() or heteroskedastic, not both");
      }
      varying_ = {1};
    }
    k_ = options.mine["k_cvs"].numbers();
    alpha_ = options.mine["alpha_cvs"].numbers();
    const Numbers pairs = options.mine["nu_q_cvs"].numbers();
    if (pairs.size() % 2 != 0) {
      throw Fail(198, "nu_q_cvs() takes pairs of nu and q");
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
    take(drawn_, o_.sample_k_cvs, o_.num_sample_k_cvs);
    take(sparse_, o_.sparse_cvs, o_.num_sparse_cvs);
    take(varying_, o_.heteroskedastic_cvs, o_.num_heteroskedastic_cvs);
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
    o_.search_budget = options.integer("search_budget", o_.search_budget);
    o_.loss = loss_of(options, classification, ordinal);
    o_.prob_rule = options.number("prob_rule_class", o_.prob_rule);
    o_.cv_chain_share = options.number("cv_chain_share", o_.cv_chain_share);
    o_.share_models = options.has("noshare_models") ? 0 : o_.share_models;
  }
  CvOptions(const CvOptions&) = delete;
  const bart_cv_options* get() const { return &o_; }
  bool heteroskedastic() const { return std::find(varying_.begin(), varying_.end(), 1) != varying_.end(); }  // whether some of the models tried are

 private:
  bart_cv_options o_;
  Folds folds_;
  std::vector<int32_t> trees_, cuts_, drawn_, sparse_, varying_;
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
      if (options.has("ordinal") && (option.first == "nu" || option.first == "q")) {
        continue;  // an ordinal model has neither
      }
      if (std::strcmp(option.second.kind, "flag") == 0) {  // sample_k or sparse, where both values were compared
        of_model.set(option.second.name, Json(v != 0));
        chosen.push_back((v != 0 ? "" : "no") + option.first);
        continue;
      }
      const double value = std::isnan(v) ? 0 : v;  // of num_cuts: the values of the data
      of_model.set(option.second.name, std::strcmp(option.second.kind, "int") == 0 ? Json(static_cast<int>(value)) : Json(value));
      chosen.push_back(option.first + "(" + shortest(value) + ")");
    }
  }
  const auto varying = std::find(names.begin(), names.end(), "heteroskedastic");  // there where both kinds were compared
  if (options.has("heteroskedastic") || (varying != names.end() && columns[static_cast<std::size_t>(varying - names.begin())][0] == 1)) {
    chosen.push_back("heteroskedastic");
    if (options.has("num_variance_trees")) {
      chosen.push_back("num_variance_trees(" + std::to_string(options.integer("num_variance_trees", 0)) + ")");
    }
    if (options.has("variance_prior_sd")) {
      chosen.push_back("variance_prior_sd(" + shortest(options.number("variance_prior_sd", 0)) + ")");
    }
  }
  s.set("best_options", join(chosen));
  s.set("best_loss", stats["oos_error"].at(0));
  s.set("num_settings", static_cast<double>(tried));
  folds_variable(options, stats, rows);
  say(format("Cross-validation: %d setting%s tried; the best, with an out-of-fold error of %.7g: %s", static_cast<int>(tried), tried != 1 ? "s" : "",
             stats["oos_error"].at(0), join(chosen).c_str()));
}

// The classes of a response of three or more values, in the order of their codes
struct ResponseClasses {
  Texts labels;
  std::map<double, int32_t> code;
  std::map<std::string, double> values;  // by label, if the response has value labels
  std::vector<int32_t> codes;            // of the observations

  std::vector<const char*> pointers() const {
    std::vector<const char*> out;
    for (const std::string& label : labels) {
      out.push_back(label.c_str());
    }
    return out;
  }
};

ResponseClasses response_classes(const std::string& depvar, const std::vector<int>& rows, const Numbers& y) {
  ResponseClasses out;
  // with value labels on every value the classes are the labels, sorted by their bytes, as R's factor levels are; else the numbers
  const std::map<double, std::string> texts = value_texts(depvar, rows, y);
  Numbers values = y;
  std::sort(values.begin(), values.end());
  values.erase(std::unique(values.begin(), values.end()), values.end());
  if (!texts.empty()) {
    std::sort(values.begin(), values.end(), [&](double a, double b) { return texts.at(a) < texts.at(b); });
  }
  for (const double v : values) {
    // without value labels the texts in the file are those of real numbers ("1.0"), as from Python
    const std::string number = shortest(v);
    out.labels.push_back(!texts.empty() ? texts.at(v) : number.find_first_of(".e") == std::string::npos ? number + ".0" : number);
    if (!texts.empty()) {
      out.values[out.labels.back()] = v;
    }
    const auto next = static_cast<int32_t>(out.code.size());
    out.code[v] = next;
  }
  for (const double v : y) {
    out.codes.push_back(out.code.at(v));
  }
  return out;
}

void fit_multiclass(const Options& options, bool by_cv, const std::string& name, const Predictors& x, const Numbers& y, const std::vector<int>& rows) {
  if (options.has("print_tree_illustrations")) {
    throw Fail(198, "option print_tree_illustrations is not available for responses of three or more classes");
  }
  Session& s = session();
  const std::string depvar = s.get("depvar");
  auto fitted = std::make_shared<Fitted>();
  const ResponseClasses classes = response_classes(depvar, rows, y);
  fitted->values = classes.values;
  const auto code_of = [&](double v, const char* option) {
    if (classes.code.count(v) == 0) {
      throw Fail(198, std::string("option ") + option + "(): " + shortest(v) + " is not a class of the response");
    }
    return classes.code.at(v);
  };
  bart_multiclass_options m;
  bart_multiclass_options_default(&m, sizeof m);
  if (options.has("multiclass_method")) {
    const Texts methods = {"sequential", "probit_independent", "probit", "logit"};
    const auto found = std::find(methods.begin(), methods.end(), options.mine["multiclass_method"].text());
    if (found == methods.end()) {
      throw Fail(198, "option multiclass_method() must be one of " + join(methods, ", "));
    }
    m.method = static_cast<int32_t>(found - methods.begin());
  }
  std::vector<int32_t> order;
  for (const double v : options.mine["class_order"].numbers()) {
    order.push_back(code_of(v, "class_order"));
  }
  if (!order.empty()) {
    m.class_order = order.data();
    m.num_class_order = static_cast<int32_t>(order.size());
  }
  if (options.has("reference_class")) {
    m.reference_class = code_of(options.mine["reference_class"].number(), "reference_class");
  }
  const std::vector<int32_t>& codes = classes.codes;
  const std::vector<const char*> label_pointers = classes.pointers();
  const Table table(x, false);
  const EngineOptions engine(options.engine, x.names, false);
  const auto num_classes = static_cast<int32_t>(classes.labels.size());
  const bool verbose = options.has("verbose");
  const auto say_start = [&] {
    if (verbose) {
      say_text([&](char* buffer, std::size_t* bytes) { return bart_multiclass_fit_messages(num_classes, &m, buffer, bytes); });
    }
  };
  fitted->options = options.engine;
  fitted->depvar = depvar;
  fitted->indepvars = s.words("indepvars");
  fitted->factorvars = s.words("factorvars");
  fitted->num_rows = x.num_rows;
  fitted->data_mark = mark_of(x);
  if (options.has("nowait")) {
    BuildPointer build;
    if (by_cv) {
      const CvOptions cv(options, folds_of(options, rows), true);
      say_background_cv(options);
      build = started([&](bart_build** to) {
        return bart_fit_multiclass_cv_start(table.get(), codes.data(), label_pointers.data(), num_classes, engine.get(), &m, cv.get(), options.threads(), to);
      });
    } else {
      say_start();
      build = started([&](bart_build** to) {
        return bart_fit_multiclass_start(table.get(), codes.data(), label_pointers.data(), num_classes, engine.get(), &m, options.threads(), to);
      });
    }
    keep_build(name, std::move(build), fitted, options);
    return;
  }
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
  keep_model(name, fitted);
  model_results(name, *fitted);
}

// ---- Models whose sampler does more than the trees: R's bartMachine() with linear_covariates, random_intercepts, censored or y_upper, heteroskedastic, or an
// ordered factor; those of the logarithm of the response, its response_transform = "log"; and those with nonparametric_errors

bool is_extended(const Options& options) {
  for (const char* part : {"linear_covariates", "random_intercepts", "censored", "y_upper", "heteroskedastic", "ordinal"}) {
    if (options.has(part)) {
      return true;
    }
  }
  for (const char* of_forest : {"num_variance_trees", "variance_prior_sd"}) {
    if (options.has(of_forest) && !options.has("heteroskedastic_cvs")) {
      throw Fail(198, std::string("option ") + of_forest + "() needs option heteroskedastic");
    }
  }
  if (options.has("ordinal_link")) {
    throw Fail(198, "option ordinal_link() needs option ordinal");
  }
  return options.of_log() || options.engine.has("quantile") || options.nonparametric_errors();
}

void check_extended(const Options& options, const Texts& indepvars) {
  Texts parts = options.mine["linear_covariates"].texts();
  if (options.has("random_intercepts")) {
    parts.push_back(options.word("random_intercepts", ""));
  }
  for (const std::string& v : parts) {
    if (!contains(indepvars, v)) {
      throw Fail(198, v + " is not a predictor: name the variables of linear_covariates() and random_intercepts() among the predictors too");
    }
  }
  if (options.has("censored") && options.has("y_upper")) {
    throw Fail(198, "only one of censored() and y_upper() is allowed");
  }
  if (options.has("ordinal") && options.has("classification")) {
    throw Fail(198, "only one of ordinal and classification is allowed");
  }
  for (const char* regression : {"censored", "y_upper", "heteroskedastic"}) {
    if (options.has(regression) && (options.has("ordinal") || options.has("classification"))) {
      throw Fail(198, std::string("option ") + regression + " is for regressions");
    }
  }
  for (const char* other : {"multiclass_method", "class_order", "reference_class"}) {
    if (options.has(other)) {
      throw Fail(198, std::string("option ") + other + "() is not allowed with a model of this kind");
    }
  }
  for (const char* of_forest : {"num_variance_trees", "variance_prior_sd"}) {
    if (options.has(of_forest) && !options.has("heteroskedastic") && !options.has("heteroskedastic_cvs")) {
      throw Fail(198, std::string("option ") + of_forest + "() needs option heteroskedastic");
    }
  }
  if (options.has("ordinal_link") && !options.has("ordinal")) {
    throw Fail(198, "option ordinal_link() needs option ordinal");
  }
}

// The trees of the model as one of their own, for what is asked about trees
void take_trees(Fitted& fitted) {
  bart_model* trees = nullptr;
  check(bart_extended_trees(fitted.extended.get(), &trees));
  fitted.extended_trees.reset(trees);
}

std::vector<const char*> pointers(const Texts& texts) {
  std::vector<const char*> out;
  for (const std::string& t : texts) {
    out.push_back(t.c_str());
  }
  return out;
}

// An ordinal response as the engine takes it, with the additions of the model that was fitted to it
class OrdinalResponse {
 public:
  OrdinalResponse(const Fitted& fitted, const Numbers& y) : linear_(fitted.linear), group_(fitted.group) {
    if (fitted.ordinal_link < 0) {
      throw Fail(198, "the model was loaded from a file, which does not say its link: fit it again in this session");
    }
    std::vector<double> values;
    for (int k = 0; k < bart_extended_num_labels(fitted.extended.get()); k++) {  // from the lowest
      labels_.push_back(bart_extended_label(fitted.extended.get(), k));
      values.push_back(fitted.values.at(labels_.back()));
    }
    for (const double v : y) {
      const auto found = std::find(values.begin(), values.end(), v);
      if (found == values.end()) {
        throw Fail(198, "the response has the value " + shortest(v) + ", which the model does not know");
      }
      levels_.push_back(static_cast<int32_t>(found - values.begin()));
    }
    label_pointers_ = pointers(labels_);
    linear_pointers_ = pointers(linear_);
    bart_extended_options_default(&e_, sizeof e_);
    if (!linear_.empty()) {
      e_.linear_covariates = linear_pointers_.data();
      e_.num_linear_covariates = static_cast<int32_t>(linear_.size());
    }
    e_.random_intercepts = group_.empty() ? nullptr : group_.c_str();
    e_.ordinal_link = fitted.ordinal_link;
  }
  OrdinalResponse(const OrdinalResponse&) = delete;
  const int32_t* levels() const { return levels_.data(); }
  const char* const* labels() const { return label_pointers_.data(); }
  int32_t count() const { return static_cast<int32_t>(labels_.size()); }
  const bart_extended_options* e() const { return &e_; }

  // What the trees split on: linear covariates and the random intercepts are no features
  Texts features(const Table& table, const EngineOptions& engine) const {
    std::size_t bytes = 0;
    check(bart_ordinal_feature_names_of(table.get(), engine.get(), &e_, nullptr, &bytes));
    std::string all(bytes, 0);
    check(bart_ordinal_feature_names_of(table.get(), engine.get(), &e_, &all[0], &bytes));
    Texts out;
    for (std::size_t at = 0; at < bytes; at += out.back().size() + 1) {
      out.emplace_back(all.c_str() + at);
    }
    return out;
  }

 private:
  Texts linear_, labels_;
  std::string group_;
  std::vector<int32_t> levels_;
  std::vector<const char*> label_pointers_, linear_pointers_;
  bart_extended_options e_;
};

// Null for a model that is not ordinal
std::unique_ptr<OrdinalResponse> ordinal_response(const Fitted& fitted, const Numbers& y) {
  return fitted.ordinal() ? std::unique_ptr<OrdinalResponse>(new OrdinalResponse(fitted, y)) : nullptr;
}

void fit_extended(const Options& options, bool by_cv, const std::string& name, const Texts& factorvars, const Predictors& x, const Numbers& y, const std::vector<int>& rows) {
  Session& s = session();
  const std::string depvar = s.get("depvar");
  const bool classification = options.has("classification"), ordinal = options.has("ordinal");
  auto fitted = std::make_shared<Fitted>();
  bart_extended_options e;
  bart_extended_options_default(&e, sizeof e);
  const Texts linear = options.mine["linear_covariates"].texts();
  const std::vector<const char*> linear_pointers = pointers(linear);
  if (!linear.empty()) {
    e.linear_covariates = linear_pointers.data();
    e.num_linear_covariates = static_cast<int32_t>(linear.size());
  }
  const std::string group = options.word("random_intercepts", "");
  e.random_intercepts = group.empty() ? nullptr : group.c_str();
  Numbers upper;
  if (options.has("censored")) {  // right censored where it is not 0
    const Numbers flags = response(options.word("censored", ""), rows);
    for (std::size_t i = 0; i < y.size(); i++) {
      upper.push_back(flags[i] != 0 ? INFINITY : y[i]);
    }
  } else if (options.has("y_upper")) {  // missing: no upper end, as in Stata's intreg
    upper = numeric(options.word("y_upper", ""), rows);
    std::replace_if(upper.begin(), upper.end(), [](double v) { return std::isnan(v); }, INFINITY);
  }
  e.y_upper = upper.empty() ? nullptr : upper.data();
  e.heteroskedastic = options.has("heteroskedastic") ? 1 : 0;
  e.num_variance_trees = options.integer("num_variance_trees", e.num_variance_trees);
  e.variance_prior_sd = options.number("variance_prior_sd", e.variance_prior_sd);
  const std::string link = options.word("ordinal_link", "probit");
  if (link != "probit" && link != "cloglog") {
    throw Fail(198, "option ordinal_link() must be probit or cloglog");
  }
  e.ordinal_link = link == "cloglog" ? 1 : 0;
  const std::map<double, std::string> texts = classification || ordinal ? value_texts(depvar, rows, y) : std::map<double, std::string>();
  Texts labels;  // ordinal: from the lowest value; classification: that of the class whose probability is predicted first
  Numbers classes, engine_y = y;
  std::vector<int32_t> levels;
  if (classification) {
    const double positive = options.number("positive", NONE);
    engine_y = zero_one(y, options.has("positive") ? &positive : nullptr, classes);
    for (const double v : {classes[1], classes[0]}) {
      labels.push_back(texts.empty() ? shortest(v) : texts.at(v));
    }
  } else if (ordinal) {
    Numbers values = y;
    std::sort(values.begin(), values.end());
    values.erase(std::unique(values.begin(), values.end()), values.end());
    for (const double v : values) {
      labels.push_back(texts.empty() ? shortest(v) : texts.at(v));
      fitted->values[labels.back()] = v;
    }
    for (const double v : y) {
      levels.push_back(static_cast<int32_t>(std::lower_bound(values.begin(), values.end(), v) - values.begin()));
    }
  }
  const std::vector<const char*> label_pointers = pointers(labels);
  const Table table(x, false);
  const EngineOptions engine(options.engine, x.names, classification);
  Json used = options.engine;  // the options of the model
  std::unique_ptr<CvOptions> cv;  // of an ordinal response
  const auto say_cv = [&](const bart_results* stats) {
    if (options.has("verbose")) {
      say_text([&](char* buffer, std::size_t* bytes) { return bart_ordinal_cv_messages(engine.get(), &e, cv->get(), stats, buffer, bytes); });
    }
  };
  const auto say_fit = [&](const EngineOptions& of_model) {
    const int32_t whole = !classification && !options.of_log() && s.get("integer") == "1" ? 1 : 0;  // the storage type of the response
    if (options.has("verbose")) {
      say_text([&](char* buffer, std::size_t* bytes) {
        return bart_extended_fit_messages(table.get(), of_model.get(), &e, ordinal ? 1 : 0, classification ? labels[0].c_str() : nullptr, whole, buffer, bytes);
      });
    }
  };
  bart_extended* out = nullptr;
  BuildPointer build;  // with the option nowait
  if (by_cv) {
    cv.reset(new CvOptions(options, folds_of(options, rows), false, true));
  }
  if (by_cv && options.has("nowait")) {
    say_background_cv(options);
    build = started([&](bart_build** to) {
      return bart_fit_ordinal_cv_start(table.get(), levels.data(), label_pointers.data(), static_cast<int32_t>(labels.size()), engine.get(), &e, cv->get(), options.threads(), to);
    });
  } else if (by_cv) {
    say_cv(nullptr);
    bart_results* tried = nullptr;
    {
      Progress progress(options.log());
      check(bart_fit_ordinal_cv(table.get(), levels.data(), label_pointers.data(), static_cast<int32_t>(labels.size()), engine.get(), &e, cv->get(), options.threads(),
                                &Progress::report, &progress, &out, &tried));
    }
    fitted->extended.reset(out);
    const Results stats(tried);
    say_cv(stats.get());
    cv_results(options, stats, used, rows);
    say_fit(EngineOptions(used, x.names, false));
  } else if (options.has("nowait")) {
    say_fit(engine);
    build = started([&](bart_build** to) {
      return ordinal ? bart_fit_ordinal_start(table.get(), levels.data(), label_pointers.data(), static_cast<int32_t>(labels.size()), engine.get(), &e, options.threads(), to)
                     : bart_fit_extended_start(table.get(), engine_y.data(), labels.empty() ? nullptr : label_pointers.data(), engine.get(), &e, options.threads(), to);
    });
  } else {
    say_fit(engine);
    Progress progress(options.log());
    check(ordinal ? bart_fit_ordinal(table.get(), levels.data(), label_pointers.data(), static_cast<int32_t>(labels.size()), engine.get(), &e, options.threads(),
                                     &Progress::report, &progress, &out)
                  : bart_fit_extended(table.get(), engine_y.data(), labels.empty() ? nullptr : label_pointers.data(), engine.get(), &e, options.threads(),
                                      &Progress::report, &progress, &out));
    fitted->extended.reset(out);
  }
  if (ordinal) {
    fitted->linear = linear;
    fitted->group = group;
    fitted->ordinal_link = e.ordinal_link;
  }
  fitted->num_variance_trees = e.heteroskedastic != 0 ? e.num_variance_trees : -1;
  if (build == nullptr) {
    take_trees(*fitted);
    illustrate(options, fitted->extended_trees.get());
  }
  fitted->depvar = depvar;
  fitted->indepvars = s.words("indepvars");
  fitted->factorvars = factorvars;
  fitted->classes = classes;
  fitted->options = used;
  fitted->num_rows = x.num_rows;
  fitted->data_mark = mark_of(x);
  if (build != nullptr) {
    keep_build(name, std::move(build), fitted, options);
    return;
  }
  keep_model(name, fitted);
  model_results(name, *fitted);
}

// bart_machine depvar indepvars [if] [in] [, options] and, by_cv, bart_machine_cv, R's bartMachineCV(), which chooses settings by cross-validation
void fit_model(bool by_cv) {
  Session& s = session();
  const std::string depvar = s.get("depvar");
  const Texts indepvars = s.words("indepvars");
  Texts factorvars = s.words("factorvars");
  Kinds own = with({{"classification", "flag"}, {"positive", "real"}, {"name", "word"}, {"multiclass_method", "word"}, {"class_order", "reals"},
                    {"reference_class", "real"}, {"verbose", "flag"}, {"print_tree_illustrations", "flag"}, {"ordinal", "flag"}, {"ordinal_link", "word"}, {"linear_covariates", "words"},
                    {"random_intercepts", "word"}, {"nowait", "flag"}}, COMMON);
  if (by_cv) {
    own = with(own, {{"num_trees_cvs", "ints"}, {"k_cvs", "reals"}, {"nu_q_cvs", "reals"}, {"alpha_cvs", "reals"}, {"num_cuts_cvs", "ints"}, {"sample_k_cvs", "ints"}, {"sparse_cvs", "ints"},
                     {"heteroskedastic_cvs", "ints"}, {"heteroskedastic", "flag"}, {"num_variance_trees", "int"}, {"variance_prior_sd", "real"}, {"k_folds", "int"},
                     {"folds_vec", "word"}, {"genfolds", "word"}, {"loss_function", "word"}, {"prob_rule_class", "real"}, {"search", "word"}, {"search_budget", "int"},
                     {"cv_chain_share", "real"}, {"noshare_models", "flag"}});
  } else {
    own["censored"] = "word";
    own["y_upper"] = "word";
    own["heteroskedastic"] = "flag";
    own["num_variance_trees"] = "int";
    own["variance_prior_sd"] = "real";
  }
  const Options options = read_options(own);
  const std::string name = new_model_name(options);
  if (by_cv) {
    for (const auto& chosen : Kinds{{"num_trees", "num_trees() is chosen by the cross-validation: give its values in num_trees_cvs()"},
                                    {"k", "k() is chosen by the cross-validation: give its values in k_cvs()"},
                                    {"nu", "nu() is chosen by the cross-validation: give its values in nu_q_cvs()"},
                                    {"q", "q() is chosen by the cross-validation: give its values in nu_q_cvs()"}}) {
      if (options.engine.has(chosen.first)) {
        throw Fail(198, "option " + chosen.second);
      }
    }
    refuse_variables_with_nowait(options, "genfolds", "give the folds in folds_vec()");
    check_new_names(options.has("genfolds") ? Texts{options.word("genfolds", "")} : Texts());
  }
  if (indepvars.empty()) {
    throw Fail(102, "too few variables specified: bart_machine needs a response and at least one predictor");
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
        throw Fail(198, "option interaction_constraints(): " + v + " is not a predictor");
      }
    }
  }
  const int threads = options.threads();
  bool extended = is_extended(options);
  if (by_cv && extended && !options.has("ordinal")) {
    extended = false;  // response_transform(log) or heteroskedastic, which are cross-validated below, or nonparametric_errors, which the engine refuses there
  }
  if (by_cv && !extended && (options.has("linear_covariates") || options.has("random_intercepts"))) {
    throw Fail(198, "linear_covariates() and random_intercepts() need option ordinal here: the cross-validation of the other models with them is not possible, as in R");
  }
  if (extended) {
    check_extended(options, indepvars);
    const std::string group = options.word("random_intercepts", "");
    if (!group.empty() && !contains(factorvars, group)) {  // its levels are the groups, also of a variable of numbers
      factorvars.push_back(group);
    }
  }
  Texts labelled = factorvars;
  if (classification || options.has("ordinal")) {
    labelled.push_back(depvar);
  }
  need_all(indepvars, {depvar, options.word("folds_vec", ""), options.word("censored", ""), options.word("y_upper", "")}, labelled);
  const std::vector<int> rows = estimation_rows();
  const Predictors x = predictors(indepvars, factorvars, rows);
  const Numbers y = response(depvar, rows);
  if (y.empty()) {
    throw Fail(2000, "no observations");
  }
  refuse_missing(x, options.engine, "predictors",
                 "Give the option use_missing_data, with which the trees handle missing values, or leave those observations out with if");
  if (extended) {
    fit_extended(options, by_cv, name, factorvars, x, y, rows);
    return;
  }
  if (classification && !options.has("positive") && std::set<double>(y.begin(), y.end()).size() > 2) {
    fit_multiclass(options, by_cv, name, x, y, rows);
    return;
  }
  for (const char* only : {"multiclass_method", "class_order", "reference_class"}) {
    if (options.has(only)) {
      throw Fail(198, std::string("option ") + only + "() is for responses of three or more classes, with the option classification");
    }
  }
  Numbers classes;
  const double positive = options.number("positive", NONE);
  const Numbers engine_y = classification ? zero_one(y, options.has("positive") ? &positive : nullptr, classes) : y;
  const Table table(x, false);
  const EngineOptions engine(options.engine, x.names, classification);
  const std::map<double, std::string> texts = classification ? value_texts(depvar, rows, y) : std::map<double, std::string>();
  const std::string target = !classification ? "" : texts.empty() ? shortest(classes[1]) : texts.at(classes[1]);
  Json used = options.engine;  // the options of the model
  auto fitted = std::make_shared<Fitted>();
  BuildPointer build;  // with the option nowait
  if (by_cv) {
    const CvOptions cv(options, folds_of(options, rows), classification);
    const auto say_cv = [&](const bart_results* stats) {
      if (options.has("verbose")) {
        say_text([&](char* buffer, std::size_t* bytes) { return bart_cv_messages(engine.get(), cv.get(), stats, buffer, bytes); });
      }
    };
    bart_model* best = nullptr;
    bart_extended* best_extended = nullptr;  // instead, for the logarithm of the response, or if the chosen model is heteroskedastic
    bart_extended_options e;
    bart_extended_options_default(&e, sizeof e);
    e.num_variance_trees = options.integer("num_variance_trees", e.num_variance_trees);
    if (cv.heteroskedastic()) {
      e.variance_prior_sd = options.number("variance_prior_sd", e.variance_prior_sd);
    } else if (options.has("variance_prior_sd")) {
      throw Fail(198, "option variance_prior_sd() needs option heteroskedastic");
    }
    if (options.has("nowait")) {
      say_background_cv(options);
      build = started([&](bart_build** to) {
        return !classification && cv.heteroskedastic() ? bart_fit_regression_cv_start(table.get(), engine_y.data(), engine.get(), &e, cv.get(), threads, to)
               : options.of_log()                      ? bart_fit_extended_cv_start(table.get(), engine_y.data(), engine.get(), cv.get(), threads, to)
                                                       : bart_fit_cv_start(table.get(), engine_y.data(), engine.get(), cv.get(), threads, to);
      });
    } else {
      say_cv(nullptr);
      bart_results* tried = nullptr;
      {
        Progress progress(options.log());
        check(!classification && cv.heteroskedastic()
                  ? bart_fit_regression_cv(table.get(), engine_y.data(), engine.get(), &e, cv.get(), threads, &Progress::report, &progress, &best, &best_extended, &tried)
              : options.of_log() ? bart_fit_extended_cv(table.get(), engine_y.data(), engine.get(), cv.get(), threads, &Progress::report, &progress, &best_extended, &tried)
                                 : bart_fit_cv(table.get(), engine_y.data(), engine.get(), cv.get(), threads, &Progress::report, &progress, &best, &tried));
      }
      fitted->model.reset(best);
      fitted->extended.reset(best_extended);
      const Results stats(tried);
      if (best_extended != nullptr) {
        take_trees(*fitted);
        fitted->num_variance_trees = fitted->heteroskedastic() ? e.num_variance_trees : -1;
      }
      say_cv(stats.get());
      cv_results(options, stats, used, rows);
      if (options.has("verbose")) {
        say_fit_messages(table, EngineOptions(used, x.names, classification), target);
      }
    }
  } else {
    if (options.has("verbose")) {
      say_fit_messages(table, engine, target);
    }
    if (options.has("nowait")) {
      build = started([&](bart_build** to) { return bart_fit_start(table.get(), engine_y.data(), engine.get(), threads, to); });
    } else {
      Progress progress(options.log());
      bart_model* first = nullptr;
      check(bart_fit(table.get(), engine_y.data(), engine.get(), threads, &Progress::report, &progress, &first));
      fitted->model.reset(first);
    }
  }
  if (build == nullptr) {
    illustrate(options, fitted->trees());
  }
  fitted->depvar = depvar;
  fitted->indepvars = indepvars;
  fitted->factorvars = factorvars;
  fitted->classes = classes;
  fitted->options = used;
  fitted->num_rows = x.num_rows;
  fitted->data_mark = mark_of(x);
  if (!texts.empty()) {
    fitted->labels = {texts.at(classes[1]), texts.at(classes[0])};
  }
  if (build != nullptr) {
    keep_build(name, std::move(build), fitted, options);
    return;
  }
  give_labels(*fitted);
  keep_model(name, fitted);
  model_results(name, *fitted);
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
    throw Fail(198, "the model was loaded from a file without its response: give bart_machine_load the option depvar()");
  }
  if (fitted.classification() && fitted.classes.empty()) {
    throw Fail(198, "the file of the model does not say which values of the response its classes are: give bart_machine_load the option classes()");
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
  int chains = 0;
  if (fitted.multiclass != nullptr) {
    bart_results* diagnostics = nullptr;  // a loaded model has no record of its chains
    if (bart_multiclass_convergence_diagnostics(fitted.multiclass.get(), nullptr, 0, nullptr, 1.01, 0.1, 0.5, 1.96, 1, &diagnostics) == BART_OK) {
      chains = static_cast<int>(Results(diagnostics)["num_chains"].at(0));
    }
  } else if (fitted.extended != nullptr) {
    bart_results* values = nullptr;
    check(bart_extended_summary_values(fitted.extended.get(), &values));
    const double of_model = Results(values)["num_chains"].at(0);
    chains = std::isnan(of_model) ? 0 : static_cast<int>(of_model);
  } else {
    chains = bart_num_chains(fitted.trees());
  }
  if (!out.has("num_chains") && chains > 0) {
    out.set("num_chains", Json(chains));
  }
  if (fitted.of_log()) {  // which the options of a loaded model do not say
    out.set("response_transform", Json("log"));
  }
  if (!std::isnan(fitted.quantile())) {  // likewise
    out.set("quantile", Json(fitted.quantile()));
    out.set("k", Json(bart_extended_prior_k(fitted.extended.get())));
  }
  for (const Json::Member& m : given.engine.members()) {
    out.set(m.first, m.second);
  }
  return out;
}

// bart_machine_arr # [, threads(#) nolog]: R's bartMachineArr(fit, R = #), the model and # - 1 replicates of the same data and options, kept as name, name_2, ...,
// which predict, average() averages
void arr() {
  Session& s = session();
  const std::string name = s.get("model");
  const Fitted& fitted = current();
  const Options options = read_options(COMMON, false);
  const double given = number_option("#", s.get("names").empty() ? "10" : s.get("names"), true);  // 10: R's default
  if (!(given >= 1 && given <= 10000)) {
    throw Fail(198, "the number of models must be at least 1");
  }
  const int num_models = static_cast<int>(given);
  const Json refit = refit_options(fitted, options);
  const Training data = training_data(fitted, refit);
  if (data.x.num_rows != fitted.num_rows) {
    throw Fail(459, "the model was fitted to " + std::to_string(fitted.num_rows) + " observations, and there are " + std::to_string(data.x.num_rows));
  }
  std::vector<bart_model*> more(size(num_models - 1), nullptr);
  if (num_models > 1) {
    const Table table(data.x, false);
    const EngineOptions engine(refit, data.x.names, data.classification);
    Progress progress(options.log());
    check(bart_replicates(table.get(), data.y.data(), engine.get(), num_models - 1, options.threads(), &Progress::report, &progress, more.data()));
  }
  Texts names = {name};
  for (bart_model* const m : more) {
    auto next = std::make_shared<Fitted>();
    next->model.reset(m);
    next->depvar = fitted.depvar;
    next->indepvars = fitted.indepvars;
    next->factorvars = fitted.factorvars;
    next->classes = fitted.classes;
    next->labels = fitted.labels;
    next->options = fitted.options;
    next->num_rows = fitted.num_rows;
    next->data_mark = mark_of(data.x);
    give_labels(*next);
    names.push_back(name + "_" + std::to_string(names.size() + 1));
    models()[names.back()] = next;
  }
  s.set("arr", join(names));
  s.set("num_models", static_cast<double>(num_models));
  say("(an array of " + std::to_string(num_models) + " models, as R's bartMachineArr: " + join(names) + "; predict newvar, average(`r(arr)') averages them)");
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
    say(format("(%d missing value%s generated: predictors are missing and the model was fitted without use_missing_data)", skipped, skipped != 1 ? "s" : ""));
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

// Without use_missing_data the model cannot predict where a predictor is missing: those observations get missing values, as predict does in Stata. A causal forest imputes the
// predictors, or refuses them
NewData new_data(const Fitted& fitted) {
  need_all(fitted.indepvars, {}, fitted.factorvars);
  NewData out;
  out.rows = estimation_rows();
  out.x = predictors_of(fitted, out.rows);
  if (fitted.use_missing() || fitted.bcf != nullptr || !out.x.any_incomplete()) {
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

// The values of the response that the classes of a multiclass or ordinal model are, NaN where the model does not know them
Numbers values_of_classes(const Fitted& fitted, const Texts& classes) {
  Numbers out;
  for (const std::string& label : classes) {  // by its value label, else the number it is
    const auto found = fitted.values.find(label);
    out.push_back(found != fitted.values.end() ? found->second : is_number(label) ? std::strtod(label.c_str(), nullptr) : NONE);
  }
  return out;
}

// The class that outcome(#) names
int class_of_outcome(const Fitted& fitted, const Options& options) {
  if (!options.has("outcome")) {
    throw Fail(198, "option outcome(#) is required: the value of the response whose probability is meant");
  }
  const Numbers values = values_of_classes(fitted, class_labels(fitted.multiclass.get()));
  const auto found = std::find(values.begin(), values.end(), options.number("outcome", NONE));
  if (found == values.end()) {
    throw Fail(198, "outcome() must be a value of the response");
  }
  return static_cast<int>(found - values.begin());
}

Prediction predict_classes(const Fitted& fitted, const std::string& what, const Table& at, int n, const Options& options, int threads) {
  const bool verbose = options.has("verbose");
  const bart_multiclass* const m = fitted.multiclass.get();
  const Texts classes = class_labels(m);
  const int num_classes = static_cast<int>(classes.size());
  if (verbose) {
    say_text([&](char* buffer, std::size_t* bytes) { return bart_multiclass_new_data_warning(m, at.get(), buffer, bytes); });
  }
  Prediction out;
  if (what == "credible") {  // n x 2 x K
    const int k = class_of_outcome(fitted, options);
    Numbers ends(size(n, 2 * num_classes));
    check(bart_multiclass_credible_intervals(m, at.get(), options.conf_level(), threads, ends.data()));
    const Rows all = columns_of(ends, n, 2 * num_classes);
    const std::string label = shortest(options.level()) + "% credible interval of Pr(" + (fitted.depvar.empty() ? "y" : fitted.depvar) + " = " +
                              class_text(classes[size(k)]) + "), ";
    return {{all[size(2 * k)], all[size(2 * k + 1)]}, {label + "lower end", label + "upper end"}};
  }
  if (what == "draws") {  // n x draws x K
    const int k = class_of_outcome(fitted, options), draws = bart_multiclass_num_samples(m);
    Numbers every(size(n, draws) * size(num_classes));
    check(bart_multiclass_probabilities(m, at.get(), threads, nullptr, every.data()));
    const Rows all = columns_of(every, n, draws * num_classes);
    const auto from = all.begin() + static_cast<std::ptrdiff_t>(size(draws, k));
    out.columns.assign(from, from + draws);
    return out;
  }
  Numbers p(size(n, num_classes));
  check(bart_multiclass_probabilities(m, at.get(), threads, p.data(), nullptr));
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

// The option of predict with the propensity scores of new observations: as R's, new_propensity() of predict() of a causal model, propensity() of bcf_effects()
std::string scores_option(const std::string& kind) { return kind == "bcf" ? "propensity" : "new_propensity"; }

// The scores of propensity() at the observations that can be predicted, for a model that was given them; empty: none
Numbers propensity_scores(const Options& options, const NewData& data, const std::string& kind) {
  Numbers out;
  const std::string variable = options.word(scores_option(kind), "");
  if (!variable.empty()) {
    session().need({variable});
    const Numbers all = response(variable, data.rows);
    for (const int i : data.keep) {
      out.push_back(all[size(i)]);
    }
  }
  return out;
}

Prediction effects(const Results& r, const std::string& what, int n) {
  if (what == "draws") {
    const Numbers draws = r["cate_draws"];
    return {columns_of(draws, n, static_cast<int>(draws.size() / size(n))), {}};
  }
  if (what == "credible") {
    return {{r["cate_lower"], r["cate_upper"]}, {"CATE, lower end", "CATE, upper end"}};
  }
  return what == "cate"  ? Prediction{{r["cate_mean"]}, {"Conditional average treatment effect"}}
         : what == "mu0" ? Prediction{{r["mu_0"]}, {"E(y | x, untreated)"}}
                         : Prediction{{r["mu_1"]}, {"E(y | x, treated)"}};
}

Prediction predict_bcf(const Fitted& fitted, const std::string& what, const Table& at, int n, const Options& options, const Numbers& scores, int threads) {
  if (options.has("verbose")) {
    say_text([&](char* buffer, std::size_t* bytes) { return bart_bcf_new_data_warning(fitted.bcf.get(), at.get(), buffer, bytes); });
  }
  bart_results* results = nullptr;
  check(bart_bcf_effects(fitted.bcf.get(), at.get(), scores.empty() ? nullptr : scores.data(), options.conf_level(), threads, &results));
  return effects(Results(results), what, n);
}

// exposure() of predict after a model of counts (new_exposure() of the checks), a variable or one number for all, at the observations that can be predicted; empty: 1 each
Numbers exposures(const Options& options, const NewData& data, const char* option = "exposure") {
  const std::string given = options.word(option, "");
  if (given.empty()) {
    return {};
  }
  if (is_number(given)) {
    return Numbers(data.keep.size(), std::strtod(given.c_str(), nullptr));
  }
  session().need({given});
  const Numbers all = response(given, data.rows);
  Numbers out;
  for (const int i : data.keep) {
    out.push_back(all[size(i)]);
  }
  return out;
}

// The numbers of row `at` of a K x n matrix, one per column
Numbers row_of(const Numbers& matrix, int at, int num_times, int n) {
  Numbers out;
  for (int i = 0; i < n; i++) {
    out.push_back(matrix[size(at) + size(num_times, i)]);
  }
  return out;
}

Prediction predict_wrapper(const Fitted& fitted, const std::string& kind, const std::string& what, const Table& at, int n, const Options& options,
                           const Numbers& scores, int threads) {
  const bart_wrapper* const w = fitted.wrapper.get();
  const double conf_level = options.conf_level();
  if (options.has("verbose")) {
    say_text([&](char* buffer, std::size_t* bytes) { return bart_wrapper_new_data_warning(w, at.get(), buffer, bytes); });
  }
  bart_results* results = nullptr;
  if (kind == "causal") {
    check(bart_wrapper_causal_effects(w, at.get(), scores.empty() ? nullptr : scores.data(), conf_level, threads, &results));
    return effects(Results(results), what, n);
  }
  if (kind == "hurdle") {
    const bool all_draws = what == "draws" || what == "predictivedraws";
    const int32_t seed = options.integer("seed", 0);
    check(bart_wrapper_hurdle(w, at.get(), conf_level, options.has("seed") ? &seed : nullptr, all_draws ? 1 : 0, threads, &results));
    const Results r(results);
    if (all_draws) {
      return {columns_of(r[what == "draws" ? "mean_draws" : "predictive_draws"], n, bart_wrapper_num_samples(w)), {}};
    }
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
  if (kind == "count") {
    check(bart_wrapper_count(w, at.get(), scores.empty() ? nullptr : scores.data(), conf_level, what == "draws" ? 1 : 0, threads, &results));  // scores: the exposures
    const Results r(results);
    if (what == "draws") {
      return {columns_of(r["mean_draws"], n, bart_wrapper_num_samples(w)), {}};
    }
    if (what == "credible") {
      return {{r["lower"], r["upper"]}, {"Expected count, lower end", "Expected count, upper end"}};
    }
    if (what == "prediction") {
      return {{r["pi_lower"], r["pi_upper"]}, {"Prediction interval, lower end", "Prediction interval, upper end"}};
    }
    return what == "mean" ? Prediction{{r["mean"]}, {"Expected count"}} : Prediction{{r["prob_zero"]}, {"Pr(y = 0 | x)"}};
  }
  check(bart_wrapper_event_curves(w, at.get(), options.number("rmst_horizon", NONE), conf_level, threads, &results));
  const Results r(results);
  if (what == "survival" || what == "incidence") {  // at a time of the grid; with credible, the ends of the interval
    const Numbers times = r["times"];
    const int position = options.integer(what, 1), num_times = static_cast<int>(times.size()), cause = options.integer("cause", 1);
    if (position < 1 || position > num_times) {
      throw Fail(198, "the option " + what + " takes a position in the grid of times, from 1 to " + std::to_string(num_times));
    }
    if (cause < 1 || cause > bart_wrapper_num_roles(w)) {
      throw Fail(198, "cause() must be between 1 and " + std::to_string(bart_wrapper_num_roles(w)));
    }
    const auto at_time = [&](const char* which) {  // cause after cause: K x n for each
      const Numbers all = r[(what + "_" + which).c_str()];
      const auto each = static_cast<std::ptrdiff_t>(size(num_times, n));
      const auto from = all.begin() + each * (cause - 1);
      return row_of(Numbers(from, from + each), position - 1, num_times, n);
    };
    const std::string label =
        (what == "survival" ? "Survival" : "Cumulative incidence of cause " + std::to_string(cause)) + " at t = " + shortest(times[size(position - 1)]);
    if (options.has("credible")) {
      return {{at_time("lower"), at_time("upper")}, {label + ", lower end", label + ", upper end"}};
    }
    return {{at_time("mean")}, {label}};
  }
  if (what == "credible") {
    return {{r["rmst_lower"], r["rmst_upper"]}, {"RMST, lower end", "RMST, upper end"}};
  }
  return what == "rmst" ? Prediction{{r["rmst_mean"]}, {"Restricted mean survival time"}} : Prediction{{r["median_estimate"]}, {"Median survival time"}};
}

// ---- Recurrent events. The data are those of Stata's survival analysis with several records per subject: an observation per event, and one at the end of the
// follow-up; id says whose they are. The covariates of a subject are the same in all of them.

struct Subjects {
  Predictors x;  // a row per subject, in the order of their first observations
  std::vector<int32_t> offsets = {0};
  Numbers event_times, end_time;
  std::vector<int> of_row;  // the subject of each observation
  std::vector<int> first;   // the first observation (a position in rows) of each subject
};

Subjects subjects_of(const Texts& indepvars, const Texts& factorvars, const std::string& id, const std::string& time, const std::string& event,
                     const std::vector<int>& rows) {
  const Predictors all = predictors(indepvars, factorvars, rows);
  const Texts ids = level_texts(id, rows);
  const Numbers times = response(time, rows), events = response(event, rows);
  Subjects out;
  std::map<std::string, int> number;
  std::vector<Numbers> histories;
  for (std::size_t i = 0; i < rows.size(); i++) {
    if (ids[i].empty()) {
      throw Fail(416, "missing values in " + id);
    }
    if (events[i] != 0 && events[i] != 1) {
      throw Fail(198, "the event variable " + event + " must be 1 for an event and 0 for the end of the follow-up");
    }
    const auto added = number.emplace(ids[i], static_cast<int>(number.size()));
    const std::size_t subject = size(added.first->second);
    if (added.second) {
      out.first.push_back(static_cast<int>(i));
      out.end_time.push_back(times[i]);
      histories.emplace_back();
    }
    out.of_row.push_back(added.first->second);
    out.end_time[subject] = std::max(out.end_time[subject], times[i]);
    if (events[i] == 1) {
      histories[subject].push_back(times[i]);
    }
    const std::size_t first = size(out.first[subject]);
    for (std::size_t j = 0; j < indepvars.size(); j++) {
      const auto same = [&](double a, double b) { return a == b || (std::isnan(a) && std::isnan(b)); };
      if (all.is_factor[j] != 0 ? all.factors[j].codes[i] != all.factors[j].codes[first] : !same(all.numbers[j][i], all.numbers[j][first])) {
        throw Fail(198, "the covariate " + indepvars[j] + " differs between the observations of " + id + " " + ids[i] + ": it must be the same in all of a subject");
      }
    }
  }
  for (Numbers& h : histories) {
    std::sort(h.begin(), h.end());
    out.event_times.insert(out.event_times.end(), h.begin(), h.end());
    out.offsets.push_back(static_cast<int32_t>(out.event_times.size()));
  }
  out.x = all.at(out.first);
  out.x.where_missing = all.where_missing;
  return out;
}

void need_histories(const Fitted& fitted) {
  if (fitted.id.empty() || fitted.depvar.empty() || fitted.second.empty()) {
    throw Fail(198, "the file of the model does not say which variables hold the subjects, times and events: give bart_machine_load the options id(), depvar() and event()");
  }
  Texts labelled = fitted.factorvars;
  labelled.push_back(fitted.id);
  need_all(fitted.indepvars, {fitted.id, fitted.depvar, fitted.second}, labelled);
}

// The subjects of the observations of touse, for a fitted model
Subjects new_subjects(const Fitted& fitted, const std::vector<int>& rows) {
  Subjects out = subjects_of(fitted.indepvars, fitted.factorvars, fitted.id, fitted.depvar, fitted.second, rows);
  if (out.first.empty()) {
    throw Fail(2000, "no observations");
  }
  refuse_missing(out.x, fitted.options, "covariates", "Leave those subjects out with if");
  return out;
}

Results recurrent_results(const Fitted& fitted, const Subjects& subjects, const Options& options) {
  const Table at(subjects.x, true);
  if (options.has("verbose")) {
    say_text([&](char* buffer, std::size_t* bytes) { return bart_wrapper_new_data_warning(fitted.wrapper.get(), at.get(), buffer, bytes); });
  }
  bart_results* out = nullptr;
  check(bart_wrapper_recurrent(fitted.wrapper.get(), at.get(), subjects.offsets.data(), subjects.event_times.data(), subjects.end_time.data(),
                               options.conf_level(), options.threads(), &out));
  return Results(out);
}

// predict newvar, expected and predict lower upper, credible: of the number of events of the subject up to the end of its follow-up, in all of its observations
void predict_recurrent(const Fitted& fitted, const Options& options, const Texts& newvars) {
  need_histories(fitted);
  const std::vector<int> rows = estimation_rows();
  const Subjects subjects = new_subjects(fitted, rows);
  const Results r = recurrent_results(fitted, subjects, options);
  const bool ends = options.has("credible");
  Rows columns;
  for (const char* name : ends ? std::vector<const char*>{"expected_lower", "expected_upper"} : std::vector<const char*>{"expected_mean"}) {
    const Numbers of_subject = r[name];
    columns.emplace_back();
    for (const int subject : subjects.of_row) {
      columns.back().push_back(of_subject[size(subject)]);
    }
  }
  std::vector<int> keep(rows.size());
  std::iota(keep.begin(), keep.end(), 0);
  new_variables(newvars, columns, keep, rows);
  set_labels(ends ? Texts{"Expected events, lower end", "Expected events, upper end"} : Texts{"Expected number of events"});
}

// predict after a model whose sampler does more than the trees: regression mean, credible, prediction, sd (of the noise), draws, sddraws; classification mean or
// pr, class, credible, draws; ordinal pr (a new variable per class), class, mean (the latent mean), credible, draws (with outcome(#): of that probability)
void predict_extended(const Fitted& fitted) {
  const Texts newvars = session().words("newvars");
  const bart_extended* const model = fitted.extended.get();
  const bool ordinal = fitted.ordinal(), classification = fitted.classification();
  const Texts kinds = ordinal          ? Texts{"pr", "class", "mean", "credible", "draws"}
                      : classification ? Texts{"mean", "pr", "class", "credible", "draws"}
                                       : Texts{"mean", "credible", "prediction", "sd", "draws", "sddraws"};
  Kinds own = {{"level", "real"}, {"threads", "int"}, {"verbose", "flag"}};
  for (const std::string& kind : kinds) {
    own[kind] = "flag";
  }
  if (classification) {
    own["prob_rule_class"] = "real";
  }
  if (ordinal) {
    own["outcome"] = "real";
  }
  if (!ordinal && !classification) {
    own["summarize_posterior_via"] = "word";
  }
  const Options options = read_options(own, false);
  std::string what = chosen_kind(options, kinds);
  what = classification && what == "pr" ? "mean" : what;
  const int32_t via = summary_of(options);
  if (options.has("summarize_posterior_via") && what != "mean") {
    throw Fail(198, "option summarize_posterior_via() is of the prediction: not with " + what);
  }
  if (options.has("outcome") && what != "draws") {
    throw Fail(198, "option outcome() needs option draws");
  }
  if (options.has("prob_rule_class") && what != "class") {
    throw Fail(198, "option prob_rule_class() needs option class");
  }
  const int num_classes = bart_extended_num_labels(model), draws = bart_extended_num_samples(model);
  Texts classes;
  Numbers values;  // of the response, by class
  for (int k = 0; ordinal && k < num_classes; k++) {
    classes.emplace_back(bart_extended_label(model, k));
    const auto found = fitted.values.find(classes.back());
    values.push_back(found != fitted.values.end() ? found->second : is_number(classes.back()) ? std::strtod(classes.back().c_str(), nullptr) : NONE);
  }
  int outcome = -1;
  if (options.has("outcome")) {
    outcome = static_cast<int>(std::find(values.begin(), values.end(), options.number("outcome", NONE)) - values.begin());
    if (outcome == num_classes) {
      throw Fail(198, "outcome() must be a value of the response");
    }
  }
  const bool known = ordinal ? std::none_of(values.begin(), values.end(), [](double v) { return std::isnan(v); }) : !fitted.classes.empty();
  if (what == "class" && !known) {
    throw Fail(198, "the file of the model does not say which values of the response its classes are: fit the model again" +
                        std::string(ordinal ? "" : ", or give bart_machine_load the option classes()"));
  }
  const bool all_draws = what == "draws" || what == "sddraws";
  const std::size_t wanted = what == "credible" || what == "prediction" ? 2 : what == "pr" ? size(num_classes) : 1;
  if (newvars.size() != wanted) {
    throw Fail(newvars.size() > wanted ? 103 : 102, format("%s needs %d new variable%s", what.c_str(), static_cast<int>(wanted), wanted != 1 ? "s" : ""));
  }
  if (!std::isnan(fitted.quantile()) && (what == "prediction" || what == "sd" || what == "sddraws")) {
    throw Fail(198, "predict, " + what + " does not support quantile models: for an interval that contains a new response with probability 0.9, fit two models, with quantile(0.05) "
                    "and quantile(0.95), and take their predictions");
  }
  const Texts names = all_draws ? numbered(newvars[0], size(draws)) : newvars;
  check_new_names(names);
  const NewData data = new_data(fitted);
  Rows columns;
  if (!data.keep.empty()) {
    const Table at(data.x, true);
    const int n = data.x.num_rows;
    if (options.has("verbose")) {
      say_text([&](char* buffer, std::size_t* bytes) { return bart_extended_new_data_warning(model, at.get(), buffer, bytes); });
    }
    bart_results* out = nullptr;
    check(bart_extended_predict_via(model, at.get(), options.conf_level(), all_draws ? 1 : 0, via, options.threads(), &out));
    const Results r(out);
    if (what == "mean") {
      say_unreliable_means(r, size(n));
    }
    if (what == "class") {
      Numbers predicted;
      for (const double v : r[ordinal ? "class" : "mean"]) {
        predicted.push_back(ordinal ? values[static_cast<std::size_t>(v)] : fitted.classes[v > options.number("prob_rule_class", 0.5) ? 1 : 0]);
      }
      columns = {predicted};
    } else if (what == "pr") {
      columns = columns_of(r["class_probs"], n, num_classes);
    } else if (what == "credible") {
      columns = {r["lower"], r["upper"]};
    } else if (what == "prediction") {
      columns = {r["prediction_lower"], r["prediction_upper"]};
    } else if (what == "sd") {
      columns = {r["sd_mean"]};
    } else if (all_draws && outcome < 0) {
      columns = columns_of(r[what == "draws" ? "draws" : "sd_draws"], n, draws);
    } else if (all_draws) {  // of the probabilities, value after value
      const Rows every = columns_of(r["class_draws"], n, draws * num_classes);
      const auto from = every.begin() + static_cast<std::ptrdiff_t>(size(draws, outcome));
      columns.assign(from, from + draws);
    } else {
      columns = {r[ordinal || classification ? "mean" : "y_hat"]};
    }
  }
  new_variables(names, columns, data.keep, data.rows);
  const std::string y = fitted.depvar.empty() ? "y" : fitted.depvar, percent = shortest(options.level()) + "% ";
  Texts labels;
  if (what == "pr") {
    for (const std::string& label : classes) {
      labels.push_back("Pr(" + y + " = " + class_text(label) + ")");
    }
  } else if (what == "credible" || what == "prediction") {
    labels = {percent + what + " interval, lower end", percent + what + " interval, upper end"};
  } else if (what == "mean") {
    labels = {ordinal ? "Latent mean" : classification ? "Pr(" + y + " = " + class_text(bart_extended_label(model, 0)) + ")" : "Posterior " + options.word("summarize_posterior_via", "mean")};
  } else if (!all_draws) {
    labels = {what == "class" ? "Predicted class" : "Standard deviation of the noise"};
  }
  set_labels(labels);
  say_skipped(data.skipped);
}

// predict after a multiclass model (pr: a new variable per class; class) or a model built on the fits
void predict_other(const Fitted& fitted) {
  const Texts newvars = session().words("newvars");
  const std::string kind = fitted.kind();
  const std::map<std::string, Texts> kinds = {{"multiclass", {"pr", "class", "credible", "draws"}},
                                              {"causal", {"cate", "credible", "mu0", "mu1", "draws"}},
                                              {"survival", {"rmst", "credible", "median", "survival"}},
                                              {"competing_risks", {"rmst", "credible", "median", "survival", "incidence"}},
                                              {"recurrent", {"expected", "credible"}},
                                              {"bcf", {"cate", "credible", "mu0", "mu1", "draws"}},
                                              {"hurdle", {"mean", "credible", "prediction", "probzero", "positive", "draws", "predictivedraws"}},
                                              {"count", {"mean", "credible", "prediction", "probzero", "draws"}}};
  if (kinds.count(kind) == 0) {
    throw Fail(198, "predict does not take a " + kind + " model");
  }
  Kinds own = {{"threads", "int"}, {"verbose", "flag"}};
  for (const std::string& k : kinds.at(kind)) {
    own[k] = "flag";
  }
  own["level"] = "real";
  if (kind == "multiclass") {
    own["outcome"] = "real";
  }
  if (kind == "hurdle") {
    own["seed"] = "int";
  }
  if (kind == "count") {
    own["exposure"] = "word";
  }
  if (own.count("survival") > 0) {
    own["survival"] = "int";
    own["rmst_horizon"] = "real";
  }
  if (own.count("incidence") > 0) {
    own["incidence"] = "int";
    own["cause"] = "int";
  }
  if (kind == "causal" || kind == "bcf") {
    own[scores_option(kind)] = "word";
  }
  const Options options = read_options(own, false);
  if (options.has("cause") && !options.has("incidence")) {
    throw Fail(198, "option cause() needs option incidence()");
  }
  // credible with survival(#) or incidence(#) is the interval of that curve
  const bool of_curve = options.has("credible") && (options.has("survival") || options.has("incidence"));
  const std::string what = of_curve ? chosen_kind(options, {"survival", "incidence"}) : chosen_kind(options, kinds.at(kind));
  if (options.has("outcome") && what != "credible" && what != "draws") {
    throw Fail(198, "option outcome() needs option credible or draws");
  }
  if (options.has("seed") && what != "prediction" && what != "predictivedraws") {
    throw Fail(198, "option seed() is of the draws of new responses: it needs option prediction or predictivedraws");
  }
  const bool all_draws = what == "draws" || what == "predictivedraws";
  const std::size_t wanted = what == "pr"                                          ? size(bart_multiclass_num_classes(fitted.multiclass.get()))
                             : options.has("credible") || what == "prediction" ? 2 : 1;
  if (newvars.size() != wanted) {
    throw Fail(newvars.size() > wanted ? 103 : 102, format("%s needs %d new variable%s", what.c_str(), static_cast<int>(wanted), wanted != 1 ? "s" : ""));
  }
  const int num_draws = fitted.multiclass != nullptr ? bart_multiclass_num_samples(fitted.multiclass.get())
                        : fitted.bcf != nullptr      ? bart_bcf_num_samples(fitted.bcf.get())
                                                     : bart_wrapper_num_samples(fitted.wrapper.get());
  const Texts names = all_draws ? numbered(newvars[0], size(num_draws)) : newvars;
  check_new_names(names);
  if (kind == "multiclass" && options.has("outcome")) {
    class_of_outcome(fitted, options);  // an error before the work
  }
  const int threads = options.threads();
  if (kind == "recurrent") {
    predict_recurrent(fitted, options, newvars);
    return;
  }
  const NewData data = new_data(fitted);
  const Numbers scores = kind == "count" ? exposures(options, data) : propensity_scores(options, data, kind);
  Prediction out;
  if (!data.keep.empty()) {
    const Table at(data.x, true);
    out = kind == "multiclass" ? predict_classes(fitted, what, at, data.x.num_rows, options, threads)
          : kind == "bcf"      ? predict_bcf(fitted, what, at, data.x.num_rows, options, scores, threads)
                               : predict_wrapper(fitted, kind, what, at, data.x.num_rows, options, scores, threads);
  }
  new_variables(names, out.columns, data.keep, data.rows);
  set_labels(out.labels);
  say_skipped(data.skipped);
}

// predict newvar(s) [if] [in] [, mean | pr | class | credible | prediction | draws  level(#) prob_rule_class(#) average(names) summarize_posterior_via(name) threads(#) verbose]
void predict() {
  Session& s = session();
  const Fitted& fitted = current(true);
  if (fitted.extended != nullptr) {
    predict_extended(fitted);
    return;
  }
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
  Kinds own = {{"level", "real"}, {"prob_rule_class", "real"}, {"average", "words"}, {"num_draws_per_row", "int"}, {"summarize_posterior_via", "word"}, {"threads", "int"}, {"verbose", "flag"}};
  for (const std::string& kind : kinds) {
    own[kind] = "flag";
  }
  const Options options = read_options(own, false);
  std::string kind = chosen_kind(options, kinds);
  const int32_t via = summary_of(options);
  if (options.has("summarize_posterior_via") && (classification || kind != "mean" || options.has("average"))) {
    throw Fail(198, classification ? "option summarize_posterior_via() is for regressions; the model is a classification"
                                   : "option summarize_posterior_via() is of the prediction: not with " + std::string(kind != "mean" ? kind : "average()"));
  }
  if ((kind == "pr" || kind == "class") && !classification) {
    throw Fail(198, "option " + kind + " is for classifications; the model is a regression");
  }
  kind = kind == "pr" ? "mean" : kind;
  if (kind == "class" && fitted.classes.empty()) {
    throw Fail(198, "the file of the model does not say which values of the response its classes are: give bart_machine_load the option classes()");
  }
  if (kind == "prediction" && classification) {
    throw Fail(198, "prediction intervals are for regressions; the model is a classification");
  }
  if (options.has("prob_rule_class") && kind != "class") {
    throw Fail(198, "option prob_rule_class() needs option class");
  }
  if (options.has("num_draws_per_row") && (kind != "prediction" || options.integer("num_draws_per_row", 1) < 1)) {
    throw Fail(198, "option num_draws_per_row() needs option prediction, and at least 1");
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
        check(bart_predict_via(model, at.get(), via, threads, mean.data()));
      } else {
        check(bart_average_prediction(averaged.data(), static_cast<int32_t>(averaged.size()), at.get(), threads, mean.data()));
      }
      if (kind == "class") {
        for (double& v : mean) {
          v = fitted.classes[v > options.number("prob_rule_class", 0.5) ? 1 : 0];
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
                               : bart_prediction_intervals(model, at.get(), conf_level, options.integer("num_draws_per_row", 0), threads, ends.data()));
      columns = columns_of(ends, n, 2);
    }
  }
  Texts labels;
  if (kind == "mean") {
    std::string label = classification ? "Pr(second class)" : "Posterior " + options.word("summarize_posterior_via", "mean");
    if (!fitted.classes.empty() || !fitted.labels.empty()) {
      label = "Pr(" + (fitted.depvar.empty() ? "y" : fitted.depvar) + " = " + (fitted.classes.empty() ? fitted.labels[0] : shortest(fitted.classes[1])) + ")";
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
  s.set("num_subjects", fitted.num_subjects < 0 ? NONE : fitted.num_subjects);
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
  } else if (kind == "count") {
    const bool negative_binomial = summary["negative_binomial"].at(0) == 1;
    const auto of_kappa = [&](const char* name) { return negative_binomial ? summary[name].at(0) : NONE; };
    s.set("family", negative_binomial ? "negative_binomial" : "poisson");
    s.add_matrix("m_results", {{summary["num_rows"].at(0), summary["base_rate"].at(0), summary["prior_sd"].at(0), of_kappa("dispersion_mean"), of_kappa("dispersion_lower"),
                                of_kappa("dispersion_upper")}},
                 {"count"}, {"rows", "base_rate", "prior_sd", "dispersion", "dispersion_lower", "dispersion_upper"});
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
      throw Fail(198, "event must be 0 (censored) or 1: for more types of event, use bart_machine_competing_risks");
    }
    most = std::max(most, v);
    out.push_back(static_cast<int32_t>(v));
  }
  if (kind == "competing_risks" && most < 2) {
    throw Fail(198, "competing risks need at least two types of event (codes 1 and 2): for one, use bart_machine_survival");
  }
  return out;
}

void wrapper_fit(const std::string& kind) {
  Session& s = session();
  const std::string depvar = s.get("depvar"), second = s.get("secondvar");
  const Texts indepvars = s.words("indepvars"), factorvars = s.words("factorvars");
  Kinds own = with({{"name", "word"}, {"level", "real"}, {"verbose", "flag"}, {"nowait", "flag"}}, COMMON);  // verbose: R prints nothing when it builds these models
  if (kind == "causal") {
    own = with(own, {{"propensity", "word"}, {"nopropensity", "flag"}, {"binary", "flag"}, {"overlap_rule", "word"}, {"overlap_cut", "real"}, {"exclude_flagged", "flag"},
                     {"sparse_covariates_only", "flag"}, {"generate", "word"}});
  } else if (kind == "hurdle") {
    own["nolog_transform"] = "flag";
  } else if (kind == "count") {
    own = with(own, {{"family", "word"}, {"exposure", "word"}, {"prior_sd", "real"}, {"dispersion_prior", "reals"}});
  } else {
    own["num_time_points"] = "int";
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
  // generate(stub), of a causal model: the columns that R's augment() adds, in the new variables stub_<name>
  Texts new_names;
  refuse_variables_with_nowait(options, "generate", "use predict after bart_machine_wait");
  if (options.has("generate")) {
    for (const char* what : {"fitted", "mu_0", "mu_1", "cate", "cate_sd", "cate_lower", "cate_upper", "flagged"}) {
      new_names.push_back(options.word("generate", "") + "_" + what);
    }
    check_new_names(new_names);
  }
  bart_wrapper_options w;
  bart_wrapper_options_default(&w, sizeof w);
  if (options.has("level")) {
    w.conf_level = options.conf_level();
  }
  if (options.has("overlap_rule")) {
    const std::string rule = options.mine["overlap_rule"].text();
    if (rule != "sd" && rule != "chisq") {
      throw Fail(198, "overlap_rule() must be sd or chisq");
    }
    w.overlap_chisq = rule == "chisq" ? 1 : 0;
  }
  w.overlap_cut = options.number("overlap_cut", w.overlap_cut);
  w.binary = options.has("binary") ? 1 : w.binary;
  w.exclude_flagged = options.has("exclude_flagged") ? 1 : w.exclude_flagged;
  w.sparse_covariates_only = options.has("sparse_covariates_only") ? 1 : w.sparse_covariates_only;
  w.num_time_points = options.integer("num_time_points", w.num_time_points);
  w.log_transform = options.has("nolog_transform") ? 0 : w.log_transform;
  w.propensity = options.has("nopropensity") ? BART_PROPENSITY_NONE : options.has("propensity") ? BART_PROPENSITY_GIVEN : w.propensity;
  if (options.has("family")) {
    const std::string family = options.mine["family"].text();
    if (family != "poisson" && family != "negative_binomial") {
      throw Fail(198, "family() must be poisson or negative_binomial");
    }
    w.negative_binomial = family == "negative_binomial" ? 1 : 0;
  }
  w.prior_sd = options.number("prior_sd", w.prior_sd);
  if (options.has("dispersion_prior")) {
    const Numbers prior = options.mine["dispersion_prior"].numbers();
    if (prior.size() != 2) {
      throw Fail(198, "dispersion_prior() must have two positive numbers");
    }
    w.dispersion_prior[0] = prior[0];
    w.dispersion_prior[1] = prior[1];
  }
  const int threads = options.threads();

  // the columns that the model adds after the covariates, which the interaction constraints may name
  Texts names = indepvars, added;
  if (kind == "causal") {
    added = options.has("nopropensity") ? Texts{"treatment"} : Texts{"treatment", "propensity_score"};
  } else if (kind != "hurdle" && kind != "count") {
    added = {"time"};
  }
  names.insert(names.end(), added.begin(), added.end());  // a covariate of such a name comes first, and the added column then has its number only

  const std::string scores_variable = options.word("propensity", "");
  const std::string exposure_variable = options.word("exposure", "");
  if (!exposure_variable.empty() && contains(indepvars, exposure_variable)) {
    throw Fail(198, exposure_variable + " is also a covariate");
  }
  need_all(indepvars, {depvar, second, scores_variable, exposure_variable}, factorvars);
  const std::vector<int> rows = estimation_rows();
  const Predictors x = predictors(indepvars, factorvars, rows);
  refuse_missing(x, options.engine, "covariates", "Give the option use_missing_data, or leave those observations out with if");
  const Numbers y = response(depvar, rows);
  if (y.empty()) {
    throw Fail(2000, "no observations");
  }
  const Numbers other = second.empty() ? Numbers() : response(second, rows);
  const Numbers scores = scores_variable.empty() ? Numbers() : response(scores_variable, rows);
  w.propensity_scores = scores.empty() ? nullptr : scores.data();
  const Numbers exposure = exposure_variable.empty() ? Numbers() : response(exposure_variable, rows);
  w.exposure = exposure.empty() ? nullptr : exposure.data();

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
  auto fitted = std::make_shared<Fitted>();
  fitted->depvar = depvar;
  fitted->second = second;
  fitted->indepvars = indepvars;
  fitted->factorvars = factorvars;
  fitted->options = options.engine;
  fitted->num_rows = x.num_rows;
  fitted->data_mark = mark_of(x);
  if (options.has("nowait")) {
    keep_build(name, started([&](bart_build** to) {
                 return kind == "causal"   ? bart_fit_causal_start(table.get(), other.data(), y.data(), &o, &w, threads, to)
                        : kind == "hurdle" ? bart_fit_hurdle_start(table.get(), y.data(), &o, &w, threads, to)
                        : kind == "count"  ? bart_fit_count_start(table.get(), y.data(), &o, &w, threads, to)
                                           : bart_fit_events_start(table.get(), y.data(), events.data(), &o, &w, threads, to);
               }), fitted, options);
    return;
  }
  bart_wrapper* out = nullptr;
  {
    Progress progress(options.log());
    check(kind == "causal"   ? bart_fit_causal(table.get(), other.data(), y.data(), &o, &w, threads, &Progress::report, &progress, &out)
          : kind == "hurdle" ? bart_fit_hurdle(table.get(), y.data(), &o, &w, threads, &Progress::report, &progress, &out)
          : kind == "count"  ? bart_fit_count(table.get(), y.data(), &o, &w, threads, &Progress::report, &progress, &out)
                             : bart_fit_events(table.get(), y.data(), events.data(), &o, &w, threads, &Progress::report, &progress, &out));
  }
  fitted->wrapper.reset(out);
  say_fit_warning(*fitted);
  keep_model(name, fitted);
  wrapper_results(name, *fitted);
  if (!new_names.empty()) {
    bart_results* training = nullptr;
    check(bart_wrapper_fit_results(out, &training));
    const Results r(training);
    const Numbers mu_0 = r["mu_0"], mu_1 = r["mu_1"];
    Numbers of_own_arm;
    for (std::size_t i = 0; i < other.size(); i++) {
      of_own_arm.push_back(other[i] == 1 ? mu_1[i] : mu_0[i]);
    }
    std::vector<int> keep(rows.size());
    std::iota(keep.begin(), keep.end(), 0);
    new_variables(new_names, {of_own_arm, mu_0, mu_1, r["cate_mean"], r["cate_sd"], r["cate_lower"], r["cate_upper"], r["flagged"]}, keep, rows);
  }
}

std::string with_extension(const std::string& path, const std::string& extension);  // below, with the other files
void refuse_to_replace(const std::string& path, const Options& options);

// bart_machine_recurrent timevar eventvar covariates [if] [in], id(varname) [num_time_points(#) level(#) name(name) options]: R's bart_machine_recurrent()
void recurrent() {
  Session& s = session();
  const std::string time = s.get("depvar"), event = s.get("secondvar");
  const Texts indepvars = s.words("indepvars"), factorvars = s.words("factorvars");
  const Options options = read_options(with({{"id", "word"}, {"num_time_points", "int"}, {"level", "real"}, {"name", "word"}, {"verbose", "flag"}, {"nowait", "flag"}}, COMMON));
  const std::string name = new_model_name(options), id = options.word("id", "");
  if (id.empty()) {
    throw Fail(198, "option id(varname) is required: it says whose observation each is");
  }
  if (indepvars.empty()) {
    throw Fail(102, "too few variables specified: give at least one covariate");
  }
  for (const std::string& v : {time, event, id}) {
    if (contains(indepvars, v)) {
      throw Fail(198, v + " is also a covariate");
    }
  }
  Texts names = indepvars;
  names.insert(names.end(), {"time", "num_previous", "time_since"});  // a covariate of such a name comes first, and the added column then has its number only
  bart_wrapper_options w;
  bart_wrapper_options_default(&w, sizeof w);
  if (options.has("level")) {
    w.conf_level = options.conf_level();
  }
  w.num_time_points = options.integer("num_time_points", w.num_time_points);
  Texts labelled = factorvars;
  labelled.push_back(id);
  need_all(indepvars, {time, event, id}, labelled);
  const std::vector<int> rows = estimation_rows();
  if (rows.empty()) {
    throw Fail(2000, "no observations");
  }
  const Subjects subjects = subjects_of(indepvars, factorvars, id, time, event, rows);
  refuse_missing(subjects.x, options.engine, "covariates", "Give the option use_missing_data, or leave those subjects out with if");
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
  const Table table(subjects.x, false);
  auto fitted = std::make_shared<Fitted>();
  fitted->depvar = time;
  fitted->second = event;
  fitted->id = id;
  fitted->indepvars = indepvars;
  fitted->factorvars = factorvars;
  fitted->options = options.engine;
  fitted->num_rows = static_cast<int>(rows.size());
  fitted->num_subjects = static_cast<int>(subjects.first.size());
  if (options.has("nowait")) {
    keep_build(name, started([&](bart_build** to) {
                 return bart_fit_recurrent_start(table.get(), subjects.offsets.data(), subjects.event_times.data(), subjects.end_time.data(), &o, &w, options.threads(), to);
               }), fitted, options);
    return;
  }
  bart_wrapper* out = nullptr;
  {
    Progress progress(options.log());
    check(bart_fit_recurrent(table.get(), subjects.offsets.data(), subjects.event_times.data(), subjects.end_time.data(), &o, &w, options.threads(),
                             &Progress::report, &progress, &out));
  }
  fitted->wrapper.reset(out);
  say_fit_warning(*fitted);
  keep_model(name, fitted);
  wrapper_results(name, *fitted);
}

// A field of a CSV file
std::string csv_text(const std::string& text) {
  if (text.find_first_of(",\"\n") == std::string::npos) {
    return text;
  }
  std::string out = "\"";
  for (const char c : text) {
    out += c == '"' ? "\"\"" : std::string(1, c);
  }
  return out + "\"";
}

// bartmachine_records using filename [if] [in] [, level(#) replace threads(#)]: after bart_machine_recurrent, the intensities by subject and time as a CSV file
void records() {
  Session& s = session();
  const Fitted& fitted = current(true);
  if (fitted.kind() != "recurrent") {
    throw Fail(198, "bartmachine_records is for the models of bart_machine_recurrent");
  }
  const Options options = read_options({{"level", "real"}, {"replace", "flag"}, {"threads", "int"}, {"verbose", "flag"}}, false);
  const std::string path = with_extension(s.get("file"), ".csv");
  refuse_to_replace(path, options);
  need_histories(fitted);
  const std::vector<int> rows = estimation_rows();
  const Subjects subjects = new_subjects(fitted, rows);
  const Results r = recurrent_results(fitted, subjects, options);
  bart_results* of_model = nullptr;
  check(bart_wrapper_summary(fitted.wrapper.get(), &of_model));
  const Numbers grid = Results(of_model)["times"], subject = r["record_subject"], position = r["record_time"];
  Rows columns;
  for (const char* name : {"record_y", "record_num_previous", "record_time_since", "intensity_mean", "intensity_sd", "intensity_lower", "intensity_upper",
                           "cumulative_mean", "cumulative_lower", "cumulative_upper"}) {
    columns.push_back(r[name]);
  }
  const Texts ids = level_texts(fitted.id, rows);
  std::string text =
      "id,time,event,num_previous,time_since,intensity,intensity_sd,intensity_lower,intensity_upper,cumulative,cumulative_lower,cumulative_upper\n";
  for (std::size_t i = 0; i < subject.size(); i++) {
    const int first = subjects.first[static_cast<std::size_t>(subject[i])];
    text += csv_text(ids[size(first)]) + "," + shortest(grid.at(static_cast<std::size_t>(position[i]) - 1));  // the engine counts the times from 1
    for (const Numbers& c : columns) {
      text += "," + (std::isnan(c[i]) ? std::string() : shortest(c[i]));
    }
    text += "\n";
  }
  write_file(path, text);
  s.set("file_out", path);
  s.set("num_records", static_cast<double>(subject.size()));
  s.set("num_subjects", static_cast<double>(subjects.first.size()));
  say(std::to_string(subject.size()) + " records of " + std::to_string(subjects.first.size()) + " subjects written to " + path + ": read them with import delimited");
}

// The averages over the units of a causal forest, as bart_machine_causal posts them; a loaded model has only the draws of the first (bartmachine_draws, effects)
void bcf_results(const std::string& name, const Fitted& fitted, double percent) {
  Session& s = session();
  const bart_bcf* const m = fitted.bcf.get();
  bart_results* out = nullptr;
  check(bart_bcf_results(m, &out));
  const Results r(out);
  s.set("name", name);
  s.set("kind", fitted.kind());
  s.set("n", fitted.num_rows < 0 ? NONE : fitted.num_rows);
  s.set("num_trees", static_cast<double>(bart_bcf_num_trees(m)));
  s.set("num_effect_trees", static_cast<double>(bart_bcf_num_effect_trees(m)));
  s.set("num_samples", static_cast<double>(bart_bcf_num_samples(m)));
  s.set("roles", bart_bcf_estimated_propensity(m) != 0 ? "mu effect propensity" : "mu effect");
  s.set("engine", bart_version());
  s.set("depvar_out", fitted.depvar);
  s.set("secondvar_out", fitted.second);
  s.set("indepvars_out", join(fitted.indepvars));
  s.set("factorvars_out", join(fitted.factorvars));
  s.set("usemissing", 0.0);
  s.set("level", percent);
  s.set("num_treated", r["num_treated"].at(0));
  const bool averages = bart_results_index(r.get(), "estimates") >= 0;
  s.set("num_flagged", averages ? r["num_flagged"].at(0) : NONE);
  if (!averages) {
    s.add_matrix("m_results", {{r["num_units"].at(0), r["num_treated"].at(0)}}, {"count"}, {"units", "treated"});
    return;
  }
  const Numbers e = r["estimates"], averaged = r["num_averaged"];  // e: 3 x 4
  Rows rows;
  for (std::size_t i = 0; i < 3; i++) {
    rows.push_back({e.at(i), e.at(i + 3), e.at(i + 6), e.at(i + 9), averaged.at(i)});
  }
  s.add_matrix("m_results", rows, {"ATE", "ATT", "ATC"}, {"estimate", "sd", "lower", "upper", "n"});
}

// bart_machine_bcf depvar treatvar covariates [if] [in] [, propensity(varname) num_effect_trees(#) effect_alpha(#) effect_beta(#) effect_k(#) overlap_rule() overlap_cut(#)
// exclude_flagged level(#) generate(stub) name(name) options]: R's bart_machine_bcf()
void bcf() {
  Session& s = session();
  const std::string depvar = s.get("depvar"), treatment = s.get("secondvar");
  const Texts indepvars = s.words("indepvars"), factorvars = s.words("factorvars");
  const Options options = read_options(with({{"propensity", "word"}, {"num_effect_trees", "int"}, {"effect_alpha", "real"}, {"effect_beta", "real"}, {"effect_k", "real"},
                                             {"overlap_rule", "word"}, {"overlap_cut", "real"}, {"exclude_flagged", "flag"}, {"noimpute", "flag"}, {"level", "real"}, {"generate", "word"},
                                             {"name", "word"}, {"verbose", "flag"}, {"nowait", "flag"}}, COMMON));
  const std::string name = new_model_name(options), scores_variable = options.word("propensity", ""), stub = options.word("generate", "");
  if (indepvars.empty()) {
    throw Fail(102, "too few variables specified: give at least one covariate");
  }
  for (const std::string& v : {depvar, treatment}) {
    if (contains(indepvars, v)) {
      throw Fail(198, v + " is also a covariate");
    }
  }
  refuse_variables_with_nowait(options, "generate", "use predict after bart_machine_wait");
  // the results at the training observations, by the engine's names, in the new variables stub_<name>
  const Texts at_training = {"cate_mean", "cate_sd", "cate_lower", "cate_upper", "mu_0", "mu_1", "sd_factual", "sd_counterfactual", "flagged", "propensity"};
  Texts new_names;
  for (const std::string& what : at_training) {
    if (!stub.empty()) {
      new_names.push_back(stub + "_" + what);
    }
  }
  check_new_names(new_names);
  bart_options defaults;
  bart_bcf_options b;
  bart_bcf_options_default(&defaults, sizeof defaults, &b, sizeof b);
  b.num_effect_trees = options.integer("num_effect_trees", b.num_effect_trees);
  b.effect_alpha = options.number("effect_alpha", b.effect_alpha);
  b.effect_beta = options.number("effect_beta", b.effect_beta);
  b.effect_k = options.number("effect_k", b.effect_k);
  const std::string rule = options.word("overlap_rule", b.overlap_chisq != 0 ? "chisq" : "sd");
  if (rule != "sd" && rule != "chisq") {
    throw Fail(198, "overlap_rule() must be sd or chisq");
  }
  b.overlap_chisq = rule == "chisq" ? 1 : 0;
  b.overlap_cut = options.number("overlap_cut", b.overlap_cut);
  b.exclude_flagged = options.has("exclude_flagged") ? 1 : b.exclude_flagged;
  b.impute = options.has("noimpute") ? 0 : b.impute;
  if (options.has("level")) {
    b.conf_level = options.conf_level();
  }
  need_all(indepvars, {depvar, treatment, scores_variable}, factorvars);
  const std::vector<int> rows = estimation_rows();
  const Predictors x = predictors(indepvars, factorvars, rows);
  const Numbers y = response(depvar, rows), z = response(treatment, rows);
  if (y.empty()) {
    throw Fail(2000, "no observations");
  }
  const Numbers scores = scores_variable.empty() ? Numbers() : response(scores_variable, rows);
  b.propensity_scores = scores.empty() ? nullptr : scores.data();
  const Table table(x, false);
  const EngineOptions engine(options.engine, x.names, false, &defaults);
  if (options.has("verbose")) {
    say_text([&](char* buffer, std::size_t* bytes) { return bart_bcf_fit_messages(&b, buffer, bytes); });
  }
  auto fitted = std::make_shared<Fitted>();
  fitted->depvar = depvar;
  fitted->second = treatment;
  fitted->indepvars = indepvars;
  fitted->factorvars = factorvars;
  fitted->options = options.engine;
  fitted->num_rows = x.num_rows;
  fitted->data_mark = mark_of(x);
  fitted->conf_level = b.conf_level;
  if (options.has("nowait")) {
    keep_build(name, started([&](bart_build** to) { return bart_fit_bcf_start(table.get(), z.data(), y.data(), engine.get(), &b, options.threads(), to); }), fitted, options);
    return;
  }
  bart_bcf* out = nullptr;
  {
    Progress progress(options.log());
    check(bart_fit_bcf(table.get(), z.data(), y.data(), engine.get(), &b, options.threads(), &Progress::report, &progress, &out));
  }
  fitted->bcf.reset(out);
  say_fit_warning(*fitted);
  keep_model(name, fitted);
  bcf_results(name, *fitted, 100 * b.conf_level);
  if (!new_names.empty()) {
    bart_results* training = nullptr;
    check(bart_bcf_fit_results(out, &training));
    const Results r(training);
    Rows columns;
    for (const std::string& what : at_training) {
      columns.push_back(r[what.c_str()]);
    }
    std::vector<int> keep(rows.size());
    std::iota(keep.begin(), keep.end(), 0);
    new_variables(new_names, columns, keep, rows);
  }
}

// The build of the option name(), by default the name that bart_machine gives
Building& build_named(const Options& options) {
  const std::string name = new_model_name(options);
  const auto found = builds().find(name);
  if (found == builds().end()) {
    throw Fail(301, "no model " + name + " is being built: the option nowait of the commands that build a model begins one" + (models().count(name) > 0 ? "; the model of this name is complete already" : ""));
  }
  return found->second;
}

Results progress_of(const Building& b, bool convergence) {
  bart_results* now = nullptr;
  check(convergence ? bart_build_progress_convergence(b.build.get(), &now) : bart_build_progress(b.build.get(), &now));
  return Results(now);
}

// bart_machine_progress [, name(name) noconvergence]: R's function of this name
void build_progress() {
  Session& s = session();
  const Options options = read_options({{"name", "word"}, {"noconvergence", "flag"}}, false);
  const Results now = progress_of(build_named(options), !options.has("noconvergence"));
  say_text([&](char* buffer, std::size_t* bytes) { return bart_build_text(now.get(), 0, buffer, bytes); });
  const std::pair<const char*, const char*> numbers[] = {{"num_samples_completed", "num_samples_completed"}, {"num_samples", "num_samples"},
      {"progress", "progress"}, {"done", "done"}, {"stopped", "stopped"}, {"failed", "failed"}, {"time_elapsed_in_min", "time_elapsed_in_min"},
      {"time_remaining", "time_remaining_estimate"}, {"cross_validated", "cross_validated"}, {"sampling_error", "sampling_error"}, {"conv_num_rows", "convergence_num_rows"},
      {"conv_num_chains", "convergence_num_chains"}, {"conv_num_draws", "convergence_num_draws_per_chain"}, {"conv_every", "convergence_every"}};
  for (const auto& number : numbers) {
    s.set(number.first, now.has(number.second) ? now[number.second].at(0) : NONE);
  }
  // several models that belong together: a column for each
  const std::string later = " vs later";
  Texts models, quoted;
  for (std::string model : now.texts("models")) {
    if (model.size() > later.size() && model.compare(model.size() - later.size(), later.size(), later) == 0) {
      model = class_text(model.substr(0, model.size() - later.size())) + later;
    }
    models.push_back(model);
    quoted.push_back(model.find(' ') == std::string::npos ? model : "\"" + model + "\"");
  }
  const Numbers iterations = now["iterations"], each = now["num_iterations"];
  const std::size_t columns = std::max<std::size_t>(models.size(), 1), chains = iterations.size() / columns;
  s.add_matrix("m_iterations", across(columns_of(iterations, static_cast<int>(chains), static_cast<int>(columns))), numbered("chain", chains), models.empty() ? Texts{"iterations"} : models);
  s.set("models", join(quoted));
  s.set("num_iterations", models.empty() ? each.at(0) : NONE);
  if (!models.empty()) {
    s.add_matrix("m_num_iterations", {each}, {"iterations"}, models);
  }
  const Texts quantities = now.texts("convergence_quantity"), reason = now.texts("convergence_reason");
  s.set("has_convergence", quantities.empty() ? 0.0 : 1.0);
  s.set("conv_reason", reason.empty() ? "" : reason[0]);
  if (!quantities.empty()) {
    Texts names;
    for (const std::string& q : quantities) {
      names.push_back(q == "f(x)" ? "f_x" : q == "sigma^2" ? "sigsq" : q);
    }
    const Rows found = {now["convergence_rhat"], now["convergence_ess_bulk"], now["convergence_ess_tail"]};
    s.add_matrix("m_convergence", across(found), names, {"rhat", "ess_bulk", "ess_tail"});
  }
}

// bart_machine_stop [, name(name)]
void build_stop() {
  const Options options = read_options({{"name", "word"}}, false);
  int32_t was_running = 0;
  check(bart_build_stop(build_named(options).build.get(), &was_running));
  say_lines(bart_build_stop_text(was_running));
}

// bart_machine_wait [, name(name)]: which command posts the results of the build, by "wait"
void built_by() {
  Session& s = session();
  const Options options = read_options({{"name", "word"}}, false);
  s.set("builder", build_named(options).command);
  s.set("name", new_model_name(options));
}

// The model of a build that is done, for the commands that follow
void take_model(Building& b) {
  Fitted& fitted = *b.fitted;
  const bart_build* const build = b.build.get();
  int samples = 0;
  switch (bart_build_kind(build)) {
    case BART_OF_EXTENDED: {
      bart_extended* out = nullptr;
      check(bart_build_extended(build, &out));
      fitted.extended.reset(out);
      take_trees(fitted);
      if (b.by_cv) {  // which chose whether the noise varies
        bart_extended_options e;
        bart_extended_options_default(&e, sizeof e);
        fitted.num_variance_trees = fitted.heteroskedastic() ? b.options.integer("num_variance_trees", e.num_variance_trees) : -1;
      }
      break;
    }
    case BART_OF_MULTICLASS: {
      bart_multiclass* out = nullptr;
      check(bart_build_multiclass(build, &out));
      fitted.multiclass.reset(out);
      samples = bart_multiclass_num_samples(out);
      break;
    }
    case BART_OF_WRAPPER: {
      bart_wrapper* out = nullptr;
      check(bart_build_wrapper(build, &out));
      fitted.wrapper.reset(out);
      samples = bart_wrapper_num_samples(out);
      break;
    }
    case BART_OF_BCF: {
      bart_bcf* out = nullptr;
      check(bart_build_bcf(build, &out));
      fitted.bcf.reset(out);
      samples = bart_bcf_num_samples(out);
      break;
    }
    default: {  // also of a cross-validation that was stopped before it chose the kind, where this is the error
      bart_model* out = nullptr;
      check(bart_build_model(build, &out));
      fitted.model.reset(out);
      give_labels(fitted);
    }
  }
  const bart_model* const trees = fitted.trees();
  if (progress_of(b, false)["stopped"].at(0) != 0) {  // as in R, the commands that fit again use the chains and draws that the model has
    fitted.options.set("num_samples", Json(trees != nullptr ? static_cast<int>(bart_num_samples(trees)) : samples));
    if (trees != nullptr && fitted.options.has("num_chains")) {
      fitted.options.set("num_chains", Json(static_cast<int>(bart_num_chains(trees))));
    }
  }
  if (trees != nullptr) {
    illustrate(b.options, trees);
  }
  b.complete = true;
}

// built(name) of the commands that build a model, which bart_machine_wait calls: the model becomes that of its name and the current one. Break ends the waiting, not the build
void build_wait() {
  const Options options = read_options({{"name", "word"}}, false);
  Building& b = build_named(options);
  const std::string name = new_model_name(options);
  check(bart_build_wait(b.build.get(), -1, nullptr));
  if (!b.complete) {
    take_model(b);
    say_fit_warning(*b.fitted);
  }
  Fitted& fitted = *b.fitted;
  models()[name] = b.fitted;
  if (b.by_cv) {
    bart_results* tried = nullptr;
    check(bart_build_stats(b.build.get(), &tried));
    cv_results(b.options, Results(tried), fitted.options, {});
  }
  if (fitted.wrapper != nullptr) {
    wrapper_results(name, fitted);
  } else if (fitted.bcf != nullptr) {
    bcf_results(name, fitted, 100 * fitted.conf_level);
  } else {
    model_results(name, fitted);
  }
}

// The survival curves, the cumulative incidences (competing risks), the median survival time and the restricted mean survival time, of the observations and on average
void curves_of(const Fitted& fitted, const Options& options) {
  Session& s = session();
  const std::string kind = fitted.kind();
  const bool aft = fitted.extended != nullptr;  // at times() of a censored model
  const std::string stub = options.word("generate", "");
  if (options.has("draws") && stub.empty()) {
    throw Fail(198, "option draws needs option generate()");
  }
  const Numbers given = options.mine["times"].numbers();
  int num_times = static_cast<int>(given.size());
  if (!aft) {
    bart_results* of_model = nullptr;
    check(bart_wrapper_summary(fitted.wrapper.get(), &of_model));
    num_times = static_cast<int>(Results(of_model)["times"].size());
  }
  const int causes = kind == "competing_risks" ? bart_wrapper_num_roles(fitted.wrapper.get()) : 0;
  const int draws = aft ? bart_extended_num_samples(fitted.extended.get()) : bart_wrapper_num_samples(fitted.wrapper.get());
  // the new variables and the results that they hold: known before the work, so that names that are taken are refused
  std::vector<std::pair<std::string, Texts>> made;
  if (!stub.empty()) {
    const std::vector<std::pair<std::string, std::string>> parts = {{"mean", ""}, {"lower", "_l"}, {"upper", "_u"}};
    for (const auto& part : parts) {
      made.push_back({"survival_" + part.first, numbered(stub + "_s" + part.second, size(num_times))});
      Texts of_causes;
      for (int c = 1; c <= causes; c++) {
        const Texts of_cause = numbered(stub + "_i" + std::to_string(c) + part.second + "_", size(num_times));
        of_causes.insert(of_causes.end(), of_cause.begin(), of_cause.end());
      }
      if (causes > 0) {
        made.push_back({"incidence_" + part.first, of_causes});
      }
    }
    for (const char* one : {"median_estimate", "median_lower", "median_upper", "rmst_mean", "rmst_sd", "rmst_lower", "rmst_upper"}) {
      made.push_back({one, {stub + "_" + one}});
    }
    if (options.has("draws")) {
      made.push_back({"median", numbered(stub + "_median", size(draws))});
      made.push_back({"rmst", numbered(stub + "_rmst", size(draws))});
    }
  }
  Texts names;
  for (const auto& m : made) {
    names.insert(names.end(), m.second.begin(), m.second.end());
  }
  check_new_names(names);
  const NewData data = new_data(fitted);
  if (data.keep.empty()) {
    throw Fail(2000, "no observations");
  }
  const Table at(data.x, true);
  const int n = data.x.num_rows;
  if (options.has("verbose")) {
    say_text([&](char* buffer, std::size_t* bytes) {
      return aft ? bart_extended_new_data_warning(fitted.extended.get(), at.get(), buffer, bytes)
                 : bart_wrapper_new_data_warning(fitted.wrapper.get(), at.get(), buffer, bytes);
    });
  }
  const double horizon = options.number("rmst_horizon", NONE), conf_level = options.conf_level();
  bart_results* out = nullptr;
  check(aft ? bart_extended_aft_survival(fitted.extended.get(), at.get(), given.data(), num_times, options.has("nolog_scale") ? 0 : 1, horizon, conf_level,
                                         options.has("draws") ? 1 : 0, options.threads(), &out)
            : bart_wrapper_event_curves(fitted.wrapper.get(), at.get(), horizon, conf_level, options.threads(), &out));
  const Results r(out);
  const Numbers times = r["times"];
  s.set("has_matrix", 0.0);
  s.set("has_incidence", 0.0);
  if (size(num_times, std::max(causes, 1)) <= MATRIX_ROWS) {
    s.add_matrix("m_survival", across({times, r["average_survival_mean"], r["average_survival_lower"], r["average_survival_upper"]}), numbered("t", size(num_times)),
                 {"time", "mean", "lower", "upper"});
    s.set("has_matrix", 1.0);
    if (causes > 0) {
      const Numbers mean = r["average_incidence_mean"], lower = r["average_incidence_lower"], upper = r["average_incidence_upper"];
      Rows rows;
      Texts row_names;
      for (int c = 0; c < causes; c++) {
        for (int t = 0; t < num_times; t++) {
          const std::size_t i = size(t) + size(num_times, c);
          rows.push_back({static_cast<double>(c + 1), times[size(t)], mean[i], lower[i], upper[i]});
          row_names.push_back("c" + std::to_string(c + 1) + "_t" + std::to_string(t + 1));
        }
      }
      s.add_matrix("m_incidence", rows, row_names, {"cause", "time", "mean", "lower", "upper"});
      s.set("has_incidence", 1.0);
    }
  }
  s.add_matrix("m_rmst", {{r["average_rmst_mean"].at(0), r["average_rmst_sd"].at(0), r["average_rmst_lower"].at(0), r["average_rmst_upper"].at(0)}}, {"rmst"},
               {"mean", "sd", "lower", "upper"});
  s.set("rmst_horizon", r["rmst_horizon"].at(0));
  s.set("num_rows", static_cast<double>(n));
  s.set("num_times", static_cast<double>(num_times));
  if (!names.empty()) {
    Rows columns;
    for (const auto& m : made) {
      const Numbers all = r[m.first.c_str()];
      if (m.first.compare(0, 9, "survival_") != 0 && m.first.compare(0, 10, "incidence_") != 0) {
        for (const Numbers& c : columns_of(all, n, static_cast<int>(m.second.size()))) {
          columns.push_back(c);
        }
        continue;
      }
      const auto each = static_cast<std::ptrdiff_t>(size(num_times, n));  // times x observations, cause after cause
      for (auto from = all.begin(); from != all.end(); from += each) {
        const Numbers part(from, from + each);
        for (int t = 0; t < num_times; t++) {
          columns.push_back(row_of(part, t, num_times, n));
        }
      }
    }
    new_variables(names, columns, data.keep, data.rows);
  }
  say(format("Curves of %d observations at %d times%s; the averages are in r(survival)%s and r(rmst)", n, num_times, stub.empty() ? "" : (" in " + stub + "_...").c_str(),
             causes > 0 ? ", r(incidence)" : ""));
  say_skipped(data.skipped);
}

bool is_censored(const Fitted& fitted) { return fitted.extended != nullptr && bart_extended_is_censored(fitted.extended.get()) != 0; }

// bartmachine_curves [if] [in] [, rmst_horizon(#) level(#) generate(stub) draws verbose threads(#)]: after bart_machine_survival and bart_machine_competing_risks
void curves() {
  const Fitted& fitted = current(true);
  if (is_censored(fitted)) {
    throw Fail(198, "the survival curves of a censored model are those of bart_machine_aft_survival, times()");
  }
  if (fitted.kind() != "survival" && fitted.kind() != "competing_risks") {
    throw Fail(198, "bartmachine_curves is for the models of bart_machine_survival and bart_machine_competing_risks");
  }
  curves_of(fitted, read_options({{"rmst_horizon", "real"}, {"level", "real"}, {"generate", "word"}, {"draws", "flag"}, {"verbose", "flag"}, {"threads", "int"}}, false));
}

// bart_machine_aft_survival [if] [in], times(numlist) [nolog_scale rmst_horizon(#) level(#) generate(stub) draws verbose threads(#)]: R's function of this name,
// after bart_machine with censored() or y_upper()
void aft_survival() {
  const Fitted& fitted = current(true);
  if (!is_censored(fitted)) {
    throw Fail(198, "bart_machine_aft_survival is for the models of bart_machine with censored() or y_upper(); bartmachine_curves for those of bart_machine_survival");
  }
  const Options options = read_options({{"times", "reals"}, {"nolog_scale", "flag"}, {"rmst_horizon", "real"}, {"level", "real"}, {"generate", "word"}, {"draws", "flag"},
                                        {"verbose", "flag"}, {"threads", "int"}}, false);
  if (!options.has("times")) {
    throw Fail(198, "option times() is required: the times of the curves");
  }
  curves_of(fitted, options);
}

// bart_machine_hazard_ratio [if] [in], over(varname) [event(#) level(#) verbose threads(#)]: R's bart_machine_hazard_ratio(), the ratio of the average hazards
// of the observations where over() is 1 to those where it is 0, at each time of the grid and over the whole follow-up
void hazard_ratio() {
  Session& s = session();
  const Fitted& fitted = current(true);
  const std::string kind = fitted.kind();
  if (kind != "survival" && kind != "competing_risks") {
    throw Fail(198, "bart_machine_hazard_ratio is for the models of bart_machine_survival and bart_machine_competing_risks");
  }
  const Options options = read_options({{"over", "word"}, {"event", "int"}, {"level", "real"}, {"verbose", "flag"}, {"threads", "int"}}, false);
  const std::string over = options.word("over", "");
  if (over.empty()) {
    throw Fail(198, "option over() is required: the variable that is 1 for the observations of the numerator and 0 for those of the denominator");
  }
  const bart_wrapper* const w = fitted.wrapper.get();
  const int event = options.integer("event", 1), events = bart_wrapper_num_roles(w);
  if (event < 1 || event > events) {
    throw Fail(198, "event() must be between 1 and " + std::to_string(events));
  }
  need_all(fitted.indepvars, {over}, fitted.factorvars);
  const NewData data = new_data(fitted);
  std::vector<int> rows;
  for (const int i : data.keep) {
    rows.push_back(data.rows[size(i)]);
  }
  const Numbers side = numeric(over, rows);
  std::vector<int> of_one, of_zero;  // positions in data.x
  for (std::size_t i = 0; i < side.size(); i++) {
    if (side[i] != 0 && side[i] != 1) {  // a missing value too
      throw Fail(198, "the variable of over() must be 0 or 1 in every observation; leave others out with if");
    }
    (side[i] == 1 ? of_one : of_zero).push_back(static_cast<int>(i));
  }
  if (of_one.empty() || of_zero.empty()) {
    throw Fail(2000, "no observations with " + over + (of_one.empty() ? " = 1" : " = 0"));
  }
  const Predictors ones = data.x.at(of_one), zeros = data.x.at(of_zero);
  const Table at_1(ones, true), at_0(zeros, true);
  if (options.has("verbose")) {
    for (const Table* at : {&at_1, &at_0}) {
      say_text([&](char* buffer, std::size_t* bytes) { return bart_wrapper_new_data_warning(w, at->get(), buffer, bytes); });
    }
  }
  bart_results* of_model = nullptr;
  check(bart_wrapper_summary(w, &of_model));
  Numbers times = Results(of_model)["times"];
  bart_results* out = nullptr;
  check(bart_wrapper_hazard_ratio(w, at_1.get(), at_0.get(), event, options.conf_level(), options.threads(), &out));
  const Results r(out);
  const std::size_t num_times = times.size();
  Texts names = numbered("t", num_times);
  times.push_back(NONE);  // the last row: the whole follow-up
  names.emplace_back("average");
  const Rows table = across({times, r["mean"], r["median"], r["lower"], r["upper"]});
  s.set("has_matrix", 0.0);
  if (table.size() <= MATRIX_ROWS) {
    s.add_matrix("m_results", table, names, {"time", "estimate", "median", "lower", "upper"});
    s.set("has_matrix", 1.0);
  }
  s.set("estimate", table.back()[1]);
  s.set("median", table.back()[2]);
  s.set("lower", table.back()[3]);
  s.set("upper", table.back()[4]);
  s.set("level", 100 * options.conf_level());
  s.set("num_times", static_cast<double>(num_times));
  s.set("num_rows_1", static_cast<double>(of_one.size()));
  s.set("num_rows_0", static_cast<double>(of_zero.size()));
  say(format("Hazard ratio of event %d, %s = 1 (%d observations) to %s = 0 (%d), over the whole follow-up: %.4f", event, over.c_str(),
             static_cast<int>(of_one.size()), over.c_str(), static_cast<int>(of_zero.size()), table.back()[1]));
  say_skipped(data.skipped);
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

// using filename [, replace] of get_projection_weights, extract_raw_node_data and node_prediction_training_data: the path of a CSV file for results that are larger than a matrix; "": none
std::string table_path(const Options& options) {
  const std::string& given = session().get("file");
  if (given.empty()) {
    if (options.has("replace")) {
      throw Fail(198, "option replace needs using");
    }
    return "";
  }
  const std::string path = with_extension(given, ".csv");
  refuse_to_replace(path, options);
  return path;
}

void write_table(const std::string& path, const Texts& header, const Rows& rows) {
  std::string text = join(header, ",") + "\n";
  for (const Numbers& row : rows) {
    for (std::size_t j = 0; j < row.size(); j++) {
      text += (j > 0 ? "," : "") + (std::isnan(row[j]) ? std::string() : shortest(row[j]));
    }
    text += "\n";
  }
  write_file(path, text);
  session().set("file_out", path);
}

// The options and data with which investigate_var_importance and interaction_investigator fit models again: 20 trees unless they are given, as few trees make the
// features compete for the splits
Json few_trees(Json options) {
  if (!options.has("num_trees")) {
    options.set("num_trees", Json(20));
  }
  return options;
}

// type(): R's, splits (the default) or trees: whether the trees that use a feature are counted and not its splits
bool counts_trees(const Options& options) {
  const std::string type = options.word("type", "splits");
  if (type != "splits" && type != "trees") {
    throw Fail(198, "type() must be splits or trees");
  }
  return type == "trees";
}

int replicates_of(const Options& options, int otherwise, int least) {
  const int out = options.integer("num_replicates", otherwise);
  if (out < least) {
    throw Fail(198, "num_replicates() must be at least " + std::to_string(least));
  }
  return out;
}

// Of a model of three or more classes: R's investigate_var_importance(), which fits no other models but averages the shares of the forests
void importance_of_classes(Fitted& fitted, const Options& options) {
  Session& s = session();
  if (options.has("num_replicates") || !options.engine.members().empty()) {
    throw Fail(198, "after three or more classes only type() is allowed: the shares are averaged over the forests of the model, and no models are fitted again");
  }
  bart_results* out = nullptr;
  check(bart_multiclass_inclusion(fitted.multiclass.get(), counts_trees(options) ? 1 : 0, &out));
  const Results r(out);
  const Texts features = fitted.features();
  const Numbers mean = r["mean"], forests = r["forest_class"];
  Rows rows = columns_of(r["by_forest"], static_cast<int>(forests.size()), static_cast<int>(features.size()));  // forests x features: a row per feature here
  Texts names = {"mean"};
  for (const double k : forests) {
    names.push_back("class" + shortest(k + 1));  // its number in e(classes)
  }
  for (std::size_t j = 0; j < rows.size(); j++) {
    rows[j].insert(rows[j].begin(), mean[j]);
  }
  fitted.figures["investigate_var_importance"] = [=](int num_plot) {
    bart_figure* figure = nullptr;
    const auto p = static_cast<int32_t>(features.size());
    check(bart_plot_multiclass_var_importance(pointers(features).data(), mean.data(), p, num_plot < 0 ? p : num_plot, &figure));
    return figure;
  };
  s.add_matrix("m_importance", rows, features, names);
  s.set("replicated", 0.0);
  s.set("features", join(features));
}

// get_var_props_over_chain [, type(splits|trees) splitprobs]: R's function of this name, of the fitted model
void var_props() {
  Session& s = session();
  const Fitted& fitted = current_trees();
  const Options options = read_options({{"type", "word"}, {"splitprobs", "flag"}}, false);
  Rows columns = {inclusion_proportions(fitted.trees(), counts_trees(options))};
  Texts names = {"proportion"};
  if (options.has("splitprobs")) {  // the posterior means of the split probabilities of the sparse prior
    columns.emplace_back(columns[0].size());
    check(bart_split_probabilities(fitted.trees(), columns[1].data()));
    names.push_back("split_prob");
  }
  s.add_matrix("m_importance", across(columns), fitted.features(), names);
  s.set("features", join(fitted.features()));
}

// investigate_var_importance [if] [in] [, num_replicates(#) type(splits|trees) options]: R's function of this name
void importance() {
  Session& s = session();
  if (current(true).multiclass != nullptr) {
    importance_of_classes(current(true), read_options(with({{"num_replicates", "int"}, {"type", "word"}}, COMMON)));
    return;
  }
  Fitted& fitted = current_trees();
  const Options options = read_options(with({{"num_replicates", "int"}, {"type", "word"}}, COMMON));
  refuse_to_refit(fitted);
  const int replicates = replicates_of(options, 5, 2);
  const Json refit = few_trees(refit_options(fitted, options));
  const Training data = training_data(fitted, refit);
  const Table table(data.x, false);
  const EngineOptions engine(refit, data.x.names, data.classification);
  const auto ordinal = ordinal_response(fitted, data.y);  // null: a regression or classification
  const Texts features = ordinal != nullptr ? ordinal->features(table, engine) : features_of(table, engine);
  const int p = static_cast<int>(features.size());
  Numbers shares(size(replicates, p));
  if (ordinal != nullptr) {
    bart_results* out = nullptr;
    Progress progress(options.log());
    check(bart_ordinal_replicate_inclusion(table.get(), ordinal->levels(), ordinal->labels(), ordinal->count(), engine.get(), ordinal->e(), replicates,
                                           counts_trees(options) ? 1 : 0, options.threads(), &Progress::report, &progress, &out));
    shares = Results(out)["inclusion"];
  } else {
    Progress progress(options.log());
    check(bart_replicate_inclusion(table.get(), data.y.data(), engine.get(), replicates, counts_trees(options) ? 1 : 0, options.threads(), &Progress::report,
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
  fitted.figures["investigate_var_importance"] = [=](int num_plot) {
    bart_figure* out = nullptr;
    check(bart_plot_var_importance(pointers(features).data(), mean.data(), sd.data(), p, replicates, num_plot < 0 ? p : num_plot, &out));
    return out;
  };
  s.add_matrix("m_importance", rows, features, {"mean", "sd"});
  s.set("replicated", 1.0);
  s.set("features", join(features));
}

// interaction_investigator [if] [in] [, num_replicates(#) options]
void interactions() {
  Session& s = session();
  Fitted& fitted = current_trees();
  const Options options = read_options(with({{"num_replicates", "int"}}, COMMON));
  if (!options.has("num_replicates")) {
    if (!options.engine.members().empty()) {
      throw Fail(198, "options of the models need num_replicates(#), with which models are fitted again");
    }
    const Texts features = fitted.features();
    const int p = static_cast<int>(features.size());
    std::vector<int32_t> counts(size(p, p));
    check(bart_interaction_counts(fitted.trees(), counts.data()));
    s.add_matrix("m_mean", rows_of(counts, p, p), features, features);
    s.set("replicated", 0.0);
    s.set("features", join(features));
    return;
  }
  refuse_to_refit(fitted);
  const int replicates = replicates_of(options, 5, 2);
  const Json refit = few_trees(refit_options(fitted, options));
  const Training data = training_data(fitted, refit);
  const Table table(data.x, false);
  const EngineOptions engine(refit, data.x.names, data.classification);
  const auto ordinal = ordinal_response(fitted, data.y);  // null: a regression or classification
  const Texts features = ordinal != nullptr ? ordinal->features(table, engine) : features_of(table, engine);
  const int p = static_cast<int>(features.size());
  Numbers mean(size(p, p)), sd(size(p, p));
  if (ordinal != nullptr) {
    bart_results* out = nullptr;
    Progress progress(options.log());
    check(bart_ordinal_replicate_interactions(table.get(), ordinal->levels(), ordinal->labels(), ordinal->count(), engine.get(), ordinal->e(), replicates,
                                              options.threads(), &Progress::report, &progress, &out));
    const Results r(out);
    mean = r["mean"];
    sd = r["sd"];
  } else {
    Progress progress(options.log());
    check(bart_replicate_interactions(table.get(), data.y.data(), engine.get(), replicates, options.threads(), &Progress::report, &progress, mean.data(), sd.data()));
  }
  fitted.figures["interaction_investigator"] = [=](int num_plot) {
    bart_figure* out = nullptr;
    check(bart_plot_interactions(pointers(features).data(), mean.data(), sd.data(), p, replicates, num_plot < 0 ? 50 : num_plot, &out));
    return out;
  };
  s.add_matrix("m_mean", rows_of(mean, p, p), features, features);
  s.add_matrix("m_sd", rows_of(sd, p, p), features, features);
  s.set("replicated", 1.0);
  s.set("features", join(features));
}

// var_selection_by_permute [if] [in] [, num_replicates(#) num_permutations(#) num_trees(#) alpha(#) options]
void select() {
  Session& s = session();
  Fitted& fitted = current_or_ordinal();
  const Options options = read_options(with({{"num_replicates", "int"}, {"num_permutations", "int"}, {"num_trees", "int"}, {"alpha", "real"},
                                            {"verbose", "flag"}}, COMMON));
  Json refit = refit_options(fitted, options);
  refit.erase("num_trees");  // num_trees() is of the selection, not of the model
  const Training data = training_data(fitted, refit);
  const Table table(data.x, false);
  const EngineOptions engine(refit, data.x.names, data.classification);
  const auto ordinal = ordinal_response(fitted, data.y);  // null: a regression or classification
  const Texts features = ordinal != nullptr ? ordinal->features(table, engine) : features_of(table, engine);
  const int p = static_cast<int>(features.size());
  Numbers inclusion(size(p)), local(size(p)), global_se(size(p));
  double global_max = NONE;
  std::vector<int32_t> chosen(size(p, 3));
  say_permutations(options, options.integer("num_permutations", 100), options.number("alpha", 0.05));
  if (ordinal != nullptr) {
    bart_results* out = nullptr;
    Progress progress(options.log());
    check(bart_ordinal_select_variables(table.get(), ordinal->levels(), ordinal->labels(), ordinal->count(), engine.get(), ordinal->e(),
                                        options.integer("num_replicates", 10), options.integer("num_permutations", 100), options.integer("num_trees", 20),
                                        options.number("alpha", 0.05), options.threads(), &Progress::report, &progress, &out));
    const Results r(out);
    const Numbers flags = r["chosen"];
    inclusion = r["inclusion"];
    chosen.assign(flags.begin(), flags.end());
    local = r["local_cutoffs"];
    global_max = r["global_max_cutoff"].at(0);
    global_se = r["global_se_cutoffs"];
  } else {
    Progress progress(options.log());
    check(bart_select_variables_with_cutoffs(table.get(), data.y.data(), engine.get(), options.integer("num_replicates", 10), options.integer("num_permutations", 100),
                                             options.integer("num_trees", 20), options.number("alpha", 0.05), options.threads(), &Progress::report, &progress,
                                             inclusion.data(), chosen.data(), local.data(), &global_max, global_se.data()));
  }
  fitted.figures["var_selection_by_permute"] = [=](int num_plot) {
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

// var_selection_by_permute_cv [if] [in] [, k_folds(#) folds_vec(varname) genfolds(newvar) num_replicates(#) num_permutations(#) num_trees(#) alpha(#) num_trees_final(#)
// prob_rule_class(#) options]: R's var_selection_by_permute_cv(): the rule of var_selection_by_permute whose features predict best out of fold
void select_cv() {
  Session& s = session();
  const Fitted& fitted = current_or_ordinal();
  const Options options = read_options(with({{"k_folds", "int"}, {"folds_vec", "word"}, {"genfolds", "word"}, {"num_replicates", "int"}, {"num_permutations", "int"},
                                             {"num_trees", "int"}, {"alpha", "real"}, {"num_trees_final", "int"}, {"prob_rule_class", "real"}, {"verbose", "flag"}}, COMMON));
  check_new_names(options.has("genfolds") ? Texts{options.word("genfolds", "")} : Texts());
  Json refit = refit_options(fitted, options);
  refit.erase("num_trees");
  const Training data = training_data(fitted, refit, {options.word("folds_vec", "")});
  const std::vector<int> rows = estimation_rows();
  const Folds folds = folds_of(options, rows);
  const Table table(data.x, false);
  const EngineOptions engine(refit, data.x.names, data.classification);
  const auto ordinal = ordinal_response(fitted, data.y);  // null: a regression or classification
  const Texts features = ordinal != nullptr ? ordinal->features(table, engine) : features_of(table, engine);
  const int p = static_cast<int>(features.size()), permutations = options.integer("num_permutations", 100);
  const double alpha = options.number("alpha", 0.05);
  say_permutations(options, permutations, alpha);
  bart_results* out = nullptr;
  if (ordinal != nullptr) {
    Progress progress(options.log());
    check(bart_ordinal_select_variables_cv(table.get(), ordinal->levels(), ordinal->labels(), ordinal->count(), engine.get(), ordinal->e(), folds.data(), folds.count,
                                           options.integer("num_replicates", 5), permutations, options.integer("num_trees", 20), alpha,
                                           options.integer("num_trees_final", 50), options.threads(), &Progress::report, &progress, &out));
  } else {
    Progress progress(options.log());
    check(bart_select_variables_cv(table.get(), data.y.data(), engine.get(), folds.data(), folds.count, options.integer("num_replicates", 5), permutations,
                                   options.integer("num_trees", 20), alpha, options.integer("num_trees_final", 50), options.number("prob_rule_class", 0.5), options.threads(),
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

// The permutation test of cov_importance_test and linearity_test, with what they return and show; with linearity, y is the response and the
// null draws are the engine's sign flips of the residuals of its least-squares regression (bart_linearity_test), not permutations
void test_by_permutation(Fitted& fitted, const Options& options, const Json& refit, const Predictors& x, const Numbers& y, bool classification, const Texts& columns,
                         const std::string& title, bool linearity = false) {
  Session& s = session();
  const Table table(x, false);
  const EngineOptions engine(refit, x.names, classification);
  const bart_multiclass* const m = fitted.multiclass.get();  // null: a regression or classification
  if (m != nullptr && options.has("stop_alpha")) {
    throw Fail(198, "stop_alpha() is not for a response of three or more classes");
  }
  const auto ordinal = ordinal_response(fitted, y);
  std::vector<int32_t> numbers;
  for (const std::string& v : columns) {
    numbers.push_back(static_cast<int32_t>(std::find(x.names.begin(), x.names.end(), v) - x.names.begin()));
  }
  const int permutations = options.integer("num_permutations", 100);
  int32_t stop_after = 0, done = 0;
  if (options.has("stop_alpha")) {
    check(bart_permutation_stop_after(options.mine["stop_alpha"].number(), permutations, &stop_after));
  }
  Numbers fits(size(std::max(permutations, 1)));
  double fit_of_model = NONE, p_value = NONE;
  {
    Progress progress(options.log());
    if (m != nullptr) {  // with the method of the model, and its options
      const ResponseClasses classes = response_classes(fitted.depvar, estimation_rows(), y);
      if (classes.labels != class_labels(m)) {
        throw Fail(198, "the classes of " + fitted.depvar + " in these observations are not those of the model");
      }
      bart_multiclass_options method;
      bart_multiclass_options_default(&method, sizeof method);
      method.method = bart_multiclass_method(m);
      std::vector<int32_t> order(classes.labels.size());
      order.resize(size(bart_multiclass_class_order(m, order.data())));
      if (method.method == BART_MULTICLASS_SEQUENTIAL) {
        method.class_order = order.data();
        method.num_class_order = static_cast<int32_t>(order.size());
      } else if (method.method == BART_MULTICLASS_PROBIT) {
        method.reference_class = bart_multiclass_reference_class(m);
      }
      check(bart_multiclass_permutation_test(table.get(), classes.codes.data(), classes.pointers().data(), static_cast<int32_t>(classes.labels.size()), engine.get(),
                                             &method, numbers.empty() ? nullptr : numbers.data(), static_cast<int32_t>(numbers.size()), permutations,
                                             options.threads(), &Progress::report, &progress, &fit_of_model, fits.data(), &p_value));
      done = permutations;
    } else if (ordinal != nullptr) {
      check(bart_ordinal_permutation_test(table.get(), ordinal->levels(), ordinal->labels(), ordinal->count(), engine.get(), ordinal->e(),
                                          numbers.empty() ? nullptr : numbers.data(), static_cast<int32_t>(numbers.size()), permutations, stop_after, options.threads(),
                                          &Progress::report, &progress, &fit_of_model, fits.data(), &done, &p_value));
    } else if (linearity) {
      check(bart_linearity_test(table.get(), y.data(), engine.get(), permutations, stop_after, options.threads(), &Progress::report, &progress, &fit_of_model,
                                fits.data(), &done, &p_value));
    } else {
      check(bart_permutation_test_ex(table.get(), y.data(), engine.get(), numbers.empty() ? nullptr : numbers.data(), static_cast<int32_t>(numbers.size()),
                                     permutations, stop_after, options.threads(), &Progress::report, &progress, &fit_of_model, fits.data(), &done, &p_value));
    }
  }
  fits.resize(size(done));
  const int n = x.num_rows;
  const bool all = columns.empty(), of_classes = m != nullptr, of_levels = ordinal != nullptr;
  fitted.figures["cov_importance_test"] = [=](int) {
    bart_figure* out = nullptr;
    if (of_classes) {
      check(bart_plot_multiclass_permutation_test(fit_of_model, fits.data(), static_cast<int32_t>(fits.size()), p_value,
                                                  (all ? std::string("bartMachine omnibus test for covariate importance (multiclass)")
                                                       : "bartMachine test for importance of covariate(s): " + join(columns, ", ") + " (multiclass)").c_str(), &out));
      return out;
    }
    if (of_levels) {
      check(bart_plot_ordinal_permutation_test(fit_of_model, fits.data(), static_cast<int32_t>(fits.size()), p_value,
                                               all ? "bartMachine omnibus test for covariate importance" : "bartMachine test for importance of covariate(s)", &out));
      return out;
    }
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
  say(format("  %s of the model: %.4f", of_classes ? "multiclass Brier score" : of_levels ? "ranked probability score" : classification ? "share misclassified" : "pseudo R-squared", fit_of_model));
  say(format("  permutations: %d    p-value: %.4f", static_cast<int>(done), p_value));
}

// cov_importance_test [varlist] [if] [in] [, num_permutations(#) stop_alpha(#) options]
void permtest() {
  Fitted& any = current(true);
  Fitted& fitted = any.ordinal() ? any : current_or_classes();
  const Options options = read_options(with({{"num_permutations", "int"}, {"stop_alpha", "real"}}, COMMON));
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

// linearity_test [if] [in] [, num_permutations(#) stop_alpha(#) options]: R's linearity_test() of the response of the model on its predictors: a model of the
// residuals of the least-squares regression, compared with models of sign flips of them (bart_linearity_test)
void linearity() {
  Fitted& fitted = current();
  if (fitted.classification()) {
    throw Fail(198, "the linearity test is for regressions; the model is a classification");
  }
  const Options options = read_options(with({{"num_permutations", "int"}, {"stop_alpha", "real"}}, COMMON));
  const Json refit = refit_options(fitted, options);
  const Training data = training_data(fitted, refit);
  test_by_permutation(fitted, options, refit, data.x, data.y, false, {},
                      "Linearity test: sign-flip test of all predictors in a model of the residuals of the linear regression", true);
}

// ---- Convergence, nodes, weights

// bart_machine_convergence [if] [in] [, num_rows(#) rows(numlist) rhat_threshold(#) geweke_frac1(#) geweke_frac2(#) geweke_z_threshold(#) max_rows_shown(#) threads(#)]:
// R's bart_machine_convergence_diagnostics() and its print()
void convergence() {
  Session& s = session();
  const Fitted& fitted = current(true);
  if (fitted.model == nullptr && fitted.multiclass == nullptr && fitted.extended == nullptr) {
    throw Fail(198, "the model is a " + fitted.kind() + " model: the diagnostics are for the models of bart_machine");
  }
  const bart_multiclass* const classes = fitted.multiclass.get();  // null: a regression or classification
  const Options options = read_options({{"num_rows", "int"}, {"rows", "ints"}, {"rhat_threshold", "real"}, {"geweke_frac1", "real"}, {"geweke_frac2", "real"},
                                        {"geweke_z_threshold", "real"}, {"max_rows_shown", "int"}, {"threads", "int"}}, false);
  // 0 for a loaded model; the engine refuses a loaded multiclass model, which has no record of its chains
  const int num_fitted = classes != nullptr ? std::max(fitted.num_rows, 0) : bart_num_rows(fitted.trees());
  Predictors x;
  std::unique_ptr<Table> training;
  if (num_fitted > 0 && options.integer("num_rows", 50) != 0) {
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
  const int count = !chosen.empty() ? static_cast<int>(chosen.size()) : options.integer("num_rows", training == nullptr ? 0 : 50);
  if (count > 0 && training == nullptr) {
    throw Fail(198, "num_rows() needs the training data, which a model loaded from a file does not have");
  }
  bart_results* out = nullptr;
  const auto diagnose = [&](auto f, const auto* model) {
    check(f(model, training == nullptr ? nullptr : training->get(), count, chosen.empty() ? nullptr : chosen.data(), options.number("rhat_threshold", 1.01),
            options.number("geweke_frac1", 0.1), options.number("geweke_frac2", 0.5), options.number("geweke_z_threshold", 1.96), options.threads(), &out));
  };
  if (classes != nullptr) {
    diagnose(bart_multiclass_convergence_diagnostics, classes);
  } else if (fitted.extended != nullptr) {  // f(x) of the whole model, with the linear part and the random intercepts
    diagnose(bart_extended_convergence_diagnostics, fitted.extended.get());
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
      const int quantity = static_cast<int>(columns[0][i]);  // 3 and, of a multiclass model, 4: at a row; 5: the variance of random intercepts
      stripe.push_back((quantity == 5 ? "tau_sq" : quantity >= 3 ? "row" + shortest(columns[1][i]) : labels[quantity]) + of_class[i]);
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
  const int max_rows_shown = options.integer("max_rows_shown", 10);
  say_text([&](char* buffer, std::size_t* bytes) {
    return classes != nullptr ? bart_multiclass_convergence_text(classes, r.get(), max_rows_shown, buffer, bytes)
                              : bart_convergence_text(r.get(), max_rows_shown, buffer, bytes);
  });
}

// extract_raw_node_data [if] [in] [, g(#)]: R's extract_raw_node_data(g = #), a row per node of the trees of posterior sample #; with the training data (the
// estimation sample) the numbers of records and the posterior moments of the leaves
void nodes() {
  Session& s = session();
  const Fitted& fitted = current();
  const Options options = read_options({{"g", "int"}, {"replace", "flag"}}, false);
  const std::string path = table_path(options);
  const int sample = options.integer("g", 1), draws = bart_num_samples(fitted.model.get());
  if (sample < 1 || sample > draws) {
    throw Fail(198, "g() must be between 1 and " + std::to_string(draws));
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
  if (path.empty() && size(count) > MATRIX_ROWS) {
    throw Fail(198, format("the trees of the sample have %d nodes, more than a matrix holds (%d): write them to a file with using", count, static_cast<int>(MATRIX_ROWS)));
  }
  for (int i = 1; i <= count; i++) {
    stripe.push_back("n" + std::to_string(i));
  }
  const Numbers is_leaf = r["is_leaf"];
  const int leaves = static_cast<int>(std::accumulate(is_leaf.begin(), is_leaf.end(), 0.0));
  s.set("has_matrix", path.empty() ? 1.0 : 0.0);
  s.set("file_out", "");
  if (path.empty()) {
    s.add_matrix("m_nodes", across(columns), stripe, names);
  } else {
    write_table(path, names, across(columns));
  }
  s.set("num_nodes", static_cast<double>(count));
  s.set("num_leaves", static_cast<double>(leaves));
  s.set("sample", static_cast<double>(sample));
  s.set("with_data", training == nullptr ? 0.0 : 1.0);
  say(format("Nodes of the trees of posterior sample %d: %d (%d leaves) in ", sample, count, leaves) + (path.empty() ? "r(nodes)" : path) +
      (training != nullptr ? "" : "; without the training data, no numbers of records or posterior moments"));
}

// get_projection_weights [if] [in] [, regression_kludge threads(#)]: R's get_projection_weights(): the weight of every training observation (the estimation sample)
// in the prediction at each observation of if and in; regression_kludge: R's regression_kludge
void weights() {
  Session& s = session();
  const Fitted& fitted = current();
  if (fitted.num_rows <= 0 || s.get("esample").empty()) {
    throw Fail(198, "the projection weights need the training data: the estimation sample of a fit in this session");
  }
  const Options options = read_options({{"regression_kludge", "flag"}, {"replace", "flag"}, {"threads", "int"}}, false);
  const std::string path = table_path(options);
  const bool scaled = options.has("regression_kludge");
  need_all(fitted.indepvars, {s.get("esample"), scaled ? fitted.depvar : ""}, fitted.factorvars);
  const Predictors x = predictors_of(fitted, s.selected(s.get("esample"))), x_new = predictors_of(fitted, estimation_rows());
  if (x.num_rows != fitted.num_rows) {
    throw Fail(198, "the estimation sample changed since the fit");
  }
  const int rows = x_new.num_rows, n = x.num_rows;
  if (path.empty() && (size(rows) > MATRIX_ROWS || size(n) > MATRIX_ROWS)) {
    throw Fail(198, format("r(weights) would have more than %d rows or columns: write the weights to a file with using", static_cast<int>(MATRIX_ROWS)));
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
  s.set("has_matrix", path.empty() ? 1.0 : 0.0);
  s.set("file_out", "");
  if (path.empty()) {
    s.add_matrix("m_weights", rows_of(w, rows, n), numbered("r", size(rows)), numbered("t", size(n)));
  } else {
    write_table(path, numbered("t", size(n)), rows_of(w, rows, n));
  }
  s.set("num_rows", static_cast<double>(rows));
  say(format("Projection weights of %d training observations at %d observations in ", n, rows) + (path.empty() ? "r(weights)" : path));
}

// node_prediction_training_data [if] [in] [using file] [, sample(#) same tree(#) generate(stub) replace]: the leaf that each observation of if and in reaches in every tree of a posterior sample
// and, with same, which training observations (the estimation sample) are in the same leaf, R's node_prediction_training_data_indices(). That comes from the
// leaves and not from bart_same_leaf(), which gives all samples at once: hundreds of times the memory.
void leaves() {
  Session& s = session();
  const Fitted& fitted = current();
  const Options options = read_options({{"sample", "int"}, {"same", "flag"}, {"tree", "int"}, {"generate", "word"}, {"replace", "flag"}}, false);
  const std::string path = table_path(options);
  const bart_model* const model = fitted.model.get();
  const int sample = options.integer("sample", 1), draws = bart_num_samples(model), trees = bart_num_trees(model), tree = options.integer("tree", 0);
  if (sample < 1 || sample > draws) {
    throw Fail(198, "sample() must be between 1 and " + std::to_string(draws));
  }
  const bool same = options.has("same");
  if (options.has("tree") && (!same || tree < 1 || tree > trees)) {
    throw Fail(198, "tree() goes with same, and must be between 1 and " + std::to_string(trees));
  }
  if (!path.empty() && !same) {
    throw Fail(198, "using goes with same: generate() keeps the leaves themselves");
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
  s.set("file_out", "");
  if (same) {
    const Predictors x = predictors_of(fitted, s.selected(s.get("esample")));
    if (x.num_rows != fitted.num_rows) {
      throw Fail(198, "the estimation sample changed since the fit");
    }
    const std::size_t training = size(x.num_rows);
    if (path.empty() && (n > MATRIX_ROWS || training > MATRIX_ROWS)) {
      throw Fail(198, format("r(same_leaf) would have more than %d rows or columns: write it to a file with using", static_cast<int>(MATRIX_ROWS)));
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
    if (path.empty()) {
      s.add_matrix("m_same", shared, numbered("r", n), numbered("t", training));
      s.set("has_same", 1.0);
    } else {
      write_table(path, numbered("t", training), shared);
    }
  }
  s.set("sample", static_cast<double>(sample));
  s.set("num_rows", static_cast<double>(n));
  s.set("num_trees", static_cast<double>(trees));
  if (!stub.empty()) {
    new_variables(new_names, of_new, data.keep, data.rows);
  }
  say(format("The leaves of %d observations in the %d trees of posterior sample %d", static_cast<int>(n), trees, sample) + (path.empty() ? "" : "; those shared with the training observations in " + path));
  say_skipped(data.skipped);
}

// dummify_data varlist [if] [in], generate(stub) [use_missing_data missing_indicators factor_orders(#)]: R's dummify_data(): the model matrix that the trees of a
// model of these predictors split on, a new variable per feature, labelled with its name
void dummify() {
  Session& s = session();
  const Texts indepvars = s.words("indepvars"), factorvars = s.words("factorvars");
  const Options options = read_options({{"generate", "word"}, {"use_missing_data", "flag"}, {"missing_indicators", "flag"}, {"factor_orders", "int"}}, false);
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

// The points of the grid of k_fold_cv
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
    if (options.has(name + "_cvs")) {
      std::vector<Numbers> values;
      for (const double v : options.mine[name + "_cvs"].numbers()) {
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

// k_fold_cv [if] [in] [, k_cvs() q_cvs() nu_cvs() nu_q_cvs() alpha_cvs() num_trees_cvs() k_folds(#) folds_vec(varname) genfolds(newvar) loss_function() prob_rule_class(#)
// generate(stub) pointwise_log_density(stub) heteroskedastic num_variance_trees(#) variance_prior_sd(#) summarize_posterior_via(name) options]: R's k_fold_cv() at every point
void cv() {
  Session& s = session();
  const Fitted& fitted = current(true).ordinal() ? current(true) : current_or_log();
  const std::vector<std::pair<std::string, std::string>> in_grid = {{"k", "k"}, {"q", "q"}, {"nu", "nu"}, {"alpha", "alpha"}, {"num_trees", "num_trees"}};  // Stata's, the engine's
  Kinds own = with({{"nu_q_cvs", "reals"}, {"k_folds", "int"}, {"folds_vec", "word"}, {"genfolds", "word"}, {"generate", "word"}, {"loss_function", "word"},
                    {"prob_rule_class", "real"}, {"pointwise_log_density", "word"}, {"heteroskedastic", "flag"}, {"num_variance_trees", "int"},
                    {"variance_prior_sd", "real"}, {"summarize_posterior_via", "word"}}, COMMON);
  for (const auto& g : in_grid) {
    own[g.first + "_cvs"] = g.first == "num_trees" ? "ints" : "reals";
  }
  const Options options = read_options(own);
  Grid grid;  // every combination, the first option slowest
  if (options.has("nu_q_cvs")) {
    // pairs of nu and q, as R's nu_q_cvs, in R's order: alpha slowest, then k, the pairs, the trees
    const Numbers pairs = options.mine["nu_q_cvs"].numbers();
    if (pairs.size() % 2 != 0 || options.has("nu_cvs") || options.has("q_cvs")) {
      throw Fail(198, "nu_q_cvs() takes pairs of nu and q, and not together with nu_cvs() or q_cvs()");
    }
    grid.add(options, "alpha");
    grid.add(options, "k");
    std::vector<Numbers> values;
    for (std::size_t j = 0; j < pairs.size(); j += 2) {
      values.push_back({pairs[j], pairs[j + 1]});
    }
    grid.combine({"nu", "q"}, values);
    grid.add(options, "num_trees");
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
  const Numbers k = grid.column("k"), q = grid.column("q"), nu = grid.column("nu"), alpha = grid.column("alpha"), trees_given = grid.column("num_trees");
  const std::vector<int32_t> trees(trees_given.begin(), trees_given.end());
  const auto pointer = [](const auto& v) { return v.empty() ? nullptr : v.data(); };
  const int num_points = static_cast<int>(grid.points.size());
  const bart_grid engine_grid = {num_points, pointer(k), pointer(q), pointer(nu), pointer(alpha), pointer(trees)};

  const bool classification = fitted.classification(), of_levels = fitted.ordinal();
  if (of_levels && (!nu.empty() || !q.empty())) {
    throw Fail(198, "an ordinal model has no nu and q: the grid can have k, alpha and num_trees");
  }
  const int num_levels = of_levels ? bart_extended_num_labels(fitted.extended.get()) : 1;
  const int32_t loss_code = loss_of(options, classification, of_levels);
  const std::string loss = options.word("loss_function", of_levels ? "rps" : classification ? "brier" : refit.has("quantile") ? "check_loss" : "rmse");
  const bool of_density = loss_code == BART_LOSS_LOG_DENSITY;
  // the option makes the models heteroskedastic, and those after a heteroskedastic model are
  if (options.has("heteroskedastic") && (classification || of_levels)) {
    throw Fail(198, "option heteroskedastic is for regressions");
  }
  const int32_t via = summary_of(options);
  if (via != BART_SUMMARIZE_VIA_MEAN && (classification || of_levels)) {
    throw Fail(198, "option summarize_posterior_via() is for regressions");
  }
  const bool heteroskedastic = options.has("heteroskedastic") || fitted.heteroskedastic();
  for (const char* of_forest : {"num_variance_trees", "variance_prior_sd"}) {
    if (options.has(of_forest) && !heteroskedastic) {
      throw Fail(198, std::string("option ") + of_forest + "() needs option heteroskedastic");
    }
  }
  if (fitted.heteroskedastic() && fitted.num_variance_trees < 0 && !options.has("num_variance_trees")) {
    throw Fail(198, "the file of the model does not say how many trees its variance has: give the option num_variance_trees()");
  }
  bart_extended_options e;
  bart_extended_options_default(&e, sizeof e);
  e.heteroskedastic = 1;
  e.num_variance_trees = options.integer("num_variance_trees", fitted.num_variance_trees < 0 ? e.num_variance_trees : fitted.num_variance_trees);
  if (fitted.heteroskedastic()) {  // its own prior, which its summary has if it is not the default
    bart_results* values = nullptr;
    check(bart_extended_summary_values(fitted.extended.get(), &values));
    const Results of_model(values);
    if (bart_results_index(of_model.get(), "variance_prior_sd") >= 0) {
      e.variance_prior_sd = of_model["variance_prior_sd"].at(0);
    }
  }
  e.variance_prior_sd = options.number("variance_prior_sd", e.variance_prior_sd);
  const std::string foldvar = options.word("folds_vec", ""), stub = options.word("generate", ""), density_stub = options.word("pointwise_log_density", "");
  if (!density_stub.empty() && !of_density) {
    throw Fail(198, "option pointwise_log_density() needs loss_function(log_density)");
  }
  Texts new_names = stub.empty() ? Texts() : numbered(stub, size(num_points, num_levels));
  if (options.has("genfolds")) {
    new_names.push_back(options.word("genfolds", ""));
  }
  if (!density_stub.empty()) {
    const Texts more = numbered(density_stub, size(num_points, 1));
    new_names.insert(new_names.end(), more.begin(), more.end());
  }
  check_new_names(new_names);
  const Training data = training_data(fitted, refit, {foldvar});
  const std::vector<int> rows = estimation_rows();
  const Folds folds = folds_of(options, rows);
  const Table table(data.x, false);
  const EngineOptions engine(refit, data.x.names, classification);
  const int n = data.x.num_rows;
  const auto ordinal = ordinal_response(fitted, data.y);
  bart_results* out = nullptr;
  if (ordinal != nullptr) {
    Progress progress(options.log());
    check(bart_ordinal_k_fold_cv(table.get(), ordinal->levels(), ordinal->labels(), ordinal->count(), engine.get(), ordinal->e(), &engine_grid, folds.data(), folds.count,
                                 loss_code, options.threads(), &Progress::report, &progress, &out));
  } else {
    Progress progress(options.log());
    check(bart_k_fold_cv_via(table.get(), data.y.data(), engine.get(), heteroskedastic ? &e : nullptr, &engine_grid, folds.data(), folds.count, loss_code,
                             options.number("prob_rule_class", 0.5), via, options.threads(), &Progress::report, &progress, &out));
  }
  const Results r(out);
  say_unreliable_means(r, size(n));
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
  Texts errors = of_levels              ? Texts{"misclassification_error", "ranked_probability_score", "brier_score", "log_loss"}
                       : classification ? Texts{"misclassification_error", "brier_score", "log_loss"} : !std::isnan(engine.get()->quantile) ? Texts{"check_loss", "PseudoR1", "share_below"} : Texts{"L1_err", "L2_err", "rmse", "PseudoRsq"};
  if (of_density) {
    errors.push_back("log_density");
  }
  Rows by_error;
  for (const std::string& name : errors) {
    by_error.push_back(r[name.c_str()]);
  }
  s.add_matrix("m_errors", across(by_error), row_names, errors);
  s.set("has_confusion", 0.0);
  const std::size_t num_shown = of_levels ? static_cast<std::size_t>(num_levels) : 2, side = num_shown + 1;
  if ((classification || of_levels) && losses.size() * side <= MATRIX_ROWS) {
    Texts shown;
    if (of_levels) {
      for (int k = 0; k < num_levels; k++) {
        shown.push_back(class_text(ordinal->labels()[k]));
      }
    } else {
      shown = names_of_two(fitted);
    }
    const Numbers all = r["confusion_matrix"];  // side x side num_points
    Rows confusion;
    Texts names, column_names;
    for (std::size_t j = 0; j < losses.size(); j++) {
      for (std::size_t row = 0; row < side; row++) {
        confusion.emplace_back();
        for (std::size_t column = 0; column < side; column++) {
          confusion.back().push_back(all[row + side * column + side * side * j]);
        }
        names.push_back("p" + std::to_string(j + 1) + "_" + (row < num_shown ? "actual_" + shown[row] : "error"));
      }
    }
    for (const std::string& name : shown) {
      column_names.push_back("predicted_" + name);
    }
    column_names.push_back("error");
    s.add_matrix("m_confusion", confusion, names, column_names);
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
    Rows columns = stub.empty() ? Rows() : columns_of(r[of_levels ? "phat" : "y_hat"], n, num_points * num_levels);
    if (options.has("genfolds")) {
      columns.push_back(r["folds"]);
    }
    if (!density_stub.empty()) {
      const Rows densities = columns_of(r["pointwise_log_density"], n, num_points);
      columns.insert(columns.end(), densities.begin(), densities.end());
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

// rmse_by_num_trees [if] [in] [, num_trees(numlist) num_replicates(#) in_sample holdout_share(#) options]
void rmse() {
  Session& s = session();
  Fitted& fitted = current();
  const Options options = read_options(with({{"num_trees", "ints"}, {"num_replicates", "int"}, {"in_sample", "flag"}, {"holdout_share", "real"}}, COMMON));
  if (fitted.classification()) {
    throw Fail(198, "the RMSE by number of trees is for regressions; the model is a classification");
  }
  Json refit = refit_options(fitted, options);
  refit.erase("num_trees");
  const Numbers given = options.has("num_trees") ? options.mine["num_trees"].numbers() : Numbers{5, 10, 20, 30, 40, 50, 100, 150, 200};
  const std::vector<int32_t> counts(given.begin(), given.end());
  const int replicates = replicates_of(options, 4, 1), num_counts = static_cast<int>(counts.size());
  const bool in_sample = options.has("in_sample");
  const Training data = training_data(fitted, refit);
  const Table table(data.x, false);
  const EngineOptions engine(refit, data.x.names, false);
  Numbers rmses(size(replicates, num_counts));
  {
    Progress progress(options.log());
    check(bart_rmse_by_num_trees(table.get(), data.y.data(), engine.get(), counts.data(), num_counts, replicates, in_sample ? 1 : 0, options.number("holdout_share", 0.3),
                                 options.threads(), &Progress::report, &progress, rmses.data()));
  }
  fitted.figures["rmse_by_num_trees"] = [=](int) {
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

using Figures = std::vector<FigurePointer>;

Drawing& pending() {
  static auto* const drawing = new Drawing;
  return *drawing;
}

// Prepares the commands that draw the figures
void draw_parts(const Figures& parts, const std::string& name, int columns) {
  std::vector<Json> descriptions;
  for (const FigurePointer& part : parts) {
    descriptions.push_back(Json::parse(description_of(part.get())));
  }
  pending() = draw(descriptions, name, columns, session().stata_version() >= 15);  // opacity needs Stata 15
  session().set("num_commands", static_cast<double>(pending().commands.size()));
}

// num_values x draws as draws x num_values
Numbers across_draws(const Numbers& x, int num_values, int draws) {
  Numbers out(x.size());
  const auto v = static_cast<std::size_t>(num_values), d = static_cast<std::size_t>(draws);
  for (std::size_t i = 0; i < v; i++) {
    for (std::size_t t = 0; t < d; t++) {
      out[t + d * i] = x[i + v * t];
    }
  }
  return out;
}

// pd_plot feature [if] [in] [, values(numlist) level(#) noplot name(name) threads(#)]: R's pd_plot(), with its figure
void pd() {
  Session& s = session();
  Fitted& any = current(true);
  Fitted& fitted = any.ordinal() ? any : current_or_classes();
  const bart_model* const model = fitted.model.get();
  const bart_multiclass* const m = fitted.multiclass.get();  // null: a regression or classification
  const Options options = read_options({{"values", "reals"}, {"level", "real"}, {"noplot", "flag"}, {"name", "word"}, {"threads", "int"}}, false);
  const std::string feature = s.get("feature");
  const bart_extended* const ordinal = fitted.ordinal() ? fitted.extended.get() : nullptr;
  Texts features = fitted.features();
  for (int j = 0; ordinal != nullptr && j < bart_extended_num_linear_covariates(ordinal); j++) {
    features.push_back(bart_extended_linear_covariate(ordinal, j));
  }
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
  const int num_values = static_cast<int>(values.size()), draws = ordinal != nullptr ? bart_extended_num_samples(ordinal)
                                                                        : m != nullptr     ? bart_multiclass_num_samples(m)
                                                                                           : bart_num_samples(model);
  Texts classes;
  if (m != nullptr) {
    for (const std::string& label : class_labels(m)) {
      classes.push_back(class_text(label));
    }
  }
  for (int k = 0; ordinal != nullptr && k < bart_extended_num_labels(ordinal); k++) {
    classes.push_back(class_text(bart_extended_label(ordinal, k)));
  }
  const bool by_class = !classes.empty();
  const auto number = static_cast<int32_t>(found - features.begin()), num_classes = static_cast<int32_t>(classes.size());
  Numbers averages(size(num_values, draws) * size(std::max(num_classes, 1)));
  s.set("has_latent", 0.0);
  if (ordinal != nullptr) {
    bart_results* out = nullptr;
    check(bart_ordinal_partial_dependence(ordinal, at.get(), number, values.data(), num_values, options.threads(), &out));
    const Results r(out);
    averages = r["averages"];
    Rows rows;  // the latent mean, whose larger values mean higher values of the response
    const Numbers latent = r["latent"], means = average_columns(across_draws(latent, num_values, draws), draws, num_values);
    for (std::size_t i = 0; i < values.size(); i++) {
      rows.push_back({values[i], means[i]});
    }
    if (values.size() <= MATRIX_ROWS) {
      s.add_matrix("m_latent", rows, numbered("v", values.size()), {"value", "mean"});
      s.set("has_latent", 1.0);
    }
  } else {
    check(m != nullptr ? bart_multiclass_partial_dependence(m, at.get(), number, values.data(), num_values, options.threads(), averages.data())
                     : bart_partial_dependence(model, at.get(), number, values.data(), num_values, options.threads(), averages.data()));
  }
  const bool classification = fitted.classification();
  const MakeFigure figure = [=](int) {
    bart_figure* out = nullptr;
    if (num_classes > 0) {  // a panel per class
      check(bart_plot_multiclass_partial_dependence(values.data(), num_values, averages.data(), draws, pointers(classes).data(), num_classes, conf_level,
                                                    feature.c_str(), &out));
      return out;
    }
    check(bart_plot_partial_dependence(values.data(), num_values, averages.data(), draws, conf_level, feature.c_str(), classification ? 1 : 0, &out));
    return out;
  };
  // the numbers of the figure, which the engine computed: the values, the mean and the ends of the interval
  Figures parts;
  parts.emplace_back(figure(-1));
  const Json description = Json::parse(description_of(parts[0].get()));
  Rows columns(by_class ? 5 : 4);  // value, mean, lower, upper and, of three or more classes, the number of the class in e(classes)
  Texts row_names;
  const std::vector<Json>& panels = description["panels"].items();
  for (std::size_t k = 0; k < panels.size(); k++) {
    Rows its(4);
    for (const Json& layer : panels[k]["layers"].items()) {
      if (layer["type"].text() == "ribbon") {
        its[0] = layer["x"].numbers();
        its[2] = layer["y"].numbers();
        its[3] = layer["y_end"].numbers();
      } else if (layer["type"].text() == "points") {
        its[1] = layer["y"].numbers();
      }
    }
    if (its[0].empty() || its[1].size() != its[0].size()) {
      throw Fail(198, "the figure of the partial dependence is not as this version expects (a bug: please report it)");
    }
    if (by_class) {
      its.emplace_back(its[0].size(), static_cast<double>(k + 1));
    }
    for (std::size_t j = 0; j < its.size(); j++) {
      columns[j].insert(columns[j].end(), its[j].begin(), its[j].end());
    }
    for (std::size_t i = 1; i <= its[0].size(); i++) {
      row_names.push_back("v" + std::to_string(i) + (by_class ? "_" + classes.at(k) : ""));
    }
  }
  if (row_names.size() > MATRIX_ROWS) {
    throw Fail(198, format("r(pd) would have more than %d rows: give fewer values", static_cast<int>(MATRIX_ROWS)));
  }
  Texts column_names = {"value", "mean", "lower", "upper"};
  if (by_class) {
    column_names.push_back("class");
  }
  s.add_matrix("m_pd", across(columns), row_names, column_names);
  s.set("feature_out", feature);
  s.set("num_values", static_cast<double>(num_values));
  s.set("level", percent);
  s.set("num_commands", 0.0);
  if (!options.has("noplot")) {
    draw_parts(parts, options.word("name", "bartmachine"), 1);
  }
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

// bart_machine_save using filename [, replace]
void save() {
  Session& s = session();
  const Fitted& fitted = current(true);
  const Options options = read_options({{"replace", "flag"}}, false);
  const std::string path = with_extension(s.get("file"), ".bart");
  refuse_to_replace(path, options);
  write_file(path, fitted.model != nullptr        ? bytes_of(fitted.model.get(), bart_serialize)
                   : fitted.multiclass != nullptr ? bytes_of(fitted.multiclass.get(), bart_multiclass_serialize)
                   : fitted.extended != nullptr   ? bytes_of(fitted.extended.get(), bart_extended_serialize)
                   : fitted.bcf != nullptr        ? bytes_of(fitted.bcf.get(), bart_bcf_serialize)
                                                  : bytes_of(fitted.wrapper.get(), bart_wrapper_serialize));
  // The model file is the engine's and is read by its packages for every language. It holds the names of the classes, but neither the values of
  // the response that they stand for nor which Stata variable was what, so these are written beside it.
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
  beside.set("idvar", Json(fitted.id));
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
  if (status == BART_OK && kind >= BART_KIND_MULTICLASS_SEQUENTIAL && kind <= BART_KIND_MULTICLASS_LOGIT) {
    bart_multiclass* m = nullptr;
    status = bart_multiclass_deserialize(bytes, file.size(), &m);
    fitted.multiclass.reset(m);
    for (int j = 0; status == BART_OK && j < bart_multiclass_num_columns(m); j++) {
      column(bart_multiclass_column_name(m, j), bart_multiclass_column_num_levels(m, j));
    }
  } else if (status == BART_OK && kind >= BART_KIND_CAUSAL && kind <= BART_KIND_COUNT) {
    bart_wrapper* w = nullptr;
    status = bart_wrapper_deserialize(bytes, file.size(), &w);
    fitted.wrapper.reset(w);
    for (int j = 0; status == BART_OK && j < bart_wrapper_num_columns(w); j++) {
      column(bart_wrapper_column_name(w, j), bart_wrapper_column_num_levels(w, j));
    }
  } else if (status == BART_OK && kind == BART_KIND_BCF) {
    bart_bcf* m = nullptr;
    status = bart_bcf_deserialize(bytes, file.size(), &m);
    fitted.bcf.reset(m);
    for (int j = 0; status == BART_OK && j < bart_bcf_num_columns(m); j++) {
      column(bart_bcf_column_name(m, j), bart_bcf_column_num_levels(m, j));
    }
  } else if (status == BART_OK && kind >= BART_KIND_LINEAR_PART && kind <= BART_KIND_NONPARAMETRIC_ERRORS) {
    bart_extended* m = nullptr;
    status = bart_extended_deserialize(bytes, file.size(), &m);
    fitted.extended.reset(m);
    if (status == BART_OK) {  // the columns of the trees, then those of the other parts
      take_trees(fitted);
      for (int j = 0; j < bart_num_columns(fitted.trees()); j++) {
        column(bart_column_name(fitted.trees(), j), bart_column_num_levels(fitted.trees(), j));
      }
      for (int j = 0; j < bart_extended_num_linear_covariates(m); j++) {
        column(bart_extended_linear_covariate(m, j), 0);
      }
      if (bart_extended_random_intercepts(m) != nullptr) {
        column(bart_extended_random_intercepts(m), bart_extended_num_groups(m));
      }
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

// The values of the response that the two classes of a loaded classification are, that whose probability is predicted last; none if they are not known. The file has
// the names of the classes (but those of versions 1 and 2), the JSON file beside it, if Stata saved the model, their values, and classes(# #) gives them for the files
// of other languages whose names are not numbers. What contradicts is an error, so that the classes cannot be swapped unnoticed.
Numbers classes_of_file(Fitted& fitted, const Numbers& given, const Numbers& beside) {
  Texts names;  // that of the class whose probability is predicted first
  if (fitted.model != nullptr) {
    for (int i = 0; i < bart_num_labels(fitted.model.get()); i++) {
      names.emplace_back(bart_label(fitted.model.get(), i));
    }
  } else {
    for (int i = 0; i < bart_extended_num_labels(fitted.extended.get()); i++) {
      names.emplace_back(bart_extended_label(fitted.extended.get(), i));
    }
  }
  Numbers known = beside;
  if (known.empty() && names.size() == 2 && is_number(names[0]) && is_number(names[1])) {
    known = {std::strtod(names[1].c_str(), nullptr), std::strtod(names[0].c_str(), nullptr)};
  }
  if (!given.empty() && !known.empty() && !names.empty() && given != known) {
    throw Fail(198, "option classes(): the classes of the model are \"" + shortest(known[1]) + "\", whose probability it predicts, and \"" + shortest(known[0]) +
                        "\", and the labels given are \"" + shortest(given[1]) + "\" and \"" + shortest(given[0]) + "\"" +
                        (given[0] == known[1] && given[1] == known[0] ? ", in the other order" : ""));
  }
  const Numbers classes = !given.empty() ? given : known;
  if (names.size() == 2 && (classes.empty() || names != Texts{shortest(classes[1]), shortest(classes[0])})) {
    fitted.labels = names;
    if (!given.empty()) {
      say("note: " + shortest(classes[0]) + " is the class \"" + names[1] + "\" of the file and " + shortest(classes[1]) + " the class \"" + names[0] +
          "\", whose probability is predicted");
    }
  }
  return classes;
}

// bart_machine_load using filename [, name(name) classes(# #) depvar(varname) id(varname) event(varname)]: the last two of recurrent events
void use() {
  Session& s = session();
  const Options options = read_options({{"name", "word"}, {"classes", "reals"}, {"depvar", "word"}, {"id", "word"}, {"event", "word"}}, false);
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
  const Numbers given = options.has("classes") ? options.mine["classes"].numbers() : Numbers(), beside_it = beside["classes"].numbers();
  for (const Numbers& two : {given, beside_it}) {
    if (!two.empty() && (two.size() != 2 || two[0] == two[1])) {
      throw Fail(198, "option classes() takes the two values of the response, that whose probability is predicted last");
    }
  }
  auto fitted = std::make_shared<Fitted>();
  read_model(path, *fitted);
  const bool has_options = beside["options"].is_object();
  fitted->depvar = options.word("depvar", beside["depvar"].text());
  fitted->second = options.word("event", beside["secondvar"].text());
  fitted->id = options.word("id", beside["idvar"].text());
  fitted->num_rows = beside["num_rows"].is_number() ? static_cast<int>(beside["num_rows"].number()) : -1;
  fitted->options = has_options ? beside["options"] : Json::object();
  if (fitted->model == nullptr) {
    for (const Json::Member& v : beside["class_values"].members()) {
      fitted->values[v.first] = v.second.number();
    }
    if (!has_options && fitted->wrapper != nullptr && bart_wrapper_use_missing_data(fitted->wrapper.get()) != 0) {
      fitted->options.set("use_missing_data", Json(true));
    }
    if (!has_options && fitted->extended != nullptr) {
      bart_results* values = nullptr;
      check(bart_extended_summary_values(fitted->extended.get(), &values));
      if (Results(values)["use_missing_data"].at(0) == 1) {
        fitted->options.set("use_missing_data", Json(true));
      }
    }
    if (options.has("classes") && !fitted->classification()) {
      throw Fail(198, "option classes() is for classifications of two classes");
    }
    fitted->classes = fitted->classification() ? classes_of_file(*fitted, given, beside_it) : Numbers();
    keep_model(name, fitted);
    if (fitted->multiclass != nullptr) {
      s.set("kind", "multiclass");
      model_results(name, *fitted);
    } else if (fitted->extended != nullptr) {
      s.set("kind", "");
      model_results(name, *fitted);
    } else if (fitted->bcf != nullptr) {
      bcf_results(name, *fitted, NONE);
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
  } else {
    fitted->classes = classes_of_file(*fitted, given, beside_it);
    give_labels(*fitted);  // those of a file without names
  }
  if (!has_options && takes_missing(*fitted)) {
    fitted->options.set("use_missing_data", Json(true));
  }
  keep_model(name, fitted);
  model_results(name, *fitted);
  if (fitted->classification() && fitted->classes.empty()) {
    if (fitted->labels.empty()) {
      say("note: the file has no classes: predict gives probabilities of the second class; for the option");
    } else {
      say("note: the classes of the file are \"" + fitted->labels[1] + "\" and \"" + fitted->labels[0] + "\": predict gives probabilities of the second; for the option");
    }
    say("      class of predict, and for the commands that fit again, give their values with classes(# #)");
  }
}

// A CSV file with a row per posterior draw
void write_draws(const std::string& path, const Texts& header, const Rows& columns) {
  Session& s = session();
  const Rows rows = across(columns);
  std::string text = "draw," + join(header, ",") + "\n";
  for (std::size_t g = 0; g < rows.size(); g++) {
    text += std::to_string(g + 1);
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

// The draws of the linear part (R's get_linear_part()), cutpoints (R's get_cutpoints()) or effects (of a causal model or forest: the average effects)
void draws_of_parts(const Fitted& fitted, const std::string& what, const std::string& path) {
  Texts header;
  Rows columns;
  const auto take = [&](const Results& r, const std::string& name, const Texts& names) {
    if (bart_results_index(r.get(), name.c_str()) >= 0) {
      const Numbers all = r[name.c_str()];
      for (const Numbers& c : columns_of(all, static_cast<int>(all.size() / names.size()), static_cast<int>(names.size()))) {
        columns.push_back(c);
      }
      header.insert(header.end(), names.begin(), names.end());
    }
  };
  bart_results* out = nullptr;
  if (what == "dispersion") {
    if (fitted.kind() != "count") {
      throw Fail(198, "option dispersion is for the models of bart_machine_count");
    }
    check(bart_wrapper_summary(fitted.wrapper.get(), &out));
    const Results r(out);
    if (r["negative_binomial"].at(0) != 1) {
      throw Fail(198, "a Poisson model has no dispersion: option dispersion is for family(negative_binomial)");
    }
    take(r, "dispersion", {"dispersion"});
    write_draws(path, header, columns);
    return;
  }
  if (what == "effects") {
    if (fitted.bcf == nullptr && fitted.kind() != "causal") {
      throw Fail(198, "option effects is for the models of bart_machine_causal and bart_machine_bcf");
    }
    check(fitted.bcf != nullptr ? bart_bcf_results(fitted.bcf.get(), &out) : bart_wrapper_summary(fitted.wrapper.get(), &out));
    const Results r(out);
    for (const std::string& name : Texts{"ate", "att", "atc"}) {  // a loaded model has only the first
      take(r, name + "_draws", {name});
    }
    write_draws(path, header, columns);
    return;
  }
  const bart_extended* const model = fitted.extended.get();
  if (model == nullptr) {
    throw Fail(198, "option " + what + " is for a model with " + (what == "linear" ? "linear_covariates() or random_intercepts()" : "the option ordinal"));
  }
  if (what == "linear") {
    check(bart_extended_linear_part(model, &out));
    const Results r(out);
    Texts linear, groups;
    for (int j = 0; j < bart_extended_num_linear_covariates(model); j++) {
      linear.push_back(std::string("beta_") + bart_extended_linear_covariate(model, j));
    }
    for (int j = 0; j < bart_extended_num_groups(model); j++) {
      groups.push_back(std::string("intercept_") + bart_extended_group(model, j));
    }
    take(r, "beta", stripe_names(linear));
    take(r, "random_intercepts", stripe_names(groups));
    take(r, "tau_sq", {"tau_sq"});
  } else {
    check(bart_extended_cutpoints(model, &out));
    take(Results(out), "cutpoints", numbered("cutpoint", size(bart_extended_num_labels(model) - 1)));
  }
  write_draws(path, header, columns);
}

// The file of the draws, with the option replace
std::string draws_path(const Options& options) {
  const std::string path = with_extension(session().get("file"), ".csv");
  refuse_to_replace(path, options);
  return path;
}

// get_linear_part using filename [, replace], get_cutpoints using filename [, replace]: R's functions of these names
void linear_part() {
  const Options options = read_options({{"replace", "flag"}}, false);
  draws_of_parts(current(true), "linear", draws_path(options));
}

void cutpoints() {
  const Options options = read_options({{"replace", "flag"}}, false);
  draws_of_parts(current(true), "cutpoints", draws_path(options));
}

// get_error_density using filename [, grid(numlist) level(#) draws replace]: R's get_error_density(). A row per point of the grid, or with draws one per posterior draw
void error_density() {
  Session& s = session();
  const Options options = read_options({{"grid", "reals"}, {"level", "real"}, {"draws", "flag"}, {"replace", "flag"}, {"threads", "int"}}, false);
  const Fitted& fitted = current(true);
  if (fitted.extended == nullptr) {
    throw Fail(198, "the model was not fitted with the option nonparametric_errors");
  }
  const std::string path = draws_path(options);
  const Numbers grid = options.mine["grid"].numbers();
  bart_results* out = nullptr;
  check(bart_extended_error_density(fitted.extended.get(), grid.empty() ? nullptr : grid.data(), static_cast<int32_t>(grid.size()), options.conf_level(), options.threads(), &out));
  const Results r(out);
  const Numbers at = r["grid"], clusters = r["num_clusters"];
  const int points = static_cast<int>(at.size()), draws = static_cast<int>(clusters.size());
  if (options.has("draws")) {
    Rows columns = {clusters, r["concentration"]};
    const Numbers all = r["density_posterior_samples"];  // points x draws
    for (int i = 0; i < points; i++) {
      Numbers column;
      for (int g = 0; g < draws; g++) {
        column.push_back(all[size(g, points) + size(i)]);
      }
      columns.push_back(column);
    }
    Texts header = {"num_clusters", "concentration"};
    for (const std::string& name : numbered("density", at.size())) {
      header.push_back(name);
    }
    write_draws(path, header, columns);
  } else {
    const Numbers density = r["density"], ends = r["intervals"];
    std::string text = "grid,density,ci_lower_bd,ci_upper_bd\n";
    for (std::size_t i = 0; i < at.size(); i++) {
      text += shortest(at[i]) + "," + shortest(density[i]) + "," + shortest(ends[i]) + "," + shortest(ends[at.size() + i]) + "\n";
    }
    write_file(path, text);
    s.set("file_out", path);
    s.set("num_draws", static_cast<double>(draws));
    say("the density of the errors at " + std::to_string(points) + " points written to " + path + ": read it with import delimited");
  }
  s.set("num_points", static_cast<double>(points));
  s.set("num_clusters_mean", average_columns(clusters, draws, 1)[0]);
}

// get_sigsqs using filename [, replace]: R's get_sigsqs()
void sigsqs() {
  const Options options = read_options({{"replace", "flag"}}, false);
  const Fitted& fitted = current_trees();
  if (fitted.classification() || fitted.ordinal()) {
    throw Fail(198, "a classification has no sigma^2: get_var_counts_over_chain gives the numbers of splits");
  }
  const std::string path = draws_path(options);
  Numbers draws(size(bart_num_samples(fitted.trees())));
  check(bart_sigsqs(fitted.trees(), draws.data()));
  write_draws(path, {"sigsq"}, {draws});
}

// get_var_counts_over_chain using filename [, type(splits|trees) replace]: R's get_var_counts_over_chain()
void var_counts() {
  const Options options = read_options({{"type", "word"}, {"replace", "flag"}}, false);
  const Fitted& fitted = current_trees();
  const bool by_trees = counts_trees(options);
  const std::string path = draws_path(options);
  const int n = bart_num_samples(fitted.trees()), p = bart_num_features(fitted.trees());
  std::vector<int32_t> counts(size(n, p));
  check(bart_inclusion_counts(fitted.trees(), by_trees ? 1 : 0, counts.data()));
  write_draws(path, stripe_names(fitted.features()), columns_of(Numbers(counts.begin(), counts.end()), n, p));
}

// bartmachine_draws using filename, concentrations | effects [replace]: the posterior draws that no function of R gives, as a CSV file
void draws() {
  Session& s = session();
  const Fitted& fitted = current(true);
  const Options options = read_options({{"concentrations", "flag"}, {"effects", "flag"}, {"dispersion", "flag"}, {"replace", "flag"}}, false);
  if (options.has("concentrations") + options.has("effects") + options.has("dispersion") != 1) {
    throw Fail(198, "give one of concentrations, effects and dispersion; get_sigsqs, get_var_counts_over_chain, get_linear_part and get_cutpoints write the other draws");
  }
  const std::string path = draws_path(options);
  if (!options.has("concentrations")) {
    draws_of_parts(fitted, options.has("effects") ? "effects" : "dispersion", path);
    return;
  }
  // of every iteration, the burn-in included: a column per chain. The first row is the start, iteration 0
  const bart_model* const model = current_trees().trees();
  const int iterations = bart_num_iterations(model) + 1, chains = bart_num_chains(model);
  Numbers all(size(iterations, chains));
  check(bart_split_concentrations(model, all.data()));
  const Rows rows = rows_of(all, iterations, chains);
  std::string text = "iteration," + join(numbered("chain", size(chains)), ",") + "\n";
  for (std::size_t g = 0; g < rows.size(); g++) {
    text += std::to_string(g);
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
    for (const auto& b : builds()) {
      if (models().count(b.first) == 0) {
        names.push_back(b.first);
      }
    }
  }
  for (const std::string& name : names) {
    if (models().count(name) == 0 && builds().count(name) == 0) {
      throw Fail(111, "model " + name + " not found");
    }
  }
  for (const std::string& name : names) {
    builds().erase(name);
    models().erase(name);
  }
  s.set("dropped", join(names));
}

// ---- Graphs

const Texts GRAPH_KINDS = {"sigsqs", "investigate_var_importance", "interaction_investigator", "rmse_by_num_trees", "cov_importance_test", "var_selection_by_permute"};

struct PlotData {
  Predictors x;
  Numbers y;
};

// The observations of a graph of the data: those that the model can predict, with a response
PlotData plot_data(const Fitted& fitted) {
  if (fitted.depvar.empty()) {
    throw Fail(198, "the model was loaded from a file without its response: give bart_machine_load the option depvar()");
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


void add_figure(Figures& parts, const std::function<bart_status(bart_figure**)>& make) {
  bart_figure* out = nullptr;
  check(make(&out));
  parts.emplace_back(out);
}

void convergence_figures(const Fitted& fitted, const Options& options, Figures& parts) {
  using Plot = bart_status (*)(const bart_model*, bart_figure**);
  const std::vector<std::pair<std::string, Plot>> known = {
      {"sigsqs", bart_plot_sigsqs}, {"mh_acceptance", bart_plot_acceptance}, {"num_nodes", bart_plot_tree_num_nodes}, {"tree_depths", bart_plot_tree_depths}};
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

void data_figures(const Fitted& fitted, const Options& options, Figures& parts) {
  const bart_model* const model = fitted.model.get();
  const std::string intervals = options.word("intervals", "none");
  if (!contains({"none", "credible", "prediction"}, intervals)) {
    throw Fail(198, "option intervals() takes none, credible or prediction");
  }
  const double conf_level = options.conf_level();
  const int threads = options.threads();
  const PlotData data = plot_data(fitted);
  const Table at(data.x, true);
  const int n = data.x.num_rows;
  const int which = intervals == "none" ? 0 : intervals == "credible" ? 1 : 2;
  Numbers y_hat(size(n)), ends;
  if (fitted.extended != nullptr) {  // its predictions hold everything
    bart_results* out = nullptr;
    check(bart_extended_predict(fitted.extended.get(), at.get(), conf_level, 0, threads, &out));
    const Results r(out);
    y_hat = r["mean"];
    say_unreliable_means(r, size(n));
    if (which == 2 && !std::isnan(fitted.quantile())) {
      throw Fail(198, "plot_y_vs_yhat does not support prediction intervals of quantile models: fit two models, one for each end");
    }
    if (which > 0) {
      ends = r[which == 1 ? "lower" : "prediction_lower"];
      const Numbers upper = r[which == 1 ? "upper" : "prediction_upper"];
      ends.insert(ends.end(), upper.begin(), upper.end());
    }
  } else {
    check(bart_predict(model, at.get(), threads, y_hat.data()));
  }
  if (which > 0 && fitted.extended == nullptr) {
    ends.resize(size(n, 2));
    check(which == 1 ? bart_credible_intervals(model, at.get(), conf_level, threads, ends.data())
                     : bart_prediction_intervals(model, at.get(), conf_level, 0, threads, ends.data()));
  }
  add_figure(parts, [&](bart_figure** out) {
    return bart_plot_y_vs_yhat(data.y.data(), y_hat.data(), which > 0 ? ends.data() : nullptr, which > 0 ? ends.data() + n : nullptr, n, which, conf_level,
                               options.has("outofsample") ? 0 : 1, out);
  });
}

// plot_convergence_diagnostics [, plots(sigsqs mh_acceptance num_nodes tree_depths) name(name)]: R's function of this name
void plot_convergence() {
  const Fitted& fitted = current();
  const Options options = read_options({{"plots", "words"}, {"name", "word"}}, false);
  Figures parts;
  convergence_figures(fitted, options, parts);
  draw_parts(parts, options.word("name", "bartmachine"), 2);  // two side by side
}

// The options of bart_machine_watch: the seconds between two plots
double watch_delay(const Options& options) {
  const double delay = options.number("time_delay_in_seconds", 5);
  if (!(delay >= 0.1 && std::isfinite(delay))) {
    throw Fail(198, "time_delay_in_seconds() must be at least 0.1; the option once plots once");
  }
  return delay;
}

// bart_machine_watch [, name(name) time_delay_in_seconds(#) once]: one look of R's function of this name: the progress is shown and the plot of the draws so far prepared, if
// there are any
void build_watch() {
  Session& s = session();
  const Options options = read_options({{"name", "word"}, {"time_delay_in_seconds", "real"}, {"once", "flag"}}, false);
  watch_delay(options);
  bart_results* out = nullptr;
  check(bart_build_progress_draws(build_named(options).build.get(), &out));
  const Results now(out);
  say_text([&](char* buffer, std::size_t* bytes) { return bart_build_text(now.get(), 0, buffer, bytes); });
  bart_figure* figure = nullptr;
  check(bart_plot_build(now.get(), &figure));  // an error for the kinds of model that do not show their draws
  s.set("name", new_model_name(options));
  s.set("once", options.has("once") ? 1.0 : 0.0);
  s.set("done", now["done"].at(0));
  s.set("num_commands", 0.0);
  if (figure != nullptr) {
    Figures parts;
    parts.emplace_back(figure);
    draw_parts(parts, "bartmachine", 1);
  }
}

// Between two looks: until the build has ended, or for the seconds of time_delay_in_seconds(). Break ends it, and not the build
void watch_wait() {
  const Options options = read_options({{"name", "word"}, {"time_delay_in_seconds", "real"}, {"once", "flag"}}, false);
  check(bart_build_wait(build_named(options).build.get(), watch_delay(options), nullptr));
}

// plot_y_vs_yhat [if] [in] [, intervals(none|credible|prediction) level(#) outofsample name(name) threads(#)]: R's function of this name
void plot_y_vs_yhat() {
  Fitted& any = current(true);
  const Fitted& fitted = any.extended != nullptr ? any : current();
  const Options options = read_options({{"intervals", "word"}, {"level", "real"}, {"outofsample", "flag"}, {"name", "word"}, {"threads", "int"}}, false);
  if (fitted.classification() || fitted.ordinal()) {
    throw Fail(198, "the plot of y against its fit is for regression models");
  }
  Figures parts;
  data_figures(fitted, options, parts);
  draw_parts(parts, options.word("name", "bartmachine"), 1);
}

// bartmachine_graph kind [if] [in] [, options]: computes the figure. The ado file then empties the dataset (under preserve) and runs graph_data, which fills it
// with the numbers of the figure; graph_command <i> gives the commands that draw it.
void graph() {
  Session& s = session();
  const std::string kind = lowercase(s.get("kind"));
  Fitted& any = current(true);
  Fitted& fitted = (contains({"investigate_var_importance", "cov_importance_test"}, kind) && any.multiclass != nullptr) ||
                           (contains({"investigate_var_importance", "cov_importance_test", "interaction_investigator", "var_selection_by_permute"}, kind) && any.ordinal()) ? any : current();
  const Options options = read_options({{"name", "word"}, {"threads", "int"}, {"level", "real"}, {"plot_sigma", "flag"}, {"num_var_plot", "int"}}, false);
  if (split_words(kind).size() != 1) {
    throw Fail(198, "give one kind of graph: " + join(GRAPH_KINDS));
  }
  if (!contains(GRAPH_KINDS, kind)) {
    throw Fail(198, "there is no graph " + kind + ": they are " + join(GRAPH_KINDS));
  }
  const std::map<std::string, Texts> allowed = {{"sigsqs", {"level", "plot_sigma"}}, {"investigate_var_importance", {"num_var_plot"}}, {"interaction_investigator", {"num_var_plot"}}, {"var_selection_by_permute", {"num_var_plot"}}};
  for (const Json::Member& m : options.mine.members()) {
    if (m.first != "name" && m.first != "threads" && (allowed.count(kind) == 0 || !contains(allowed.at(kind), m.first))) {
      throw Fail(198, "option " + m.first + " is not allowed with the graph " + kind);
    }
  }
  if (kind == "sigsqs" && fitted.classification()) {
    throw Fail(198, "the histogram of sigma^2 is for regression models");
  }
  Figures parts;
  if (kind == "sigsqs") {
    const double conf_level = options.conf_level();
    add_figure(parts, [&](bart_figure** out) { return bart_plot_sigsq_histogram(fitted.model.get(), conf_level, options.has("plot_sigma") ? 1 : 0, out); });
  } else {
    const auto found = fitted.figures.find(kind);
    if (found == fitted.figures.end()) {
      throw Fail(198, "run " + kind + (kind == "interaction_investigator" ? ", num_replicates(#)" : "") + " first: this graph shows its last result");
    }
    parts.emplace_back(found->second(options.integer("num_var_plot", -1)));
  }
  draw_parts(parts, options.word("name", "bartmachine"), 1);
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

// ---- The assumptions about the noise, and the numbers of R's summary(), tidy() and glance()

// The codes of the tests that tests() names, among those from `first` to `last`; none: all of them
std::vector<int32_t> test_codes(const Options& options, int first, int last) {
  std::vector<int32_t> out;
  Texts known;
  for (int code = first; code <= last; code++) {
    known.emplace_back(bart_assumption_test_name(code));
  }
  for (const Json& given : options.mine["tests"].items()) {
    const auto found = std::find(known.begin(), known.end(), given.text());
    if (found == known.end()) {
      throw Fail(198, "tests(): there is no test " + given.text() + "; they are " + join(known));
    }
    out.push_back(static_cast<int32_t>(first + (found - known.begin())));
  }
  return out;
}

// The groups of observations as codes from 0, in the order of their values (of a string variable, by the bytes)
std::vector<int32_t> group_codes(const std::string& variable, const std::vector<int>& rows) {
  std::vector<int32_t> out;
  if (session().column(variable).is_text) {
    out = factor_of(level_texts(variable, rows)).codes;
  } else {
    const Numbers given = numeric(variable, rows);
    Numbers values;
    std::copy_if(given.begin(), given.end(), std::back_inserter(values), [](double v) { return !std::isnan(v); });
    std::sort(values.begin(), values.end());
    values.erase(std::unique(values.begin(), values.end()), values.end());
    for (const double v : given) {
      out.push_back(std::isnan(v) ? -1 : static_cast<int32_t>(std::lower_bound(values.begin(), values.end(), v) - values.begin()));
    }
  }
  if (std::find(out.begin(), out.end(), -1) != out.end()) {
    throw Fail(416, "missing values in " + variable);
  }
  return out;
}

// check_assumption error_normality|homoskedasticity|independence [, tests(names) residuals(in_sample|out_of_fold) k_folds(#) order(varname) groups(varname) coordinates(varlist) max_lag(#)
// k_neighbors(#) num_permutations(#) bart_permutations(#) num_trees(#) seed(#) generate(newvar) noplot hetero_plot(yhats|ys) name(name) threads(#) nolog]: R's check_assumption_homoskedasticity(),
// check_assumption_independence() and check_assumption_error_normality() of the regression of the last fit, at its estimation sample
void check_assumption() {
  Session& s = session();
  const std::string kind = s.get("kind");
  const Fitted& fitted = kind == "error_normality" ? current_trees() : current();  // of a regression with more than trees R tests the normality only
  const bool variance = kind == "homoskedasticity", independence = kind == "independence";
  if (!variance && !independence && kind != "error_normality") {
    throw Fail(198, "check_assumption is followed by error_normality, homoskedasticity or independence");
  }
  const Options options = read_options(with({{"tests", "words"}, {"residuals", "word"}, {"k_folds", "int"}, {"order", "word"}, {"groups", "word"}, {"coordinates", "words"},
                                             {"max_lag", "int"}, {"k_neighbors", "int"}, {"num_permutations", "int"}, {"bart_permutations", "int"}, {"num_trees", "int"},
                                             {"seed", "int"}, {"generate", "word"}, {"noplot", "flag"}, {"hetero_plot", "word"}, {"name", "word"}}, COMMON), false);
  for (const char* name : {"noplot", "name"}) {
    if (options.has(name) && independence) {
      throw Fail(198, std::string(name) + " is not for check_assumption independence, which draws no plot");
    }
  }
  const std::string against = options.word("hetero_plot", "yhats");
  if ((options.has("hetero_plot") && !variance) || !contains({"yhats", "ys"}, against)) {
    throw Fail(198, "hetero_plot() is for check_assumption homoskedasticity, and takes yhats or ys");
  }
  for (const char* name : {"residuals", "k_folds"}) {
    if (options.has(name) && !variance) {
      throw Fail(198, std::string(name) + " is for check_assumption homoskedasticity");
    }
  }
  for (const char* name : {"order", "groups", "coordinates", "max_lag", "k_neighbors", "bart_permutations"}) {
    if (options.has(name) && !independence) {
      throw Fail(198, std::string(name) + "() is for check_assumption independence");
    }
  }
  for (const char* name : {"tests", "num_permutations", "num_trees", "seed"}) {
    if (options.has(name) && !variance && !independence) {
      throw Fail(198, std::string(name) + "() is not for check_assumption error_normality");
    }
  }
  const std::string which = options.word("residuals", "in_sample");
  if (which != "in_sample" && which != "out_of_fold") {
    throw Fail(198, "residuals() must be in_sample or out_of_fold");
  }
  const bool out_of_fold = which == "out_of_fold";
  if (options.has("k_folds") && (!out_of_fold || options.integer("k_folds", 5) < 2)) {
    throw Fail(198, "k_folds() needs residuals(out_of_fold), and at least 2 folds");
  }
  if (options.integer("max_lag", 1) < 1) {
    throw Fail(198, "max_lag() must be at least 1");
  }
  const std::string order_variable = options.word("order", ""), group_variable = options.word("groups", ""), keep = options.word("generate", "");
  const Texts coordinate_variables = options.has("coordinates") ? options.mine["coordinates"].texts() : Texts();
  if (!keep.empty()) {
    check_new_names({keep});
  }
  Texts more = {fitted.depvar, order_variable, group_variable};
  more.insert(more.end(), coordinate_variables.begin(), coordinate_variables.end());
  need_all(fitted.indepvars, more, fitted.factorvars);
  const std::vector<int> rows = estimation_rows();
  if (fitted.num_rows < 0 || rows.empty()) {
    throw Fail(198, "the checks need a model that was fitted in this session, with its data in memory");
  }
  if (static_cast<int>(rows.size()) != fitted.num_rows) {
    throw Fail(459, "the model was fitted to " + std::to_string(fitted.num_rows) + " observations, and e(sample) has " + std::to_string(rows.size()));
  }
  const Predictors x = predictors_of(fitted, rows);
  const Table table(x, true);
  const int32_t seed = options.integer("seed", 0);
  const int32_t* const given_seed = options.has("seed") ? &seed : nullptr;
  const int trees = options.integer("num_trees", 20), threads = options.threads();
  bart_results* out = nullptr;
  if (variance) {
    const std::vector<int32_t> tests = test_codes(options, BART_TEST_BREUSCH_PAGAN, BART_TEST_BART);
    Progress progress(options.log());
    check(bart_check_homoskedasticity(fitted.model.get(), table.get(), tests.data(), static_cast<int32_t>(tests.size()),
                                      out_of_fold ? options.integer("k_folds", 5) : 0, options.integer("num_permutations", 50), trees, given_seed, threads,
                                      &Progress::report, &progress, &out));
  } else if (independence) {
    const std::vector<int32_t> tests = test_codes(options, BART_TEST_LJUNG_BOX, BART_TEST_BART_COORDINATES);
    const Numbers order = order_variable.empty() ? Numbers() : numeric(order_variable, rows);
    const std::vector<int32_t> group = group_variable.empty() ? std::vector<int32_t>() : group_codes(group_variable, rows);
    Numbers coordinates;
    for (const std::string& v : coordinate_variables) {
      const Numbers one = numeric(v, rows);
      coordinates.insert(coordinates.end(), one.begin(), one.end());
    }
    Progress progress(options.log());
    check(bart_check_independence(fitted.model.get(), order.empty() ? nullptr : order.data(), group.empty() ? nullptr : group.data(),
                                  coordinates.empty() ? nullptr : coordinates.data(), static_cast<int32_t>(coordinate_variables.size()), tests.data(),
                                  static_cast<int32_t>(tests.size()), options.integer("max_lag", 0), options.integer("k_neighbors", 8), options.integer("num_permutations", 199),
                                  options.integer("bart_permutations", 39), trees, given_seed, threads, &Progress::report, &progress, &out));
  } else {
    check(bart_check_error_normality(fitted.trees(), &out));
  }
  const Results r(out);
  const Numbers residuals = r["residuals"];
  // the model has its residuals in the order of the observations at the fit: data that were sorted or changed since would be paired wrongly
  const bool censored = fitted.extended != nullptr && bart_extended_is_censored(fitted.extended.get()) != 0;  // whose residuals are not y - f
  if (!out_of_fold && !censored) {
    Numbers y = numeric(fitted.depvar, rows);
    Numbers fit(rows.size());
    if (fitted.of_log()) {  // the residuals are those of the logarithm, whose fit the model has
      bart_results* at_fit = nullptr;
      check(bart_extended_fit_results(fitted.extended.get(), &at_fit));
      fit = Results(at_fit)["in_sample_mean"];
      if (fit.size() != y.size()) {
        throw Fail(459, "the data or their order changed since the model was fitted: put them back, or fit it again");
      }
      std::transform(y.begin(), y.end(), y.begin(), [](double v) { return std::log(v); });
    } else if (fitted.extended != nullptr) {
      bart_results* predicted = nullptr;
      check(bart_extended_predict(fitted.extended.get(), table.get(), 0.95, 0, threads, &predicted));
      fit = Results(predicted)["mean"];
    } else {
      check(bart_predict(fitted.model.get(), table.get(), threads, fit.data()));
    }
    for (std::size_t i = 0; i < y.size(); i++) {
      if (!(std::fabs(y[i] - fit[i] - residuals[i]) <= 1e-6 * (1 + std::fabs(y[i])))) {
        throw Fail(459, "the data or their order changed since the model was fitted: put them back, or fit it again");
      }
    }
  }
  const Numbers codes = r["test"], statistic = r["statistic"], p_value = r["p_value"], n = r["n"];
  const Numbers df = bart_results_index(r.get(), "df") < 0 ? Numbers(codes.size(), NONE) : r["df"];
  Rows tests;
  Texts names;
  say(variance ? "Tests of constant variance of the noise" : independence ? "Tests of independence of the noise" : "Tests of the residuals: normal, with a mean of zero");
  for (std::size_t i = 0; i < codes.size(); i++) {
    const auto code = static_cast<int32_t>(codes[i]);
    names.emplace_back(bart_assumption_test_name(code));
    tests.push_back({statistic[i], df[i], p_value[i], n[i]});
    const std::string structure = bart_assumption_test_structure(code), of_df = std::isnan(df[i]) ? "" : "   df = " + shortest(df[i]);
    say(format("  %-17s %-12s statistic = %10.4f   p-value = %.4f%s", names.back().c_str(), structure.c_str(), statistic[i], p_value[i], of_df.c_str()));
  }
  s.add_matrix("m_tests", tests, names, {"statistic", "df", "p_value", "n"});
  s.set("num_tests", static_cast<double>(codes.size()));
  s.set("min_p", *std::min_element(p_value.begin(), p_value.end()));
  s.set("test_names", join(names));
  if (!keep.empty()) {
    std::vector<int> all(rows.size());
    std::iota(all.begin(), all.end(), 0);
    new_variables({keep}, {residuals}, all, rows);
  }
  s.set("num_commands", 0.0);
  if (independence || options.has("noplot")) {
    return;
  }
  Figures parts;
  const int count = static_cast<int>(rows.size());
  if (variance) {  // as R's, the plot is of the residuals that were tested, also when they are out of fold, against their fitted values or y
    Numbers x_axis = numeric(fitted.depvar, rows);
    const bool by_fit = against == "yhats";
    for (std::size_t i = 0; by_fit && i < residuals.size(); i++) {
      x_axis[i] -= residuals[i];
    }
    add_figure(parts, [&](bart_figure** figure) { return bart_plot_residuals_vs(x_axis.data(), residuals.data(), count, by_fit ? 1 : 0, figure); });
  } else {
    add_figure(parts, [&](bart_figure** figure) { return bart_plot_residuals_qq(residuals.data(), count, figure); });
  }
  draw_parts(parts, options.word("name", "bartmachine"), 1);
}

// ---- The checks of models: R's check_calibration() and its relatives. The engine decides everything (bindings/CONTRACT.md, "The checks of models"); the commands pass the arguments
// and give back the tables as matrices, what there is per observation as new variables, the text and the figures.

// What the engine needs to know of the model's kind, and the model
std::pair<int32_t, const void*> of_any_kind(const Fitted& fitted) {
  return fitted.model != nullptr        ? std::pair<int32_t, const void*>(BART_OF_MODEL, fitted.model.get())
         : fitted.extended != nullptr   ? std::pair<int32_t, const void*>(BART_OF_EXTENDED, fitted.extended.get())
         : fitted.multiclass != nullptr ? std::pair<int32_t, const void*>(BART_OF_MULTICLASS, fitted.multiclass.get())
         : fitted.wrapper != nullptr    ? std::pair<int32_t, const void*>(BART_OF_WRAPPER, fitted.wrapper.get())
                                        : std::pair<int32_t, const void*>(BART_OF_BCF, fitted.bcf.get());
}

// The observations chosen whose response depvar is not missing and that the model can predict
struct NewResponses {
  NewData data;        // x and keep: those observations
  Numbers y;           // of a classification 1 for the class whose probability is predicted, else 0; of an ordinal or multiclass model the number of the level, from 0
  std::vector<int> rows;  // the observations of the dataset
};

NewResponses new_responses(const Fitted& fitted, const std::string& depvar, const Texts& others = {}) {
  Numbers values;  // of depvar, in the order of the engine's codes; empty: a regression
  if (fitted.multiclass != nullptr) {
    values = values_of_classes(fitted, class_labels(fitted.multiclass.get()));
  } else if (fitted.ordinal()) {
    Texts labels;
    for (int32_t i = 0; i < bart_extended_num_labels(fitted.extended.get()); i++) {
      labels.emplace_back(bart_extended_label(fitted.extended.get(), i));
    }
    values = values_of_classes(fitted, labels);
  } else if (fitted.classification()) {
    values = fitted.classes;  // the second is the one whose probability is predicted
    if (values.empty()) {
      throw Fail(198, "the file of the model does not say which values of the response its classes are: give bart_machine_load the option classes()");
    }
  }
  if (std::any_of(values.begin(), values.end(), [](double v) { return std::isnan(v); })) {
    throw Fail(198, "the file of the model does not say which values of the response its classes are");
  }
  Texts more = others;
  more.push_back(depvar);
  need_all(fitted.indepvars, more, fitted.factorvars);
  NewResponses out;
  out.data = new_data(fitted);
  const Numbers all = numeric(depvar, out.data.rows);
  std::vector<int> known, keep;  // of the observations that can be predicted, those whose response is not missing
  Texts unknown;
  for (std::size_t i = 0; i < out.data.keep.size(); i++) {
    const double v = all[size(out.data.keep[i])];
    if (std::isnan(v)) {
      continue;
    }
    known.push_back(static_cast<int>(i));
    keep.push_back(out.data.keep[i]);
    out.rows.push_back(out.data.rows[size(out.data.keep[i])]);
    if (values.empty()) {
      out.y.push_back(v);
      continue;
    }
    const auto found = std::find(values.begin(), values.end(), v);
    if (found == values.end() && !contains(unknown, shortest(v))) {
      unknown.push_back(shortest(v));
    }
    out.y.push_back(static_cast<double>(found - values.begin()));
  }
  if (!unknown.empty()) {  // R's text
    throw Fail(198, depvar + " has levels the model was not trained on: " + join(unknown, ", ") + ". Leave those observations out with if");
  }
  if (out.y.empty()) {
    throw Fail(2000, "no observations");
  }
  if (known.size() < out.data.keep.size()) {
    out.data.x = out.data.x.at(known);
    out.data.keep = keep;
  }
  return out;
}

// The predictors of the fit, which a model does not keep, at the observations of the fit. None for a model from a file: the engine then says what that means
struct TrainingRows {
  std::vector<int> rows;
  Predictors x;
  std::unique_ptr<Table> table;
  const bart_table* get() const { return table == nullptr ? nullptr : table->get(); }
};

TrainingRows training_rows(const Fitted& fitted, const std::string& touse, const Texts& others = {}) {
  TrainingRows out;
  if (fitted.data_mark == 0) {
    return out;
  }
  Texts more = others;
  more.push_back(touse);
  need_all(fitted.indepvars, more, fitted.factorvars);
  out.rows = session().selected(touse);
  if (static_cast<int>(out.rows.size()) != fitted.num_rows) {
    throw Fail(459, "the model was fitted to " + std::to_string(fitted.num_rows) + " observations, and e(sample) has " + std::to_string(out.rows.size()));
  }
  out.x = predictors_of(fitted, out.rows);
  if (mark_of(out.x) != fitted.data_mark) {
    throw Fail(459, "the data or their order changed since the model was fitted: put them back, or fit it again");
  }
  out.table.reset(new Table(out.x, false));
  return out;
}

// The arguments of a check that several have, as the engine takes them. What was not given stays the engine's default.
struct CheckArguments {
  bart_check_options o;
  std::vector<int32_t> folds;
  CheckArguments() { bart_check_options_default(&o, sizeof o); }
  CheckArguments(const CheckArguments&) = delete;

  void read(const Options& options) {
    if (options.has("seed")) {
      o.has_seed = 1;
      o.seed = options.integer("seed", 0);
    }
    if (options.has("k_folds")) {  // inf: leave-one-out
      const std::string given = lowercase(options.word("k_folds", ""));
      o.k_folds = given == "inf" ? INFINITY : number_option("k_folds", given, true);
    }
  }
  // folds_vec(): any whole numbers, one per observation of the fit
  void read_folds(const std::string& variable, const std::vector<int>& rows) {
    if (variable.empty() || rows.empty()) {
      return;
    }
    for (const double v : numeric(variable, rows)) {
      if (!(std::fabs(v) < 2147483648.0) || v != std::floor(v)) {
        throw Fail(198, "folds_vec(): " + variable + " must hold the fold of every observation of the fit, a whole number");
      }
      folds.push_back(static_cast<int32_t>(v));
    }
    o.folds_vec = folds.data();
    o.num_folds_vec = static_cast<int32_t>(folds.size());
  }
};

// What a check is about: the observations of the fit, or, where the outcome is given, new ones
struct CheckedRows {
  TrainingRows training;
  NewResponses fresh;
  std::unique_ptr<Table> new_table;
  bool is_new = false;
  const std::vector<int>& rows() const { return is_new ? fresh.rows : training.rows; }
};

// Those of check_calibration, log_predictive_density and check_systematic_error_regions, with the options new_exposure(), new_y_upper() and folds_vec() (the last two "" where a check has
// them not)
CheckedRows checked_rows(const Fitted& fitted, const Options& options, CheckArguments& arguments, Numbers& exposure, Numbers& upper, const Texts& others = {}) {
  const std::string depvar = session().get("depvar"), folds_vec = options.word("folds_vec", ""), y_upper = options.word("new_y_upper", "");
  CheckedRows out;
  out.is_new = !depvar.empty();
  Texts more = others;
  if (!out.is_new) {
    for (const char* only : {"new_exposure", "new_y_upper"}) {
      if (options.has(only)) {
        throw Fail(198, std::string(only) + "() is for new data: name the outcome before the comma");
      }
    }
    more.push_back(folds_vec);
    out.training = training_rows(fitted, session().get("touse"), more);
    arguments.read_folds(folds_vec, out.training.rows);
    return out;
  }
  const std::string given = options.word("new_exposure", "");
  more.push_back(y_upper);
  more.push_back(is_number(given) ? "" : given);
  out.fresh = new_responses(fitted, depvar, more);
  out.new_table.reset(new Table(out.fresh.data.x, true));
  exposure = exposures(options, out.fresh.data, "new_exposure");
  if (!y_upper.empty()) {  // missing: no upper end, as y_upper() of bart_machine
    upper = numeric(y_upper, out.fresh.rows);
    std::replace_if(upper.begin(), upper.end(), [](double v) { return std::isnan(v); }, INFINITY);
  }
  bart_check_options& o = arguments.o;
  o.new_data = out.new_table->get();
  o.new_y = out.fresh.y.data();
  o.num_new_y = static_cast<int32_t>(out.fresh.y.size());
  o.new_exposure = exposure.empty() ? nullptr : exposure.data();
  o.num_new_exposure = static_cast<int32_t>(exposure.size());
  o.new_y_upper = upper.empty() ? nullptr : upper.data();
  o.num_new_y_upper = static_cast<int32_t>(upper.size());
  return out;
}

void say_left_out(std::size_t chosen, std::size_t used) {
  if (used < chosen) {
    say("(" + std::to_string(chosen - used) + " of the observations chosen left out: the outcome is missing, or a predictor that the model needs)");
  }
}

// Names of rows from texts such as "1 (highest risk)": what is no letter or digit becomes one _
Texts row_names_of(const Texts& texts) {
  Texts out;
  for (const std::string& text : texts) {
    std::string name;
    for (const char c : text) {
      if (c != ' ' && c != '(' && c != ')') {
        name += c;
      } else if (!name.empty() && name.back() != '_') {
        name += '_';
      }
    }
    while (!name.empty() && name.back() == '_') {
      name.pop_back();
    }
    out.push_back(name);
  }
  return out;
}

std::string quoted_words(Texts texts) {
  for (std::string& text : texts) {
    std::replace(text.begin(), text.end(), '"', '\'');
    text = "\"" + text + "\"";
  }
  return join(texts);
}

// The table <table>.<column> of the results as the matrix m_<table>. Its texts name the rows; where they do not tell the rows apart, a column of that name has their number, in the order in
// which they come. names: other names of the rows. A table with more rows than a matrix of Stata/BE has is not returned.
// given: columns to use in the place of those of the results
void table_matrix(const Results& r, const std::string& table, Texts names = {}, const std::map<std::string, Numbers>& given = {}) {
  const std::string prefix = table + ".";
  Texts columns;
  Rows values;
  std::vector<std::pair<std::size_t, Texts>> texts;  // where the column stands
  for (int32_t i = 0; i < bart_results_count(r.get()); i++) {
    const std::string name = bart_results_name(r.get(), i);
    if (name.compare(0, prefix.size(), prefix) != 0) {
      continue;
    }
    const Texts of_column = r.texts(name);
    if (!of_column.empty()) {
      texts.emplace_back(columns.size(), of_column);
    }
    columns.push_back(name.substr(prefix.size()));
    const auto other = given.find(columns.back());
    values.push_back(!of_column.empty() ? Numbers() : other != given.end() ? other->second : r[name.c_str()]);
  }
  std::size_t count = 0;
  for (const Numbers& column : values) {
    count = std::max(count, column.size());
  }
  if (columns.empty() || count == 0 || count > MATRIX_ROWS) {
    return;
  }
  Texts together(count);
  for (const auto& column : texts) {
    for (std::size_t i = 0; i < count; i++) {
      together[i] += (together[i].empty() ? "" : " ") + column.second[i];
    }
  }
  const bool apart = std::set<std::string>(together.begin(), together.end()).size() == count;
  if (names.empty()) {
    names = row_names_of(together);
    for (std::size_t i = 0; i < count && (texts.empty() || !apart); i++) {
      names[i] = "r" + std::to_string(i + 1);
    }
    for (const auto& column : texts) {
      if (!apart) {
        Texts known;
        for (const std::string& text : column.second) {
          if (!contains(known, text)) {
            known.push_back(text);
          }
          values[column.first].push_back(static_cast<double>(std::find(known.begin(), known.end(), text) - known.begin()) + 1);
        }
      }
    }
  }
  Texts kept;
  Rows of_kept;
  for (std::size_t j = 0; j < columns.size(); j++) {
    if (!values[j].empty()) {
      kept.push_back(columns[j]);
      of_kept.push_back(values[j]);
    }
  }
  session().add_matrix("m_" + table, across(of_kept), names, kept);
}

// generate(stub): what a check has per observation, as the new variables stub_<R's name>
class PerObservation {
 public:
  explicit PerObservation(const Options& options) : stub_(options.word("generate", "")) {}
  bool wanted() const { return !stub_.empty(); }
  Texts names(const Texts& names) const {
    Texts out;
    for (const std::string& name : names) {
      out.push_back(stub_ + "_" + name);
    }
    return out;
  }
  void announce(const Texts& names_of_r) const {
    if (wanted()) {
      check_new_names(names(names_of_r));
    }
  }
  // values: of these observations (or none)
  void add(const std::string& name, const Numbers& values, const std::vector<int>& rows) {
    if (wanted() && values.size() == rows.size()) {
      names_.push_back(stub_ + "_" + name);
      columns_.emplace_back();
      for (std::size_t i = 0; i < rows.size(); i++) {
        columns_.back()[rows[i]] = values[i];
      }
    }
  }
  void add_columns(const std::string& name, const Numbers& matrix, const std::vector<int>& rows) {
    const int n = static_cast<int>(rows.size());
    const Rows columns = wanted() && n > 0 ? columns_of(matrix, n, static_cast<int>(matrix.size() / rows.size())) : Rows();
    for (std::size_t j = 0; j < columns.size(); j++) {
      add(name + std::to_string(j + 1), columns[j], rows);
    }
  }
  void give() const {
    if (names_.empty()) {
      return;
    }
    std::set<int> all;
    for (const auto& column : columns_) {
      for (const auto& one : column) {
        all.insert(one.first);
      }
    }
    NewVariables& v = session().variables;
    v.names = names_;
    v.rows.assign(all.begin(), all.end());
    for (const auto& column : columns_) {
      v.columns.emplace_back();
      for (const int row : v.rows) {
        const auto found = column.find(row);
        v.columns.back().push_back(found == column.end() ? NONE : found->second);
      }
    }
  }

 private:
  std::string stub_;
  Texts names_;
  std::vector<std::map<int, double>> columns_;  // by observation
};

// R's text of the results, of a long table its first MATRIX_ROWS lines, as R cuts what it prints (max.print)
void say_check(const Results& r, const Options& options) {
  const int digits = options.integer("digits", 0);
  if (options.has("digits") && (digits < 1 || digits > 15)) {
    throw Fail(198, "digits() must be between 1 and 15");
  }
  const std::string text = text_of([&](char* buffer, std::size_t* bytes) { return bart_check_text(r.get(), digits, buffer, bytes); });
  std::istringstream lines(text);
  std::size_t shown = 0, left = 0;
  for (std::string line; std::getline(lines, line);) {
    if (shown <= MATRIX_ROWS) {
      say(line);
      shown++;
    } else {
      left++;
    }
  }
  if (left > 0) {
    say(format("(%d more lines are not shown: generate() keeps all of it)", static_cast<int>(left)));
  }
}

// The figures of a check, each a graph of its own: name(), or name()_<part> where a check has several
void draw_check(const Results& r, const Options& options, const Texts& parts = {}) {
  Session& s = session();
  s.set("num_commands", 0.0);
  if (options.has("noplot")) {
    if (options.has("name")) {
      throw Fail(198, "name() is for the graph, which noplot leaves out");
    }
    return;
  }
  const std::string name = options.word("name", "bartmachine");
  Drawing all;
  std::size_t panels = 1, length = 1;
  for (int32_t i = 0; i < bart_num_check_figures(r.get()); i++) {
    bart_figure* figure = nullptr;
    check(bart_plot_check(r.get(), i, &figure));
    const Json described = Json::parse(description_of(FigurePointer(figure).get()));
    Drawing one = draw({described}, parts.empty() ? name : name + "_" + parts.at(size(i)), 1, s.stata_version() >= 15, panels, true);
    panels += described["panels"].items().size();
    all.names.insert(all.names.end(), one.names.begin(), one.names.end());
    all.columns.insert(all.columns.end(), one.columns.begin(), one.columns.end());
    all.commands.insert(all.commands.end(), one.commands.begin(), one.commands.end());
  }
  for (const Numbers& column : all.columns) {
    length = std::max(length, column.size());
  }
  for (Numbers& column : all.columns) {
    column.resize(length, NONE);
  }
  pending() = std::move(all);
  s.set("num_commands", static_cast<double>(pending().commands.size()));
}

// The classes of a model, whose probabilities check_calibration keeps; 0: it predicts numbers
std::size_t num_classes_of(const Fitted& fitted) {
  return fitted.multiclass != nullptr ? class_labels(fitted.multiclass.get()).size()
         : fitted.ordinal()           ? size(bart_extended_num_labels(fitted.extended.get()))
         : fitted.classification()    ? 2
                                      : 0;
}

// check_calibration [depvar] [if] [in] [, new_exposure(varname|#) new_y_upper(varname) k_folds(#) folds_vec(varname) num_bins(#) num_groups(#) coverage_level(#) level(#) seed(#) digits(#) generate(stub) noplot name(name)
// threads(#) nolog]: with depvar new data, else the data of the fit out of fold
void check_calibration() {
  Session& s = session();
  const Fitted& fitted = current(true);
  const Options options = read_options(with({{"new_exposure", "word"}, {"new_y_upper", "word"}, {"k_folds", "word"}, {"folds_vec", "word"}, {"num_bins", "int"}, {"num_groups", "int"},
                                             {"coverage_level", "real"}, {"level", "real"},
                                             {"seed", "int"}, {"digits", "int"}, {"generate", "word"}, {"noplot", "flag"}, {"name", "word"}}, COMMON), false);
  PerObservation kept(options);
  Texts names = num_classes_of(fitted) > 0 ? numbered("p_hat", num_classes_of(fitted)) : Texts{"pit"};
  if (s.get("depvar").empty()) {
    names.emplace_back("folds");
  }
  kept.announce(names);
  CheckArguments arguments;
  arguments.read(options);
  arguments.o.conf_level = options.conf_level();
  arguments.o.num_bins = options.integer("num_bins", arguments.o.num_bins);
  arguments.o.num_groups = options.integer("num_groups", arguments.o.num_groups);
  arguments.o.coverage_level = options.number("coverage_level", arguments.o.coverage_level);
  Numbers exposure, upper;
  const CheckedRows data = checked_rows(fitted, options, arguments, exposure, upper);
  bart_results* out = nullptr;
  {
    const auto model = of_any_kind(fitted);
    Progress progress(options.log());
    check(bart_check_calibration(model.first, model.second, data.training.get(), &arguments.o, options.threads(), &Progress::report, &progress, &out));
  }
  const Results r(out);
  say_check(r, options);
  say_left_out(data.fresh.data.rows.size(), data.fresh.rows.size());
  const Texts shown = r.texts("shown_levels");
  for (const char* table : {"table", "bins", "histogram", "coverage", "coverage_by_prediction"}) {
    table_matrix(r, table);
  }
  if (!shown.empty()) {
    s.add_matrix("m_calibration_error", across({r["calibration_error"]}), row_names_of(shown), {"calibration_error"});
  }
  s.set("n", static_cast<double>(data.rows().size()));
  s.set("levels", quoted_words(r.texts("levels")));
  if (shown.empty()) {
    kept.add("pit", r["pit"], data.rows());
  } else {
    kept.add_columns("p_hat", r["p_hat"], data.rows());
  }
  if (r.has("folds")) {
    kept.add("folds", r["folds"], data.rows());
  }
  kept.give();
  draw_check(r, options);
}

// log_predictive_density [depvar] [if] [in] [, new_exposure(varname|#) new_y_upper(varname) k_folds(#) folds_vec(varname) seed(#) digits(#) generate(stub) threads(#) nolog]
void log_predictive_density() {
  Session& s = session();
  const Fitted& fitted = current(true);
  const Options options = read_options(with({{"new_exposure", "word"}, {"new_y_upper", "word"}, {"k_folds", "word"}, {"folds_vec", "word"}, {"seed", "int"}, {"digits", "int"},
                                             {"generate", "word"}}, COMMON), false);
  PerObservation kept(options);
  kept.announce(s.get("depvar").empty() ? Texts{"pointwise", "folds"} : Texts{"pointwise"});
  CheckArguments arguments;
  arguments.read(options);
  Numbers exposure, upper;
  const CheckedRows data = checked_rows(fitted, options, arguments, exposure, upper);
  bart_results* out = nullptr;
  {
    const auto model = of_any_kind(fitted);
    Progress progress(options.log());
    check(bart_log_predictive_density(model.first, model.second, data.training.get(), &arguments.o, options.threads(), &Progress::report, &progress, &out));
  }
  const Results r(out);
  say_check(r, options);
  say_left_out(data.fresh.data.rows.size(), data.fresh.rows.size());
  s.set("log_density", r["table.log_density"].at(0));
  s.set("se", r["table.se"].at(0));
  s.set("mean", r["table.mean"].at(0));
  s.set("n", r["table.n"].at(0));
  kept.add("pointwise", r["pointwise"], data.rows());
  if (r.has("folds")) {
    kept.add("folds", r["folds"], data.rows());
  }
  kept.give();
}

// check_posterior_predictive [using filename] [, statistics(names) predictions(in_sample|out_of_fold) k_folds(#) folds_vec(varname) num_draws(#) level(#) seed(#) digits(#)
// replace noplot name(name) threads(#) nolog]. A function of the user's as a statistic has no natural form in Stata.
void check_posterior_predictive() {
  Session& s = session();
  const Fitted& fitted = current(true);
  const Options options = read_options(with({{"statistics", "words"}, {"predictions", "word"}, {"k_folds", "word"}, {"folds_vec", "word"}, {"num_draws", "int"}, {"level", "real"},
                                             {"seed", "int"}, {"digits", "int"}, {"replace", "flag"}, {"noplot", "flag"}, {"name", "word"}}, COMMON), false);
  const std::string path = table_path(options), how = options.word("predictions", "in_sample");
  if (how != "in_sample" && how != "out_of_fold") {
    throw Fail(198, "predictions() must be in_sample or out_of_fold");
  }
  CheckArguments arguments;
  arguments.read(options);
  bart_check_options& o = arguments.o;
  o.conf_level = options.conf_level();
  o.out_of_fold = how == "out_of_fold" ? 1 : 0;
  o.num_draws = options.integer("num_draws", o.num_draws);
  const Texts statistics = options.mine["statistics"].texts();
  const std::vector<const char*> names = pointers(statistics);
  o.statistics = names.empty() ? nullptr : names.data();
  o.num_statistics = static_cast<int32_t>(names.size());
  const std::string folds_vec = options.word("folds_vec", "");
  const TrainingRows data = training_rows(fitted, s.get("touse"), {folds_vec});
  arguments.read_folds(folds_vec, data.rows);
  bart_results* out = nullptr;
  {
    const auto model = of_any_kind(fitted);
    Progress progress(options.log());
    check(bart_check_posterior_predictive(model.first, model.second, data.get(), &o, options.threads(), &Progress::report, &progress, &out));
  }
  const Results r(out);
  say_check(r, options);
  table_matrix(r, "table");
  const Texts used = r.texts("table.statistic");
  const Numbers replicated = r["replicated"];
  const int sets = static_cast<int>(replicated.size() / used.size());
  const Rows by_set = rows_of(replicated, sets, static_cast<int>(used.size()));
  if (by_set.size() <= MATRIX_ROWS) {
    s.add_matrix("m_replicated", by_set, numbered("set", by_set.size()), used);
  }
  if (!path.empty()) {
    write_table(path, stripe_names(used), by_set);
    say("the statistics of the " + std::to_string(sets) + " simulated sets written to " + path + ": read them with import delimited");
  }
  s.set("n", static_cast<double>(data.rows.size()));
  s.set("statistics", join(used));
  draw_check(r, options);
}

// check_survival_predictions [timevar eventvar] [if] [in] [, times(numlist) num_groups(#) nolog_scale k_folds(#) folds_vec(varname) level(#) seed(#) digits(#) generate(stub) noplot name(name)
// threads(#) nolog]: with the time and the event new data, else the data of the fit out of fold
void check_survival_predictions() {
  Session& s = session();
  const Fitted& fitted = current(true);
  const Options options = read_options(with({{"times", "reals"}, {"num_groups", "int"}, {"nolog_scale", "flag"}, {"k_folds", "word"}, {"folds_vec", "word"}, {"level", "real"},
                                             {"seed", "int"}, {"digits", "int"}, {"generate", "word"}, {"noplot", "flag"}, {"name", "word"}}, COMMON), false);
  const std::string time = s.get("depvar"), event = s.get("secondvar"), folds_vec = options.word("folds_vec", "");
  const bool is_new = !time.empty();
  PerObservation kept(options);
  kept.announce(is_new ? Texts{"survival1"} : Texts{"survival1", "folds"});
  CheckArguments arguments;
  arguments.read(options);
  bart_check_options& o = arguments.o;
  o.conf_level = options.conf_level();
  o.num_groups = options.integer("num_groups", o.num_groups);
  o.log_scale = options.has("nolog_scale") ? 0 : o.log_scale;
  const Numbers times = options.mine["times"].numbers();
  o.times = times.empty() ? nullptr : times.data();
  o.num_times = static_cast<int32_t>(times.size());
  TrainingRows training;
  NewData data;
  std::unique_ptr<Table> new_table;
  std::vector<int> rows;
  Numbers new_time;
  std::vector<int32_t> new_event;
  if (is_new) {
    need_all(fitted.indepvars, {time, event}, fitted.factorvars);
    data = new_data(fitted);
    const Numbers all_times = numeric(time, data.rows), all_events = numeric(event, data.rows);
    std::vector<int> known;
    for (std::size_t i = 0; i < data.keep.size(); i++) {
      const std::size_t at = size(data.keep[i]);
      if (std::isnan(all_times[at]) || std::isnan(all_events[at])) {
        continue;
      }
      known.push_back(static_cast<int>(i));
      rows.push_back(data.rows[at]);
      new_time.push_back(all_times[at]);
      new_event.push_back(all_events[at] == 0 ? 0 : all_events[at] == 1 ? 1 : 2);  // another number is the engine's refusal
    }
    if (rows.empty()) {
      throw Fail(2000, "no observations");
    }
    data.x = data.x.at(known);
    new_table.reset(new Table(data.x, true));
    o.new_data = new_table->get();
    o.new_time = new_time.data();
    o.num_new_time = static_cast<int32_t>(new_time.size());
    o.new_event = new_event.data();
    o.num_new_event = static_cast<int32_t>(new_event.size());
  } else {
    training = training_rows(fitted, s.get("touse"), {folds_vec});
    arguments.read_folds(folds_vec, training.rows);
    rows = training.rows;
  }
  bart_results* out = nullptr;
  {
    const auto model = of_any_kind(fitted);
    Progress progress(options.log());
    check(bart_check_survival_predictions(model.first, model.second, training.get(), &o, options.threads(), &Progress::report, &progress, &out));
  }
  const Results r(out);
  say_check(r, options);
  say_left_out(data.rows.size(), is_new ? rows.size() : 0);
  for (const char* table : {"summary", "risk_groups", "brier", "curves"}) {
    table_matrix(r, table);
  }
  s.set("n", static_cast<double>(rows.size()));
  s.set("title", join(r.texts("title")));
  kept.add_columns("survival", r["survival"], rows);
  if (r.has("folds")) {
    kept.add("folds", r["folds"], rows);
  }
  kept.give();
  draw_check(r, options, {"brier", "risk_groups"});
}

// check_causal_assumptions [, estimand(ATE|ATT|ATC) propensity(varname|model) k_folds(#) folds_vec(varname) level(#) seed(#) digits(#) generate(stub) noplot name(name) threads(#) nolog]
void check_causal_assumptions() {
  Session& s = session();
  const Fitted& fitted = current(true);
  const Options options = read_options(with({{"estimand", "word"}, {"propensity", "word"}, {"k_folds", "word"}, {"folds_vec", "word"}, {"level", "real"}, {"seed", "int"},
                                             {"digits", "int"}, {"generate", "word"}, {"noplot", "flag"}, {"name", "word"}}, COMMON), false);
  const Texts estimands = {"ate", "att", "atc"};
  const auto estimand = std::find(estimands.begin(), estimands.end(), lowercase(options.word("estimand", "ATE")));
  if (estimand == estimands.end()) {
    throw Fail(198, "estimand() must be ATE, ATT or ATC");
  }
  const std::string given = options.word("propensity", ""), folds_vec = options.word("folds_vec", "");
  const bool of_model = given == "model";
  PerObservation kept(options);
  kept.announce({"propensity", "weights"});
  CheckArguments arguments;
  arguments.read(options);
  bart_check_options& o = arguments.o;
  o.conf_level = options.has("level") ? options.conf_level() : o.conf_level;  // else that of the model
  o.estimand = static_cast<int32_t>(estimand - estimands.begin());
  o.model_propensity = of_model ? 1 : 0;
  const TrainingRows data = training_rows(fitted, s.get("touse"), {folds_vec, of_model ? "" : given});
  arguments.read_folds(folds_vec, data.rows);
  Numbers scores;
  if (!given.empty() && !of_model && !data.rows.empty()) {
    scores = numeric(given, data.rows);
    o.propensity = scores.data();
    o.num_propensity = static_cast<int32_t>(scores.size());
  }
  bart_results* out = nullptr;
  {
    const auto model = of_any_kind(fitted);
    Progress progress(options.log());
    check(bart_check_causal_assumptions(model.first, model.second, data.get(), &o, options.threads(), &Progress::report, &progress, &out));
  }
  const Results r(out);
  say_check(r, options);
  for (const char* table : {"overlap", "balance", "sensitivity", "benchmarks"}) {
    table_matrix(r, table);
  }
  s.set("n", static_cast<double>(data.rows.size()));
  s.set("title", join(r.texts("title")));
  s.set("estimand", join(r.texts("estimand")));
  s.set("propensity_source", join(r.texts("propensity_source")));
  kept.add("propensity", r["propensity"], data.rows);
  kept.add("weights", r["weights"], data.rows);
  kept.give();
  draw_check(r, options, {"overlap", "balance", "sensitivity"});
}

// check_systematic_error_regions [depvar] [if] [in] [, new_exposure(varname|#) search_in(varlist) max_depth(#) min_size(#) num_sign_flips(#) k_folds(#) folds_vec(varname) level(#) seed(#)
// digits(#) generate(stub) noplot name(name) threads(#) nolog]: with depvar new data, else the data of the fit out of fold
void check_systematic_error_regions() {
  Session& s = session();
  const Fitted& fitted = current(true);
  const Options options = read_options(with({{"new_exposure", "word"}, {"search_in", "words"}, {"max_depth", "int"}, {"min_size", "int"}, {"num_sign_flips", "int"}, {"k_folds", "word"},
                                             {"folds_vec", "word"}, {"level", "real"}, {"seed", "int"}, {"digits", "int"}, {"generate", "word"}, {"noplot", "flag"}, {"name", "word"}}, COMMON), false);
  PerObservation kept(options);
  kept.announce(s.get("depvar").empty() ? Texts{"errors", "region_of_record", "folds"} : Texts{"errors", "region_of_record"});
  CheckArguments arguments;
  arguments.read(options);
  bart_check_options& o = arguments.o;
  o.conf_level = options.conf_level();
  o.max_depth = options.integer("max_depth", o.max_depth);
  if (options.has("min_size")) {
    o.min_size = options.integer("min_size", 0);
    if (o.min_size < 2) {  // 0 is the engine's word for the default
      throw Fail(198, "min_size() must be at least 2");
    }
  }
  o.num_sign_flips = options.integer("num_sign_flips", o.num_sign_flips);
  Texts search, factors;  // i.varname: a factor
  for (std::string v : options.mine["search_in"].texts()) {
    if (v.compare(0, 2, "i.") == 0) {
      v = v.substr(2);
      factors.push_back(v);
    }
    search.push_back(v);
  }
  if (!search.empty()) {
    session().need(search, factors);
  }
  Numbers exposure, upper;
  const CheckedRows data = checked_rows(fitted, options, arguments, exposure, upper, search);
  Predictors elsewhere;
  std::unique_ptr<Table> search_in;
  if (!search.empty() && !data.rows().empty()) {
    elsewhere = predictors(search, factors, data.rows());
    search_in.reset(new Table(elsewhere, false));
    o.search_in = search_in->get();
  }
  bart_results* out = nullptr;
  {
    const auto model = of_any_kind(fitted);
    Progress progress(options.log());
    check(bart_check_systematic_error_regions(model.first, model.second, data.training.get(), &o, options.threads(), &Progress::report, &progress, &out));
  }
  const Results r(out);
  say_check(r, options);
  say_left_out(data.fresh.data.rows.size(), data.fresh.rows.size());
  const Texts regions = r.texts("table.region");
  table_matrix(r, "table", numbered("region", regions.size()));
  s.set("n", static_cast<double>(data.rows().size()));
  s.set("regions", quoted_words(regions));
  kept.add("errors", r["errors"], data.rows());
  kept.add("region_of_record", r["region_of_record"], data.rows());
  if (r.has("folds")) {
    kept.add("folds", r["folds"], data.rows());
  }
  kept.give();
  draw_check(r, options);
}

// check_extrapolation [if] [in] [, digits(#) generate(stub) noplot name(name) threads(#) nolog]: the observations chosen against those of the fit
void check_extrapolation() {
  Session& s = session();
  const Fitted& fitted = current(true);
  const Options options = read_options(with({{"digits", "int"}, {"generate", "word"}, {"noplot", "flag"}, {"name", "word"}}, COMMON), false);
  PerObservation kept(options);
  kept.announce({"dissimilarity", "flagged", "nearest", "outside", "training"});
  need_all(fitted.indepvars, {s.get("esample")}, fitted.factorvars);
  const TrainingRows training = training_rows(fitted, s.get("esample"));
  const NewData data = new_data(fitted);
  if (data.keep.empty()) {
    throw Fail(2000, "no observations");
  }
  std::vector<int> rows;
  for (const int i : data.keep) {
    rows.push_back(data.rows[size(i)]);
  }
  const Table new_table(data.x, true);
  CheckArguments arguments;
  arguments.o.new_data = new_table.get();
  bart_results* out = nullptr;
  const auto model = of_any_kind(fitted);
  check(bart_check_extrapolation(model.first, model.second, training.get(), &arguments.o, options.threads(), &out));
  const Results r(out);
  say_check(r, options);
  say_left_out(data.rows.size(), rows.size());
  Texts of_rows;
  for (const int row : rows) {
    of_rows.push_back("obs" + std::to_string(row + 1));
  }
  Numbers nearest = r["table.nearest"];  // among the observations of the fit: here the observation of the dataset
  for (double& v : nearest) {
    v = std::isnan(v) ? v : static_cast<double>(training.rows.at(static_cast<std::size_t>(v) - 1)) + 1;
  }
  table_matrix(r, "table", of_rows, {{"nearest", nearest}});
  const Texts outside = r.texts("table.outside"), features = r.texts("features");
  s.add_matrix("m_feature_weights", across({r["weights"]}), features, {"weight"});
  s.set("threshold", r["threshold"].at(0));
  s.set("n", static_cast<double>(rows.size()));
  // the names of the predictors outside their range as the value labels 1, 2, ... of a variable
  Texts known;
  Numbers codes;
  for (const std::string& names : outside) {
    if (!names.empty() && !contains(known, names)) {
      known.push_back(names);
    }
    codes.push_back(names.empty() ? NONE : static_cast<double>(std::find(known.begin(), known.end(), names) - known.begin()) + 1);
  }
  s.set("outside", quoted_words(known));
  s.set("labelled", kept.wanted() && !known.empty() ? kept.names({"outside"})[0] : "");  // the variable that gets them as value labels
  kept.add("dissimilarity", r["table.dissimilarity"], rows);
  kept.add("flagged", r["table.flagged"], rows);
  kept.add("nearest", nearest, rows);
  kept.add("outside", codes, rows);
  kept.add("training", r["training"], training.rows);
  kept.give();
  draw_check(r, options);
}

// The text of R's summary() of a model, but for a causal forest
std::string text_of_summary(const Fitted& fitted, double rule) {
  const Texts labels = names_of_two(fitted);
  return text_of([&](char* buffer, std::size_t* bytes) {
    return fitted.multiclass != nullptr ? bart_multiclass_summary(fitted.multiclass.get(), buffer, bytes)
           : fitted.wrapper != nullptr  ? bart_wrapper_summary_text(fitted.wrapper.get(), buffer, bytes)
           : fitted.extended != nullptr ? bart_extended_summary(fitted.extended.get(), buffer, bytes)
           : fitted.bcf != nullptr      ? bart_bcf_summary_text(fitted.bcf.get(), buffer, bytes)
                                        : bart_summary(fitted.model.get(), labels.empty() ? nullptr : labels[0].c_str(), labels.empty() ? nullptr : labels[1].c_str(),
                                                       rule, buffer, bytes);
  });
}

// The macros of the held-out errors, whose names Stata limits, and the names of the results
constexpr std::pair<const char*, const char*> HELD_OUT[] = {{"held_out_n", "held_out_n"}, {"held_out_rmse", "held_out_rmse"}, {"held_out_coverage", "held_out_coverage"},
                                                            {"held_out_error", "held_out_misclassification_error"}, {"held_out_brier", "held_out_brier_score"}};

// The held-out errors of R's summary(new_data = , new_y = ): of the predictions of the observations chosen for depvar. Shows R's lines of them
void held_out(const Fitted& fitted, const std::string& depvar, double rule, int threads) {
  Session& s = session();
  const NewResponses given = new_responses(fitted, depvar);
  const Predictors& x = given.data.x;
  const Numbers& y = given.y;
  const std::vector<int32_t> codes = fitted.multiclass != nullptr ? std::vector<int32_t>(y.begin(), y.end()) : std::vector<int32_t>();
  const Table at(x, true);
  bart_results* out = nullptr;
  check(fitted.multiclass != nullptr ? bart_multiclass_held_out_errors(fitted.multiclass.get(), at.get(), codes.data(), threads, &out)
        : fitted.extended != nullptr ? bart_extended_held_out_errors(fitted.extended.get(), at.get(), y.data(), threads, &out)
                                     : bart_held_out_errors(fitted.model.get(), at.get(), y.data(), rule, threads, &out));
  const Results errors(out);
  for (const auto& [name, result] : HELD_OUT) {
    if (bart_results_index(errors.get(), result) >= 0) {
      s.set(name, errors[result].at(0));
    }
  }
  const std::string without = text_of_summary(fitted, rule);
  const std::string with = text_of([&](char* buffer, std::size_t* bytes) { return bart_summary_with_held_out(without.c_str(), errors.get(), buffer, bytes); });
  say_lines(with.substr(with.rfind("held-out statistics")));
  say_unreliable_means(errors, y.size());  // the RMSE is that of these means
}

// bartmachine_summary [depvar] [if] [in] [, prob_rule_class(#) type(splits|trees) level(#) threads(#)]: the numbers of the list that R's summary() returns, with those of
// glance() and the table of tidy(); with depvar also the held-out errors at these observations
void summary_values() {
  Session& s = session();
  const Fitted& fitted = current(true);
  const Options options = read_options({{"prob_rule_class", "real"}, {"type", "word"}, {"level", "real"}, {"threads", "int"}}, false);
  const std::string test_response = s.get("depvar");
  const bool causal = fitted.kind() == "causal" || fitted.bcf != nullptr;
  const bart_model* const trees = fitted.trees();
  if (trees == nullptr && fitted.multiclass == nullptr && !causal) {
    throw Fail(198, "bartmachine_summary is for the models of bart_machine, bart_machine_causal and bart_machine_bcf; bart_machine shows the summary of the others again");
  }
  if (options.has("prob_rule_class") && fitted.model == nullptr) {
    throw Fail(198, "prob_rule_class() is for a classification of two classes");
  }
  if (options.has("type") && trees == nullptr) {
    throw Fail(198, "type() is for the models of bart_machine, but not of three or more classes");
  }
  if (options.has("level") && !causal) {
    throw Fail(198, "level() is for the models of bart_machine_causal and bart_machine_bcf");
  }
  bart_results* out = nullptr;
  check(fitted.bcf != nullptr          ? bart_bcf_results(fitted.bcf.get(), &out)
        : causal                       ? bart_wrapper_summary(fitted.wrapper.get(), &out)
        : fitted.multiclass != nullptr ? bart_multiclass_summary_values(fitted.multiclass.get(), &out)
        : fitted.extended != nullptr   ? bart_extended_summary_values(fitted.extended.get(), &out)
                                       : bart_summary_values(fitted.model.get(), options.number("prob_rule_class", 0.5), &out));
  const Results r(out);
  const auto value = [&](const char* name) { return !causal && bart_results_index(r.get(), name) >= 0 ? r[name].at(0) : NONE; };
  for (const char* name : {"n", "p", "num_trees", "num_burn_in", "num_samples", "num_chains", "num_cores", "thin", "time_to_build", "use_missing_data", "rhat", "sampling_error", "sig_sq_est", "sigsq_mean", "noise_sd_min", "noise_sd_median", "noise_sd_max", "num_clusters_mean", "variance_prior_sd", "L1_err", "L2_err", "rmse", "PseudoRsq", "normality_p_val", "zero_mean_p_val", "misclassification_error", "quantile", "prior_k", "check_loss", "PseudoR1", "share_below"}) {
    s.set(name, value(name));
  }
  for (const auto& [name, result] : HELD_OUT) {
    s.set(name, NONE);
  }
  if (!test_response.empty()) {
    if (causal) {
      throw Fail(198, "the held-out errors are for the models of bart_machine: give no response");
    }
    held_out(fitted, test_response, options.number("prob_rule_class", 0.5), options.threads());
  }
  s.set("sigma", std::isnan(fitted.quantile()) ? std::sqrt(value("sigsq_mean")) : NONE);  // else that of the working errors
  s.set("pred_type", causal ? "causal" : fitted.multiclass != nullptr ? "multiclass" : fitted.ordinal() ? "ordinal" : fitted.classification() ? "classification" : "regression");
  s.set("has_k", 0.0);
  s.set("has_confusion", 0.0);
  s.set("has_tidy", 0.0);
  if (causal) {
    if (bart_results_index(r.get(), "estimates") < 0) {
      throw Fail(198, "a causal forest from a file has only the draws of the average effect: bartmachine_draws, effects");
    }
    // of a forest that leaves flagged units out, the draws of the effect of the others
    const Numbers ate = r[fitted.bcf != nullptr ? "averaged_ate_draws" : "ate_draws"], att = r["att_draws"], atc = r["atc_draws"], averaged = r["num_averaged"];
    Numbers draws;
    for (std::size_t g = 0; g < ate.size(); g++) {
      draws.insert(draws.end(), {ate[g], att[g], atc[g]});
    }
    Numbers e(12);
    // as R's tidy(), from the draws, also at the level of the fit
    const double conf_level = options.has("level") ? options.conf_level() : fitted.bcf != nullptr ? fitted.conf_level : r["conf_level"].at(0);
    check(bart_summarize_draws(draws.data(), 3, static_cast<int32_t>(ate.size()), conf_level, e.data()));
    Rows rows;
    for (std::size_t i = 0; i < 3; i++) {
      rows.push_back({e[i], e[3 + i], e[6 + i], e[9 + i], averaged[i]});
    }
    s.add_matrix("m_tidy", rows, {"ATE", "ATT", "ATC"}, {"estimate", "std_error", "conf_low", "conf_high", "n"});
    s.set("has_tidy", 1.0);
    return;
  }
  if (bart_results_index(r.get(), "k") >= 0) {
    s.add_matrix("m_k", {r["k"]}, {"k"}, {"mean", "lower", "upper"});
    s.set("has_k", 1.0);
  }
  if (bart_results_index(r.get(), "confusion_matrix") >= 0) {
    const Numbers m = r["confusion_matrix"];
    const int K = static_cast<int>(std::lround(std::sqrt(static_cast<double>(m.size()))));
    Texts names = numbered("class", size(K - 1));
    names.emplace_back("error");
    s.add_matrix("m_confusion", rows_of(m, K, K), names, names);
    s.set("has_confusion", 1.0);
  }
  if (trees != nullptr) {  // R's tidy(): a row per feature, the most used first, ties in the order of the features
    const int G = bart_num_samples(trees), p = bart_num_features(trees), count_trees = counts_trees(options) ? 1 : 0;
    std::vector<int32_t> counts(size(G, p));
    check(bart_inclusion_counts(trees, count_trees, counts.data()));
    const Numbers shares = inclusion_proportions(trees, count_trees != 0);
    std::vector<int> order(size(p));
    std::iota(order.begin(), order.end(), 0);
    std::stable_sort(order.begin(), order.end(), [&](int a, int b) { return shares[size(a)] > shares[size(b)]; });
    Rows rows;
    const Texts features = fitted.features();
    Texts terms;
    for (const int j : order) {
      double count = 0;
      for (int g = 0; g < G; g++) {
        count += counts[size(g) + size(G, j)];
      }
      rows.push_back({shares[size(j)], count});
      terms.push_back(features[size(j)]);
    }
    if (rows.size() <= MATRIX_ROWS) {
      s.add_matrix("m_tidy", rows, terms, {"inclusion_proportion", "count"});
      s.set("has_tidy", 1.0);
    }
  }
}

// ---- Errors, the summary, the check of the installation

// The errors of the probabilities (a vector per class, whose values of the response are outcomes) of the values y
void errors_of_probabilities(const Numbers& y, const Rows& columns, const Numbers& outcomes, const std::string& title) {
  Session& s = session();
  const std::size_t K = outcomes.size();
  std::vector<int32_t> codes;
  for (const double v : y) {
    codes.push_back(static_cast<int32_t>(std::find(outcomes.begin(), outcomes.end(), v) - outcomes.begin()));
  }
  Numbers prob;
  for (const Numbers& column : columns) {
    prob.insert(prob.end(), column.begin(), column.end());
  }
  const int n = static_cast<int>(y.size()), num_classes = static_cast<int>(outcomes.size());
  bart_results* out = nullptr;
  check(bart_multiclass_errors(codes.data(), prob.data(), n, num_classes, &out));
  const Results r(out);
  Texts classes;
  for (const double v : outcomes) {
    classes.push_back("c" + shortest(v));
  }
  s.add_matrix("m_counts", rows_of(r["counts"], num_classes, num_classes), classes, classes);
  // the Brier score adds over the classes: in the order of their values, so that it is the same to the last bit in whatever order the variables are given
  std::vector<std::size_t> by_value(K);
  std::iota(by_value.begin(), by_value.end(), std::size_t{0});
  std::sort(by_value.begin(), by_value.end(), [&](std::size_t a, std::size_t b) { return outcomes[a] < outcomes[b]; });
  std::vector<int32_t> place(K);
  Numbers sorted_prob;
  for (std::size_t k = 0; k < K; k++) {
    place[by_value[k]] = static_cast<int32_t>(k);
    const auto from = prob.begin() + static_cast<std::ptrdiff_t>(by_value[k] * y.size());
    sorted_prob.insert(sorted_prob.end(), from, from + n);
  }
  std::vector<int32_t> sorted_codes;
  for (const int32_t code : codes) {
    sorted_codes.push_back(place[size(code)]);
  }
  bart_results* sorted_out = nullptr;
  check(bart_multiclass_errors(sorted_codes.data(), sorted_prob.data(), n, num_classes, &sorted_out));
  const double misclassified = r["misclassified"].at(0), brier = Results(sorted_out)["brier"].at(0), log_loss = r["log_loss"].at(0);
  s.set("n", static_cast<double>(n));
  s.set("classification", 1.0);
  s.set("misclassification_error", misclassified);
  s.set("brier_score", brier);
  s.set("log_loss", log_loss);
  say(title);
  say(format("  misclassification_error = %.7g   brier_score = %.7g   log_loss = %.7g", misclassified, brier, log_loss));
}

// bart_predict_for_test_data depvar p1 p2 p3 ..., classification [outcomes(numlist)]: of the probabilities of three or more classes. outcomes() says of which values of
// depvar they are, in the order of the variables; by default those of the classes of the current model
void errors_of_classes(const Options& options, const Texts& names) {
  Session& s = session();
  if (options.has("positive") || options.has("prob_rule_class")) {
    throw Fail(198, "positive() and prob_rule_class() are for two classes");
  }
  const std::size_t K = names.size() - 1;
  Numbers outcomes = options.mine["outcomes"].numbers();
  const auto found = models().find(s.get("model"));
  if (outcomes.empty() && found != models().end() && found->second->multiclass != nullptr) {
    outcomes = values_of_classes(*found->second, class_labels(found->second->multiclass.get()));
  }
  if (outcomes.size() != K || std::any_of(outcomes.begin(), outcomes.end(), [](double v) { return std::isnan(v); })) {
    throw Fail(198, "option outcomes(numlist) is required: the values of " + names[0] + " whose probabilities the variables are, in their order");
  }
  need_all(names, {}, {});
  const std::vector<int> rows = estimation_rows();
  Rows given;
  for (const std::string& name : names) {
    given.push_back(numeric(name, rows));
  }
  std::vector<std::size_t> used;
  for (std::size_t i = 0; i < rows.size(); i++) {
    if (std::any_of(given.begin(), given.end(), [&](const Numbers& column) { return std::isnan(column[i]); })) {
      continue;
    }
    if (std::find(outcomes.begin(), outcomes.end(), given[0][i]) == outcomes.end()) {
      throw Fail(198, names[0] + " has the value " + shortest(given[0][i]) + ", which is none of the classes");
    }
    used.push_back(i);
  }
  if (used.empty()) {
    throw Fail(2000, "no observations");
  }
  Numbers y;
  Rows prob_of;
  for (const std::size_t i : used) {
    y.push_back(given[0][i]);
  }
  for (std::size_t k = 1; k <= K; k++) {
    prob_of.emplace_back();
    for (const std::size_t i : used) {
      prob_of.back().push_back(given[k][i]);
    }
  }
  errors_of_probabilities(y, prob_of, outcomes, format("Errors of the probabilities of the %d classes of %s (%d observations), as R's:", static_cast<int>(K), names[0].c_str(),
                                                       static_cast<int>(used.size())));
}

// The errors of a regression (of a quantile, unless that is NaN), or of the probabilities prob that y is 1
void regression_errors(const Numbers& y, const Numbers& prediction, const std::string& title, double quantile = NONE) {
  Session& s = session();
  const int n = static_cast<int>(y.size());
  double e[4];
  for (const char* name : {"L1_err", "L2_err", "rmse", "PseudoRsq", "check_loss", "PseudoR1", "share_below"}) {
    s.set(name, NONE);
  }
  if (!std::isnan(quantile)) {
    check(bart_quantile_errors(y.data(), prediction.data(), n, quantile, e));
    s.set("check_loss", e[0]);
    s.set("PseudoR1", e[1]);
    s.set("share_below", e[2]);
    say(title);
    say(format("  check_loss = %.7g   PseudoR1 = %.7g   share_below = %.7g", e[0], e[1], e[2]));
    return;
  }
  check(bart_regression_errors(y.data(), prediction.data(), n, e));
  s.set("L1_err", e[0]);
  s.set("L2_err", e[1]);
  s.set("rmse", e[2]);
  s.set("PseudoRsq", e[3]);
  say(title);
  say(format("  L1_err = %.7g   L2_err = %.7g   rmse = %.7g   PseudoRsq = %.7g", e[0], e[1], e[2], e[3]));
}

void class_errors(const Numbers& y, const Numbers& prob, double rule, const std::string& title) {
  Session& s = session();
  double e[4];
  int32_t counts[4];
  check(bart_classification_errors(y.data(), prob.data(), static_cast<int32_t>(y.size()), rule, counts, e));
  const Numbers c(counts, counts + 4);
  s.add_matrix("m_counts", {{c[0], c[1]}, {c[2], c[3]}}, {"positive", "other"}, {"positive", "other"});
  s.set("misclassification_error", e[0]);
  s.set("brier_score", e[1]);
  s.set("log_loss", e[2]);
  say(title);
  say("  actual by predicted (that class first): " + shortest(c[0]) + " " + shortest(c[1]) + " / " + shortest(c[2]) + " " + shortest(c[3]));
  say(format("  misclassification_error = %.7g   brier_score = %.7g   log_loss = %.7g", e[0], e[1], e[2]));
}

// bart_predict_for_test_data depvar [if] [in] [, prob_rule_class(#) generate(newvar) summarize_posterior_via(name) verbose threads(#)]: R's function of this name. The model in e() predicts
// these observations; the errors are those of the predictions for depvar
void predict_for_test_data(const Options& options, const std::string& depvar) {
  Session& s = session();
  const Fitted& fitted = std::isnan(current(true).quantile()) ? current_or_classes() : current(true);
  for (const char* other : {"classification", "positive", "outcomes"}) {
    if (options.has(other)) {
      throw Fail(198, std::string("option ") + other + " is for given predictions: name their variables after " + depvar);
    }
  }
  const bool of_classes = fitted.multiclass != nullptr, classification = fitted.classification();
  if (options.has("prob_rule_class") && (of_classes || !classification)) {
    throw Fail(198, "prob_rule_class() is for a classification of two classes");
  }
  if (classification && !of_classes && fitted.classes.empty()) {
    throw Fail(198, "the file of the model does not say which values of the response its classes are: give bart_machine_load the option classes()");
  }
  const int32_t via = summary_of(options);
  if (via != BART_SUMMARIZE_VIA_MEAN && classification) {
    throw Fail(198, "option summarize_posterior_via() is for regressions");
  }
  const double rule = options.number("prob_rule_class", 0.5);
  if (!(rule >= 0 && rule <= 1)) {
    throw Fail(198, "prob_rule_class() must be between 0 and 1");
  }
  Texts labels;
  Numbers values = fitted.classes;  // of depvar, by class
  if (of_classes) {
    labels = class_labels(fitted.multiclass.get());
    values = values_of_classes(fitted, labels);
    if (std::any_of(values.begin(), values.end(), [](double v) { return std::isnan(v); })) {
      throw Fail(198, "the file of the model does not say which values of the response its classes are: predict their probabilities and name these after " + depvar);
    }
  }
  const std::string stub = options.word("generate", "");
  const Texts names = stub.empty() ? Texts() : of_classes ? numbered(stub, labels.size()) : Texts{stub};
  check_new_names(names);
  need_all(fitted.indepvars, {depvar}, fitted.factorvars);
  const NewData data = new_data(fitted);
  const Numbers all = numeric(depvar, data.rows);
  Numbers y;
  std::vector<int> known;  // the positions among the predictions of those whose response is not missing
  Texts unknown;
  for (std::size_t i = 0; i < data.keep.size(); i++) {
    const double v = all[size(data.keep[i])];
    if (std::isnan(v)) {
      continue;
    }
    if (classification && std::find(values.begin(), values.end(), v) == values.end() && !contains(unknown, shortest(v))) {
      unknown.push_back(shortest(v));
    }
    y.push_back(v);
    known.push_back(static_cast<int>(i));
  }
  if (!unknown.empty()) {  // R's text
    throw Fail(198, depvar + " has levels the model was not trained on: " + join(unknown, ", ") + ". Leave those observations out with if");
  }
  if (y.empty()) {
    throw Fail(2000, "no observations");
  }
  const Table at(data.x, true);
  const int n = data.x.num_rows;
  if (options.has("verbose")) {
    say_text([&](char* buffer, std::size_t* bytes) {
      return of_classes ? bart_multiclass_new_data_warning(fitted.multiclass.get(), at.get(), buffer, bytes)
             : fitted.extended != nullptr ? bart_extended_new_data_warning(fitted.extended.get(), at.get(), buffer, bytes)
                        : bart_new_data_warning(fitted.model.get(), at.get(), buffer, bytes);
    });
  }
  Rows predictions;
  if (of_classes) {
    predictions = predict_classes(fitted, "pr", at, n, Options(), options.threads()).columns;
  } else if (fitted.extended != nullptr) {
    bart_results* out = nullptr;
    check(bart_extended_predict_via(fitted.extended.get(), at.get(), 0.95, 0, via, options.threads(), &out));
    predictions = {Results(out)["y_hat"]};
  } else {
    predictions.emplace_back(size(n));
    check(bart_predict_via(fitted.model.get(), at.get(), via, options.threads(), predictions[0].data()));
  }
  Rows at_known;
  for (const Numbers& column : predictions) {
    at_known.emplace_back();
    for (const int i : known) {
      at_known.back().push_back(column[size(i)]);
    }
  }
  s.set("n", static_cast<double>(y.size()));
  s.set("classification", classification ? 1.0 : 0.0);
  s.set("num_classes", of_classes ? static_cast<double>(labels.size()) : classification ? 2.0 : NONE);
  const std::string of = format(" of %s (%d observations), as R's:", depvar.c_str(), static_cast<int>(y.size()));
  if (of_classes) {
    errors_of_probabilities(y, at_known, values, "Errors of the probabilities of the classes" + of);
  } else if (classification) {
    for (double& v : y) {
      v = v == values[1] ? 1 : 0;
    }
    class_errors(y, at_known[0], rule, "Errors of the probabilities that " + depvar + " == " + shortest(values[1]) + format(" (%d observations), as R's:", static_cast<int>(y.size())));
  } else {
    regression_errors(y, at_known[0], "Errors of the predictions" + of, fitted.quantile());
  }
  if (!names.empty()) {
    new_variables(names, predictions, data.keep, data.rows);
  }
}

// bart_predict_for_test_data depvar prediction [if] [in] [, classification positive(#) prob_rule_class(#)]: the errors of predictions, as R computes them
void errors() {
  Session& s = session();
  const Options options = read_options({{"classification", "flag"}, {"positive", "real"}, {"prob_rule_class", "real"}, {"outcomes", "reals"},
                                        {"generate", "word"}, {"summarize_posterior_via", "word"}, {"verbose", "flag"}, {"threads", "int"}}, false);
  const Texts names = s.words("varlist");
  if (names.size() == 1) {
    predict_for_test_data(options, names[0]);
    return;
  }
  for (const char* only : {"generate", "summarize_posterior_via", "verbose", "threads"}) {
    if (options.has(only)) {
      throw Fail(198, std::string("option ") + only + " is for the predictions of the model in memory: give the outcome alone");
    }
  }
  const bool classification = options.has("classification");
  s.set("num_classes", names.size() > 3 ? static_cast<double>(names.size() - 1) : classification ? 2.0 : NONE);
  if (names.size() > 3 && classification) {
    errors_of_classes(options, names);
    return;
  }
  if (names.size() != 2) {
    throw Fail(198, "give the outcome alone, or the outcome and its prediction (or, with classification, the probability, or those of all of three or more classes)");
  }
  if (options.has("outcomes")) {
    throw Fail(198, "outcomes() is for the probabilities of three or more classes");
  }
  if (!classification && (options.has("positive") || options.has("prob_rule_class"))) {
    throw Fail(198, "positive() and prob_rule_class() are for classification");
  }
  const double rule = options.number("prob_rule_class", 0.5);
  if (!(rule >= 0 && rule <= 1)) {
    throw Fail(198, "prob_rule_class() must be between 0 and 1");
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
  s.set("n", static_cast<double>(n));
  s.set("classification", classification ? 1.0 : 0.0);
  if (!classification) {
    regression_errors(y, prediction, format("Errors of %s for %s (%d observations), as R's:", names[1].c_str(), names[0].c_str(), n));
    return;
  }
  // the class of the probabilities (R's first level) is 1, the others 0; it is predicted where its probability is above prob_rule_class()
  const double positive = options.number("positive", 1);
  for (double& v : y) {
    v = v == positive ? 1 : 0;
  }
  class_errors(y, prediction, rule, format("Errors of the probabilities %s of %s == %s (%d observations), as R's:", names[1].c_str(), names[0].c_str(), shortest(positive).c_str(), n));
}

// After a fit, bart_machine_load and on replay (bart_machine [, prob_rule_class(#)]): R's summary() (print()) of the model, line for line, from the engine. prob_rule_class() is
// for a classification of two classes.
void summary() {
  const Fitted& fitted = current(true);
  const std::string& given = session().get("probrule");
  const double rule = given.empty() ? 0.5 : number_option("prob_rule_class", given);
  if (!(rule >= 0 && rule <= 1)) {
    throw Fail(198, "prob_rule_class() must be between 0 and 1");
  }
  say();
  say_lines(text_of_summary(fitted, rule));
}

// bart_machine_build_info: R's function of this name, and that the engine of the plugin works, by a tiny fit
void setup() {
  Session& s = session();
  s.set("setup_version", BARTMACHINE_STATA_VERSION);
  s.set("setup_engine", bart_version());
  // R's bart_machine_build_info(): lines name=value
  std::map<std::string, std::string> build;
  std::istringstream lines(text_of([](char* buffer, std::size_t* bytes) { return bart_build_info(buffer, bytes); }));
  for (std::string line; std::getline(lines, line);) {
    const std::size_t at = line.find('=');
    if (at != std::string::npos) {
      build[line.substr(0, at)] = line.substr(at + 1);
    }
  }
  s.set("setup_compiler", build["compiler"]);
  s.set("setup_openmp", build["openmp"]);
  s.set("setup_kernels", build["kernels"]);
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

// set_bart_machine_gpu [choice], bart_machine_gpu_status, bart_machine_gpu_devices: prediction on a GPU, for all models of the session
void gpu_status() {
  Session& s = session();
  s.set("gpu_status", text_of([](char* buffer, std::size_t* bytes) { return bart_gpu_status(buffer, bytes); }));
}

void set_gpu() {
  const Texts choice = session().words("names");
  if (choice.size() > 1) {
    throw Fail(198, "one of auto, off, nvidia, amd, intel and apple is expected");
  }
  check(bart_set_gpu(choice.empty() ? "auto" : choice[0].c_str()));
  gpu_status();
}

void gpu_devices() {
  Session& s = session();
  std::istringstream lines(text_of([](char* buffer, std::size_t* bytes) { return bart_gpu_devices(buffer, bytes); }));
  std::vector<std::string> columns(6);
  int num = 0;
  for (std::string line; std::getline(lines, line); num++) {
    std::istringstream values(line);
    for (std::size_t j = 0; j < columns.size(); j++) {
      std::string value;
      std::getline(values, value, '\t');
      columns[j] += (num > 0 ? " " : "") + (j == 0 ? "\"" + value + "\"" : value);  // names have blanks
    }
  }
  s.set("num_gpus", static_cast<double>(num));
  s.set("gpu_names", columns[0]);
  s.set("gpu_vendors", columns[1]);
  s.set("gpu_backends", columns[2]);
  s.set("gpu_precisions", columns[3]);
  s.set("gpu_integrated", columns[4]);
  s.set("gpu_memory", columns[5]);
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
    {"fit", fit}, {"progress", build_progress}, {"watch", build_watch}, {"watch_wait", watch_wait}, {"stop", build_stop}, {"wait", build_wait}, {"built_by", built_by}, {"predict", predict}, {"importance", importance}, {"interactions", interactions}, {"select", select}, {"permtest", permtest}, {"cv", cv},
    {"fit_cv", fit_cv}, {"recurrent", recurrent}, {"records", records}, {"bcf", bcf}, {"curves", curves}, {"hazard_ratio", hazard_ratio}, {"check", check_assumption}, {"check_calibration", check_calibration}, {"log_predictive_density", log_predictive_density},
    {"check_posterior_predictive", check_posterior_predictive}, {"check_survival_predictions", check_survival_predictions}, {"check_causal_assumptions", check_causal_assumptions},
    {"check_systematic_error_regions", check_systematic_error_regions}, {"check_extrapolation", check_extrapolation},
    {"summary_values", summary_values}, {"select_cv", select_cv}, {"leaves", leaves}, {"dummify", dummify}, {"rmse", rmse}, {"pd", pd}, {"save", save}, {"use", use}, {"draws", draws}, {"drop", drop}, {"graph", graph}, {"arr", arr}, {"var_props", var_props}, {"var_counts", var_counts}, {"sigsqs", sigsqs},
    {"linear_part", linear_part}, {"cutpoints", cutpoints}, {"error_density", error_density}, {"aft_survival", aft_survival}, {"plot_convergence", plot_convergence}, {"plot_y_vs_yhat", plot_y_vs_yhat}, {"graph_data", graph_data},
    {"causal", [] { wrapper_fit("causal"); }}, {"survival", [] { wrapper_fit("survival"); }}, {"competing_risks", [] { wrapper_fit("competing_risks"); }},
    {"hurdle", [] { wrapper_fit("hurdle"); }}, {"count", [] { wrapper_fit("count"); }}, {"errors", errors}, {"summary", summary}, {"setup", setup}, {"set_gpu", set_gpu}, {"gpu_status", gpu_status}, {"gpu_devices", gpu_devices}, {"linearity", linearity}, {"convergence", convergence},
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
