#include "host.hpp"

#include "json.hpp"
#include "stplugin.h"

#include <clocale>
#include <cmath>
#include <cstdarg>
#include <cstdio>
#include <cstring>
#include <filesystem>
#include <new>

#ifdef _WIN32
#include <windows.h>
#else
#include <dlfcn.h>
#include <locale.h>
#ifdef __APPLE__
#include <xlocale.h>
#endif
#endif

namespace {

// Stata's functions take char* and change nothing
char* as_given(const std::string& text) { return const_cast<char*>(text.c_str()); }

// The numbers that are read and written have a decimal point, whatever the language of the computer
class PointAsDecimal {
 public:
#ifdef _WIN32
  PointAsDecimal() : per_thread_(_configthreadlocale(_ENABLE_PER_THREAD_LOCALE)), before_(std::setlocale(LC_NUMERIC, nullptr)) { std::setlocale(LC_NUMERIC, "C"); }
  ~PointAsDecimal() {
    std::setlocale(LC_NUMERIC, before_.c_str());
    _configthreadlocale(per_thread_);
  }

 private:
  int per_thread_;
  std::string before_;
#else
  PointAsDecimal() : point_(newlocale(LC_NUMERIC_MASK, "C", duplocale(LC_GLOBAL_LOCALE))), before_(uselocale(point_)) {}
  ~PointAsDecimal() {
    uselocale(before_);
    freelocale(point_);
  }

 private:
  locale_t point_, before_;
#endif
};

// Stata unloads a plugin at `clear all`, `discard` and `program drop _all`. The models live in it, and so may threads of OpenMP: it stays loaded until
// Stata exits, and finds its models again when it is loaded the next time.
void stay_loaded() {
  static bool done = false;
  if (done) {
    return;
  }
  done = true;
#ifdef _WIN32
  HMODULE self = nullptr;
  GetModuleHandleExW(GET_MODULE_HANDLE_EX_FLAG_FROM_ADDRESS | GET_MODULE_HANDLE_EX_FLAG_PIN, reinterpret_cast<LPCWSTR>(&stay_loaded), &self);
#else
  Dl_info info;
  if (dladdr(reinterpret_cast<const void*>(&stay_loaded), &info) != 0 && info.dli_fname != nullptr) {
    dlopen(info.dli_fname, RTLD_LAZY | RTLD_NODELETE);  // never closed
  }
#endif
}

// What the ado files may give, as local macros bm_<name>
const char* const INPUTS[] = {"depvar", "secondvar", "indepvars", "factorvars", "touse", "esample", "options", "clevel", "model", "newvars", "vars", "varlist",
                              "feature", "kind", "file", "names", "probrule", "stata", "integer", "m_inclusion", "m_results", "m_importance", "m_mean", "m_sd", "m_select",
                              "m_permuted", "m_cv", "m_rmse", "m_pd", "m_latent", "m_diagnostics", "m_nodes", "m_weights", "m_counts",
                              "m_cv_stats", "m_cv_trials", "m_errors", "m_confusion", "m_leaves", "m_same", "m_survival", "m_incidence", "m_rmst",
                              "m_tests", "m_tidy", "m_k", "m_iterations", "m_num_iterations", "m_convergence", "m_table", "m_bins", "m_histogram", "m_coverage", "m_coverage_by_prediction", "m_calibration_error", "m_replicated",
                              "m_summary", "m_risk_groups", "m_brier", "m_curves", "m_overlap", "m_balance", "m_sensitivity", "m_benchmarks", "m_feature_weights"};

}  // namespace

// ---- Stata's functions

std::string get_local(const std::string& name) {
  // a local macro is a macro whose name starts with _
  for (std::size_t size = 1 << 16;; size *= 16) {
    std::vector<char> text(size, 0);
    if (SF_macro_use(as_given("_" + name), text.data(), static_cast<ST_int>(size - 1)) != 0) {
      return "";
    }
    const std::size_t length = strnlen(text.data(), size);
    if (length + 2 < size || size > (std::size_t(1) << 27)) {
      return std::string(text.data(), length);
    }
  }
}

void set_local(const std::string& name, const std::string& value) {
  if (SF_macro_save(as_given("_" + name), as_given(value)) != 0) {
    throw Fail(920, "a result is too long for a macro of this Stata");
  }
}

void say_part(const std::string& text) { SF_display(as_given(text)); }
void say(const std::string& line) { SF_display(as_given(line + "\n")); }
void say_error(const std::string& line) { SF_error(as_given(line + "\n")); }

bool break_pressed() {
  SF_poll();
  return SW_stopflag != 0;
}

// ---- Texts

std::string trim(const std::string& text) {
  const char* const blanks = " \t\r\n";
  const std::size_t from = text.find_first_not_of(blanks);
  return from == std::string::npos ? "" : text.substr(from, text.find_last_not_of(blanks) - from + 1);
}

std::vector<std::string> split_words(const std::string& text) {
  std::vector<std::string> out;
  std::string word;
  for (const char c : text + " ") {
    if (c == ' ' || c == '\t' || c == '\n' || c == '\r') {
      if (!word.empty()) {
        out.push_back(word);
      }
      word.clear();
    } else {
      word += c;
    }
  }
  return out;
}

std::string join(const std::vector<std::string>& words, const std::string& between) {
  std::string out;
  for (std::size_t i = 0; i < words.size(); i++) {
    out += (i > 0 ? between : "") + words[i];
  }
  return out;
}

std::string format(const char* form, ...) {
  va_list args, again;
  va_start(args, form);
  va_copy(again, args);
  const int length = std::vsnprintf(nullptr, 0, form, args);
  va_end(args);
  std::string out(static_cast<std::size_t>(length > 0 ? length : 0) + 1, 0);
  std::vsnprintf(&out[0], out.size(), form, again);
  va_end(again);
  out.pop_back();
  return out;
}

bool is_name(const std::string& text, std::size_t longest) {
  if (text.empty() || text.size() > longest || (text[0] >= '0' && text[0] <= '9')) {
    return false;
  }
  for (const char c : text) {
    if (!((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_')) {
      return false;
    }
  }
  return true;
}

bool contains(const std::vector<std::string>& all, const std::string& one) {
  for (const std::string& v : all) {
    if (v == one) {
      return true;
    }
  }
  return false;
}

std::vector<std::string> stripe_names(const std::vector<std::string>& names) {
  std::vector<std::string> out;
  std::set<std::string> seen;
  for (const std::string& name : names) {
    std::string clean;
    for (const char c : name) {
      const unsigned char u = static_cast<unsigned char>(c);
      if ((u & 0xC0) == 0x80) {
        continue;  // the later bytes of a character of UTF-8, which becomes one _
      }
      clean += is_name(std::string("a") + c) ? c : '_';
    }
    if (clean.empty() || (clean[0] >= '0' && clean[0] <= '9')) {
      clean = "_" + clean;
    }
    clean = clean.substr(0, 32);
    std::string candidate = clean;
    for (int j = 2; seen.count(candidate) > 0; j++) {
      const std::string suffix = "_" + std::to_string(j);
      candidate = clean.substr(0, 32 - suffix.size()) + suffix;
    }
    seen.insert(candidate);
    out.push_back(candidate);
  }
  return out;
}

// ---- Files

static std::FILE* open_file(const std::string& path, const char* mode) {
#ifdef _WIN32
  return _wfopen(std::filesystem::u8path(path).c_str(), std::wstring(mode, mode + std::strlen(mode)).c_str());
#else
  return std::fopen(path.c_str(), mode);
#endif
}

bool file_exists(const std::string& path) {
  std::error_code error;
  return std::filesystem::exists(std::filesystem::u8path(path), error);
}

std::string read_file(const std::string& path) {
  std::FILE* file = open_file(path, "rb");
  if (file == nullptr) {
    throw Fail(601, "file " + path + " cannot be read");
  }
  std::string out;
  std::vector<char> part(1 << 16);
  std::size_t got = 0;
  while ((got = std::fread(part.data(), 1, part.size(), file)) > 0) {
    out.append(part.data(), got);
  }
  const bool failed = std::ferror(file) != 0;
  std::fclose(file);
  if (failed) {
    throw Fail(692, "file " + path + " cannot be read");
  }
  return out;
}

void write_file(const std::string& path, const std::string& bytes) {
  std::FILE* file = open_file(path, "wb");
  if (file == nullptr) {
    throw Fail(603, "file " + path + " could not be opened for writing");
  }
  const bool ok = std::fwrite(bytes.data(), 1, bytes.size(), file) == bytes.size();
  if (std::fclose(file) != 0 || !ok) {
    throw Fail(693, "file " + path + " could not be written");
  }
}

// ---- Session

Session& session() {
  static Session* const only = new Session;  // never destroyed, as Stata may exit while threads run
  return *only;
}

void Session::begin(const std::string& name) {
  command = name;
  rc = 198;
  inputs_.clear();
  outputs_.clear();
  columns_.clear();
  no_labels_.clear();
  needed_.clear();
  announced.clear();
  clear_results();
  for (const char* input : INPUTS) {
    inputs_[input] = trim(get_local(std::string("bm_") + input));
  }
}

void Session::clear_results() {
  matrices.clear();
  variables = NewVariables();
}

const std::string& Session::get(const std::string& name) const {
  static const std::string none;
  const auto found = inputs_.find(name);
  return found == inputs_.end() ? none : found->second;
}

std::vector<std::string> Session::words(const std::string& name) const { return split_words(get(name)); }

double Session::stata_version() const { return get("stata").empty() ? 99 : std::strtod(get("stata").c_str(), nullptr); }

void Session::set(const std::string& name, double value) { outputs_[name] = std::isfinite(value) ? shortest(value) : "."; }

void Session::add_matrix(const std::string& macro, std::vector<std::vector<double>> rows, const std::vector<std::string>& row_names,
                         const std::vector<std::string>& col_names) {
  const std::string& name = get(macro);
  if (name.empty()) {
    throw Fail(198, "the ado file gave no name for a matrix (a bug: please report it)");
  }
  matrices.push_back({name, std::move(rows), stripe_names(row_names), stripe_names(col_names)});
}

void Session::need(const std::vector<std::string>& variables_wanted, const std::vector<std::string>& with_labels) {
  bool missing = false;
  const auto want = [&](const std::string& token) {
    if (columns_.count(token) == 0 && no_labels_.count(token) == 0) {
      missing = true;
      if (!contains(needed_, token)) {
        needed_.push_back(token);
      }
    }
  };
  for (const std::string& v : variables_wanted) {
    want("v:" + v);
  }
  for (const std::string& v : with_labels) {
    want("l:" + v);
  }
  if (missing) {
    throw NeedData();
  }
}

const Column& Session::column(const std::string& variable) {
  need({variable});
  return columns_.at("v:" + variable);
}

const Column* Session::labels(const std::string& variable) {
  need({}, {variable});
  const auto found = columns_.find("l:" + variable);
  return found == columns_.end() ? nullptr : &found->second;
}

std::vector<int> Session::selected(const std::string& touse) {
  const std::vector<double>& use = column(touse).numbers;
  std::vector<int> out;
  for (std::size_t i = 0; i < use.size(); i++) {
    if (use[i] == use[i] && use[i] != 0) {
      out.push_back(static_cast<int>(i));
    }
  }
  return out;
}

void Session::take_data() {
  // bm_passed: a word for every variable of the call, "v:<name>" or "l:<name>"; and "x:<name>" for a variable without value labels, which has none
  int position = 0;
  const int num_obs = SF_nobs();
  for (const std::string& token : split_words(get_local("bm_passed"))) {
    if (token.compare(0, 2, "x:") == 0) {
      no_labels_.insert("l:" + token.substr(2));
      continue;
    }
    position++;
    if (columns_.count(token) > 0) {
      continue;
    }
    if (position > SF_nvars()) {
      throw Fail(198, "fewer variables than named (a bug: please report it)");
    }
    Column c;
    c.is_text = SF_var_is_string(position) != 0;
    if (c.is_text) {
      const bool is_long = SF_var_is_strl(position) != 0;
      std::vector<char> buffer(2100, 0);
      c.texts.reserve(static_cast<std::size_t>(num_obs));
      for (int i = 1; i <= num_obs; i++) {
        if (is_long) {
          const int length = SF_sdatalen(position, i);
          buffer.assign(static_cast<std::size_t>(length > 0 ? length : 0) + 2, 0);
          if (length > 0) {
            SF_strldata(position, i, buffer.data(), length + 1);
          }
        } else {
          buffer[0] = 0;
          SF_sdata(position, i, buffer.data());
        }
        c.texts.emplace_back(buffer.data());
      }
    } else {
      c.numbers.resize(static_cast<std::size_t>(num_obs));
      for (int i = 1; i <= num_obs; i++) {
        double v = 0;
        if (SF_vdata(position, i, &v) != 0 || SF_is_missing(v)) {
          v = std::nan("");
        }
        c.numbers[static_cast<std::size_t>(i) - 1] = v;
      }
    }
    columns_.emplace(token, std::move(c));
  }
}

// ---- What Stata calls

namespace {

void call(const std::string& what, const std::vector<std::string>& args) {
  Session& s = session();
  if (what == "version") {  // of the ado files, which must be the plugin's: both change when the package is installed again, but the plugin in memory does not
    if (args.at(0) != BARTMACHINE_STATA_VERSION) {
      throw Fail(498, "the commands of bartmachine are version " + args[0] + " and its plugin in memory is version " + BARTMACHINE_STATA_VERSION +
                          ": restart Stata (after an update), or install the package again");
    }
    return;
  }
  if (what == "begin") {
    s.begin(args.at(0));
    return;
  }
  if (what == "run") {
    std::string state = "failed";
    try {
      s.take_data();
      s.clear_results();
      run_command(s);
      s.rc = 0;
      state = "create";
    } catch (const NeedData&) {
      state = "need";
    } catch (const Fail& e) {
      say_error(e.what());
      s.rc = e.rc;
    } catch (const Break&) {
      say_error("--Break--");
      s.rc = 1;
    } catch (const std::bad_alloc&) {
      say_error("bartmachine: out of memory");
      s.rc = 909;
    } catch (const std::exception& e) {
      say_error(std::string("bartmachine: ") + e.what());
      s.rc = 198;
    }
    if (state != "need") {
      s.forget_data();
    }
    if (state == "failed") {
      s.clear_results();
    }
    set_local("bm_state", state);
    set_local("bm_need", state == "need" ? join(s.needed()) : "");
    set_local("bm_num_matrices", std::to_string(s.matrices.size()));
    set_local("bm_create", join(s.variables.names));
    set_local("bm_new", join(s.announced));
    set_local("bm_num_obs", std::to_string(s.variables.num_obs));
    return;
  }
  if (what == "matrix" || what == "fill") {
    const Matrix& m = s.matrices.at(std::stoul(args.at(0)) - 1);
    if (what == "matrix") {
      set_local("bm_name", m.name);
      set_local("bm_rows", std::to_string(m.rows.size()));
      set_local("bm_cols", std::to_string(m.col_names.size()));
      set_local("bm_rownames", join(m.row_names));
      set_local("bm_colnames", join(m.col_names));
      return;
    }
    for (std::size_t i = 0; i < m.rows.size(); i++) {
      for (std::size_t j = 0; j < m.rows[i].size(); j++) {
        const double v = m.rows[i][j];
        if (SF_mat_store(as_given(m.name), static_cast<ST_int>(i) + 1, static_cast<ST_int>(j) + 1, std::isfinite(v) ? v : SV_missval) != 0) {
          throw Fail(198, "a matrix of the results could not be filled (a bug: please report it)");
        }
      }
    }
    return;
  }
  if (what == "store") {
    const NewVariables& v = s.variables;
    for (std::size_t j = 0; j < v.columns.size(); j++) {
      for (std::size_t i = 0; i < v.rows.size(); i++) {
        const double value = v.columns[j][i];
        if (SF_vstore(static_cast<ST_int>(j) + 1, v.rows[i] + 1, std::isfinite(value) ? value : SV_missval) != 0) {
          throw Fail(198, "a new variable could not be filled (a bug: please report it)");
        }
      }
    }
    s.variables = NewVariables();
    return;
  }
  if (what == "graph_command") {
    set_local("bm_command", graph_command(std::stoul(args.at(0))));
    return;
  }
  if (what == "finish") {
    for (const auto& output : s.outputs()) {
      set_local("bm_" + output.first, output.second);
    }
    set_local("bm_rc", std::to_string(s.rc));
    s.clear_results();
    return;
  }
  throw Fail(198, "the plugin does not know " + what + ": the files of bartmachine are of different versions; install it again and restart Stata");
}

}  // namespace

#pragma GCC visibility push(default)  // the only function here that Stata finds
STDLL stata_call(int argc, char* argv[]);
#pragma GCC visibility pop

STDLL stata_call(int argc, char* argv[]) {
  stay_loaded();
  const PointAsDecimal point;
  try {
    std::vector<std::string> args(argv, argv + argc);
    if (args.empty()) {
      return 198;
    }
    const std::string what = args[0];
    args.erase(args.begin());
    call(what, args);
    return 0;
  } catch (const Fail& e) {
    say_error(e.what());
    return e.rc;
  } catch (const std::exception& e) {
    say_error(std::string("bartmachine: ") + e.what());
    return 198;
  }
}
