// The NIF of the Erlang application bartmachine: a thin layer over bart.h.
//
// Rules of this file:
// - Nothing may crash the virtual machine. Every size that the engine cannot check itself is checked here, C++ exceptions do not leave a NIF, and the
//   engine's own errors come back as {error, _}.
// - Everything that computes is a dirty CPU job. The engine's work runs on a thread of its own, on which the NIF waits: dirty schedulers have small
//   stacks (40 kilowords by default), and the engine's error and its interrupt function belong to a thread.
// - A call ends early when one of its two flags is raised: that of the caller, which the monitor of the calling process raises when it dies, and that
//   of the user (bartmachine:new_stop/0).
#include <erl_nif.h>

#include "bart.h"

#include <algorithm>
#include <atomic>
#include <chrono>
#include <condition_variable>
#include <mutex>
#include <cstring>
#include <exception>
#include <limits>
#include <string>
#include <thread>
#include <vector>

namespace {

ErlNifResourceType* MODEL = nullptr;
ErlNifResourceType* STOP = nullptr;
ErlNifResourceType* FIGURE = nullptr;
ErlNifResourceType* WRAPPER = nullptr;
ErlNifResourceType* MULTICLASS = nullptr;
ErlNifResourceType* EXTENDED = nullptr;
ErlNifResourceType* BCF = nullptr;
ErlNifResourceType* BUILD = nullptr;
ErlNifResourceType* CHECK = nullptr;

struct Model {
  bart_model* model;
};
struct Figure {
  bart_figure* figure;
};
struct Wrapper {
  bart_wrapper* model;
};
struct Multiclass {
  bart_multiclass* model;
};
struct Extended {
  bart_extended* model;
};
struct Bcf {
  bart_bcf* model;
};
struct Check {
  bart_results* results;
};
struct Stop {
  std::atomic<int> raised;
  ErlNifMonitor monitor;
};

void free_model(ErlNifEnv*, void* object) { bart_free(static_cast<Model*>(object)->model); }
void free_figure(ErlNifEnv*, void* object) { bart_figure_free(static_cast<Figure*>(object)->figure); }
void free_wrapper(ErlNifEnv*, void* object) { bart_wrapper_free(static_cast<Wrapper*>(object)->model); }
void free_multiclass(ErlNifEnv*, void* object) { bart_multiclass_free(static_cast<Multiclass*>(object)->model); }
void free_extended(ErlNifEnv*, void* object) { bart_extended_free(static_cast<Extended*>(object)->model); }
// bart_build_free() does not wait for the build's thread, so that a scheduler may call it
struct Build {
  bart_build* model;
};
void free_build(ErlNifEnv*, void* object) { bart_build_free(static_cast<Build*>(object)->model); }
void free_bcf(ErlNifEnv*, void* object) { bart_bcf_free(static_cast<Bcf*>(object)->model); }
void free_check(ErlNifEnv*, void* object) { bart_results_free(static_cast<Check*>(object)->results); }
// the process that made the flag has died: whatever it was waiting for is of no use any more
void owner_down(ErlNifEnv*, void* object, ErlNifPid*, ErlNifMonitor*) { static_cast<Stop*>(object)->raised.store(1); }

ERL_NIF_TERM atom(ErlNifEnv* env, const char* name) { return enif_make_atom(env, name); }

ERL_NIF_TERM binary_of(ErlNifEnv* env, const void* data, std::size_t size) {
  ERL_NIF_TERM term;
  unsigned char* to = enif_make_new_binary(env, size, &term);
  if (size > 0) {
    std::memcpy(to, data, size);
  }
  return term;
}
ERL_NIF_TERM binary_of(ErlNifEnv* env, const std::string& text) { return binary_of(env, text.data(), text.size()); }
ERL_NIF_TERM ok(ErlNifEnv* env, ERL_NIF_TERM value) { return enif_make_tuple2(env, atom(env, "ok"), value); }
ERL_NIF_TERM invalid(ErlNifEnv* env, const std::string& message) {
  return enif_make_tuple2(env, atom(env, "error"), enif_make_tuple2(env, atom(env, "invalid"), binary_of(env, message)));
}
ERL_NIF_TERM error_of(ErlNifEnv* env, bart_status status, const std::string& message) {
  if (status == BART_INTERRUPTED) {
    return enif_make_tuple2(env, atom(env, "error"), atom(env, "interrupted"));
  }
  return enif_make_tuple2(env, atom(env, "error"),
                          enif_make_tuple2(env, atom(env, status == BART_INVALID ? "invalid" : "failed"), binary_of(env, message)));
}

// ---- reading terms

bool get_int(ErlNifEnv* env, ERL_NIF_TERM term, int32_t* out) {
  int value;
  if (!enif_get_int(env, term, &value)) {
    return false;
  }
  *out = value;
  return true;
}
bool get_number(ErlNifEnv* env, ERL_NIF_TERM term, double* out) {
  ErlNifSInt64 whole;
  if (enif_get_double(env, term, out)) {
    return true;
  }
  if (enif_get_int64(env, term, &whole)) {
    *out = static_cast<double>(whole);
    return true;
  }
  return false;
}
bool is_atom(ErlNifEnv* env, ERL_NIF_TERM term, const char* name) { return enif_is_identical(term, atom(env, name)); }
bool get_flag(ErlNifEnv* env, ERL_NIF_TERM term, int32_t* out) {
  if (is_atom(env, term, "true") || is_atom(env, term, "false")) {
    *out = is_atom(env, term, "true");
    return true;
  }
  return false;
}
bool get_text(ErlNifEnv* env, ERL_NIF_TERM term, std::string* out) {
  ErlNifBinary bytes;
  if (!enif_inspect_binary(env, term, &bytes) || std::memchr(bytes.data, 0, bytes.size) != nullptr) {
    return false;
  }
  out->assign(reinterpret_cast<const char*>(bytes.data), bytes.size);
  return true;
}
// numbers in a binary, as Erlang packs them with /float-native or /signed-native
template <class T>
struct Array {
  const T* data = nullptr;
  std::size_t size = 0;
  bool read(ErlNifEnv* env, ERL_NIF_TERM term) {
    ErlNifBinary bytes;
    if (!enif_inspect_binary(env, term, &bytes) || bytes.size % sizeof(T) != 0) {
      return false;
    }
    // a binary can start anywhere, and T needs its alignment
    if (reinterpret_cast<std::uintptr_t>(bytes.data) % alignof(T) != 0) {
      copy.resize(bytes.size / sizeof(T));
      std::memcpy(copy.data(), bytes.data, bytes.size);
      data = copy.data();
    } else {
      data = reinterpret_cast<const T*>(bytes.data);
    }
    size = bytes.size / sizeof(T);
    return true;
  }
  const T* or_null() const { return size == 0 ? nullptr : data; }
  std::vector<T> copy;
};

// A table: [{Name, numbers, Binary} | {Name, factor, Codes, [Level]}] with NumRows rows
struct Table {
  bart_table* table = nullptr;
  int32_t num_rows = 0, num_columns = 0;
  std::vector<Array<double>> numbers;
  std::string problem;
  ~Table() { bart_table_free(table); }

  bool read(ErlNifEnv* env, ERL_NIF_TERM columns, ERL_NIF_TERM rows) {
    unsigned length;
    if (!get_int(env, rows, &num_rows) || !enif_get_list_length(env, columns, &length)) {
      return false;
    }
    table = bart_table_new(num_rows);
    if (table == nullptr) {
      problem = bart_last_error();
      return true;  // an error of the engine, not a wrong term
    }
    numbers.reserve(length);  // the engine keeps their addresses
    ERL_NIF_TERM head;
    while (enif_get_list_cell(env, columns, &head, &columns)) {
      const ERL_NIF_TERM* parts;
      int arity;
      std::string name;
      if (!enif_get_tuple(env, head, &arity, &parts) || arity < 3 || !get_text(env, parts[0], &name)) {
        return false;
      }
      bart_status status;
      if (is_atom(env, parts[1], "numbers") && arity == 3) {
        numbers.emplace_back();
        if (!numbers.back().read(env, parts[2]) || numbers.back().size != static_cast<std::size_t>(num_rows)) {
          return false;
        }
        status = bart_table_add_numbers(table, name.c_str(), numbers.back().data);
      } else if (is_atom(env, parts[1], "factor") && arity == 4) {
        Array<int32_t> codes;
        std::vector<std::string> levels;
        ERL_NIF_TERM list = parts[3], level;
        while (enif_get_list_cell(env, list, &level, &list)) {
          levels.emplace_back();
          if (!get_text(env, level, &levels.back())) {
            return false;
          }
        }
        if (!codes.read(env, parts[2]) || codes.size != static_cast<std::size_t>(num_rows) || !enif_is_empty_list(env, list)) {
          return false;
        }
        std::vector<const char*> pointers;
        for (const std::string& l : levels) {
          pointers.push_back(l.c_str());
        }
        status = bart_table_add_factor(table, name.c_str(), codes.data, pointers.empty() ? nullptr : pointers.data(),
                                       static_cast<int32_t>(pointers.size()));
      } else {
        return false;
      }
      if (status != BART_OK) {
        problem = bart_last_error();
        return true;
      }
      num_columns++;
    }
    return enif_is_empty_list(env, columns) != 0;
  }
};

// The options: a map with every member, as bartmachine:default_options/0 gives it, the weights and groups already in binaries
struct Options {
  bart_options o;
  int32_t num_threads = 1;
  Array<double> weights;
  Array<int32_t> starts, members;

  // num_added: the columns that a model built on the fits adds after those of the table, which interaction groups may name
  bool read(ErlNifEnv* env, ERL_NIF_TERM map, int32_t num_columns, int32_t num_added = 0) {
    bart_options_default(&o, sizeof o);
    ERL_NIF_TERM value;
    const auto get = [&](const char* name) { return enif_get_map_value(env, map, atom(env, name), &value) != 0; };
#define INT(member) (get(#member) && get_int(env, value, &o.member))
#define NUMBER(member) (get(#member) && get_number(env, value, &o.member))
#define FLAG(member) (get(#member) && get_flag(env, value, &o.member))
    if (!(FLAG(classification) && INT(num_trees) && INT(num_burn_in) && INT(num_samples) && NUMBER(alpha) && NUMBER(beta) && NUMBER(q) &&
          NUMBER(nu) && INT(num_chains) && INT(thin) && INT(num_cuts) && FLAG(dispersed_starts) && FLAG(change_any_node) &&
          INT(num_warm_start) && INT(factor_orders) && FLAG(use_missing_data) && FLAG(missing_indicators))) {
      return false;
    }
#undef INT
#undef NUMBER
#undef FLAG
    if (!(get("keep_leaf_y_avg") && get_flag(env, value, &o.keep_leaf_y_avg))) {
      return false;
    }
    if (!get("response_transform") || !(is_atom(env, value, "none") || is_atom(env, value, "log"))) {
      return false;
    }
    o.response_transform = is_atom(env, value, "log") ? BART_TRANSFORM_LOG : BART_TRANSFORM_NONE;
    // undefined: none, or the default, which is 5 with a quantile and 2 otherwise
    if (!get("quantile") || !(is_atom(env, value, "undefined") || get_number(env, value, &o.quantile))) {
      return false;
    }
    if (!get("k") || !(is_atom(env, value, "undefined") || get_number(env, value, &o.k))) {
      return false;
    }
    if (!(get("nonparametric_errors") && get_flag(env, value, &o.nonparametric_errors)) || !get("error_prior")) {
      return false;
    }
    if (!is_atom(env, value, "undefined")) {  // the parts in the order of bart_options, NaN for one that is not given
      Array<double> parts;
      if (!parts.read(env, value) || parts.size != 6) {
        return false;
      }
      double* const to[6] = {&o.error_prior_nu, &o.error_prior_q, &o.error_prior_mean_scale, &o.error_prior_max_clusters, &o.error_prior_power, &o.error_prior_concentration};
      for (int i = 0; i < 6; i++) {
        *to[i] = parts.data[i];
      }
    }
    // undefined: the engine's default, which depends on the kind of model
    if (!get("sample_k") || !(is_atom(env, value, "undefined") || get_flag(env, value, &o.sample_k))) {
      return false;
    }
    if (!get("sparse") || !(is_atom(env, value, "undefined") || get_flag(env, value, &o.sparse))) {
      return false;
    }
    const ERL_NIF_TERM* steps;
    int arity;
    if (!get("mh_prob_steps") || !enif_get_tuple(env, value, &arity, &steps) || arity != 3 || !get_number(env, steps[0], &o.mh_prob_steps[0]) ||
        !get_number(env, steps[1], &o.mh_prob_steps[1]) || !get_number(env, steps[2], &o.mh_prob_steps[2])) {
      return false;
    }
    if (!get("s_sq_y") || !(is_atom(env, value, "ols") || is_atom(env, value, "ols_df") || is_atom(env, value, "variance"))) {
      return false;
    }
    o.s_sq_y = is_atom(env, value, "variance") ? BART_VARIANCE : is_atom(env, value, "ols_df") ? BART_OLS_DF : BART_OLS;
    if (!get("sig_sq_est") || !(is_atom(env, value, "undefined") || get_number(env, value, &o.sig_sq_est))) {
      return false;
    }
    if (!get("seed")) {
      return false;
    }
    o.has_seed = !is_atom(env, value, "undefined");
    if (o.has_seed && !get_int(env, value, &o.seed)) {
      return false;
    }
    if (!get("num_threads") || !get_int(env, value, &num_threads)) {
      return false;
    }
    if (!get("cov_prior_vec")) {
      return false;
    }
    if (!is_atom(env, value, "undefined")) {
      if (!weights.read(env, value) || weights.size != static_cast<std::size_t>(num_columns)) {
        return false;
      }
      o.cov_prior_vec = weights.data;
    }
    // {Starts, Columns}: group g holds Columns[Starts[g]], ..., Columns[Starts[g + 1] - 1]
    const ERL_NIF_TERM* groups;
    if (!get("interaction_constraints") || !enif_get_tuple(env, value, &arity, &groups) || arity != 2 || !starts.read(env, groups[0]) ||
        !members.read(env, groups[1]) || starts.size == 0 || starts.data[0] != 0 || starts.data[starts.size - 1] != static_cast<int32_t>(members.size)) {
      return false;
    }
    for (std::size_t g = 1; g < starts.size; g++) {
      if (starts.data[g] < starts.data[g - 1]) {
        return false;
      }
    }
    for (std::size_t i = 0; i < members.size; i++) {
      if (members.data[i] < 0 || members.data[i] >= num_columns + num_added) {
        return false;
      }
    }
    if (starts.size > 1) {
      static const int32_t none = 0;
      o.num_interaction_groups = static_cast<int32_t>(starts.size - 1);
      o.interaction_group_starts = starts.data;
      o.interaction_columns = members.size == 0 ? &none : members.data;
    }
    return true;
  }
};

// ---- calling the engine

struct Flags {
  const Stop* of_caller = nullptr;
  const Stop* of_user = nullptr;
  bool read(ErlNifEnv* env, ERL_NIF_TERM caller, ERL_NIF_TERM user) {
    void* object;
    if (!enif_get_resource(env, caller, STOP, &object)) {
      return false;
    }
    of_caller = static_cast<const Stop*>(object);
    if (is_atom(env, user, "undefined")) {
      return true;
    }
    if (!enif_get_resource(env, user, STOP, &object)) {
      return false;
    }
    of_user = static_cast<const Stop*>(object);
    return true;
  }
};

int asked_to_stop(void* user) {
  const Flags* flags = static_cast<const Flags*>(user);
  return flags->of_caller->raised.load() != 0 || (flags->of_user != nullptr && flags->of_user->raised.load() != 0);
}

// Runs a call of the engine on a thread of its own and waits for it. The call returns a status; no exception leaves it, as bart.h promises, and none
// leaves this function.
template <class Call>
bart_status on_thread(ErlNifEnv* env, const Flags& flags, std::string* message, Call call) {
  bart_status status = BART_FAILED;
  bool done = false;
  std::mutex mutex;
  std::condition_variable finished;
  try {
    std::thread worker([&] {
      try {
        bart_set_interrupt(asked_to_stop, const_cast<Flags*>(&flags));
        status = call();
        if (status != BART_OK) {
          *message = bart_last_error();
        }
        bart_set_interrupt(nullptr, nullptr);
      } catch (const std::exception& e) {
        status = BART_FAILED;
        *message = e.what();
      } catch (...) {
        status = BART_FAILED;
        *message = "unknown error";
      }
      {
        const std::lock_guard<std::mutex> lock(mutex);
        done = true;
      }
      finished.notify_one();
    });
    // A process that is killed inside a dirty NIF is not gone for its monitors until the NIF returns, so this thread, which is the process's,
    // looks itself whether the process is still wanted
    {
      std::unique_lock<std::mutex> lock(mutex);
      while (!finished.wait_for(lock, std::chrono::milliseconds(50), [&] { return done; })) {
        if (!enif_is_current_process_alive(env)) {
          const_cast<Stop*>(flags.of_caller)->raised.store(1);
        }
      }
    }
    worker.join();
  } catch (const std::exception& e) {
    *message = std::string("no thread for the engine: ") + e.what();
  } catch (...) {
    *message = "no thread for the engine";
  }
  return status;
}

// Progress goes to a process as {bartmachine_progress, Tag, Share}. The atom background in its place asks for a build in the background instead of a fit
struct Progress {
  bool wanted = false;
  bool background = false;
  ErlNifPid to;
  ErlNifEnv* tag_env = nullptr;
  ERL_NIF_TERM tag = 0;
  ~Progress() {
    if (tag_env != nullptr) {
      enif_free_env(tag_env);
    }
  }
  bool read(ErlNifEnv* env, ERL_NIF_TERM term) {
    background = is_atom(env, term, "background");
    if (background || is_atom(env, term, "undefined")) {
      return true;
    }
    const ERL_NIF_TERM* parts;
    int arity;
    if (!enif_get_tuple(env, term, &arity, &parts) || arity != 2 || !enif_get_local_pid(env, parts[0], &to)) {
      return false;
    }
    tag_env = enif_alloc_env();
    if (tag_env == nullptr) {
      return false;
    }
    tag = enif_make_copy(tag_env, parts[1]);
    wanted = true;
    return true;
  }
  bart_progress function() const { return wanted ? &Progress::send : nullptr; }
  static int send(double share, void* user) {
    Progress* p = static_cast<Progress*>(user);
    ErlNifEnv* env = enif_alloc_env();
    if (env != nullptr) {
      const ERL_NIF_TERM message = enif_make_tuple3(env, atom(env, "bartmachine_progress"), enif_make_copy(env, p->tag), enif_make_double(env, share));
      enif_send(nullptr, &p->to, env, message);  // from a thread that is not a scheduler's
      enif_free_env(env);
    }
    return 0;
  }
};

template <class T>
ERL_NIF_TERM binary_of(ErlNifEnv* env, const std::vector<T>& values) {
  return binary_of(env, values.data(), values.size() * sizeof(T));
}

const bart_model* model_of(ErlNifEnv* env, ERL_NIF_TERM term) {
  void* object;
  return enif_get_resource(env, term, MODEL, &object) ? static_cast<Model*>(object)->model : nullptr;
}

ERL_NIF_TERM new_model(ErlNifEnv* env, bart_model* model) {
  Model* resource = static_cast<Model*>(enif_alloc_resource(MODEL, sizeof(Model)));
  if (resource == nullptr) {
    bart_free(model);
    return error_of(env, BART_FAILED, "out of memory");
  }
  resource->model = model;
  const ERL_NIF_TERM term = enif_make_resource(env, resource);
  enif_release_resource(resource);
  return ok(env, term);
}

// Every NIF body runs inside this, so that a lack of memory in this file is an error and not the end of the virtual machine
template <class Body>
ERL_NIF_TERM guarded(ErlNifEnv* env, Body body) {
  try {
    return body();
  } catch (const std::exception& e) {
    return error_of(env, BART_FAILED, e.what());
  } catch (...) {
    return error_of(env, BART_FAILED, "unknown error");
  }
}

// ---- the NIFs

ERL_NIF_TERM nif_version(ErlNifEnv* env, int, const ERL_NIF_TERM[]) { return binary_of(env, std::string(bart_version())); }

ERL_NIF_TERM options_map(ErlNifEnv* env, const bart_options& o) {
  ERL_NIF_TERM map = enif_make_new_map(env);
  const auto put = [&](const char* name, ERL_NIF_TERM value) { enif_make_map_put(env, map, atom(env, name), value, &map); };
  const auto flag = [&](int32_t v) { return atom(env, v != 0 ? "true" : "false"); };
  put("num_trees", enif_make_int(env, o.num_trees));
  put("num_burn_in", enif_make_int(env, o.num_burn_in));
  put("num_samples", enif_make_int(env, o.num_samples));
  put("alpha", enif_make_double(env, o.alpha));
  put("beta", enif_make_double(env, o.beta));
  put("k", o.k == o.k ? enif_make_double(env, o.k) : atom(env, "undefined"));
  put("quantile", o.quantile == o.quantile ? enif_make_double(env, o.quantile) : atom(env, "undefined"));
  put("q", enif_make_double(env, o.q));
  put("nu", enif_make_double(env, o.nu));
  put("mh_prob_steps", enif_make_tuple3(env, enif_make_double(env, o.mh_prob_steps[0]), enif_make_double(env, o.mh_prob_steps[1]),
                                        enif_make_double(env, o.mh_prob_steps[2])));
  put("num_chains", enif_make_int(env, o.num_chains));
  put("thin", enif_make_int(env, o.thin));
  put("num_cuts", enif_make_int(env, o.num_cuts));
  put("dispersed_starts", flag(o.dispersed_starts));
  put("change_any_node", flag(o.change_any_node));
  put("keep_leaf_y_avg", flag(o.keep_leaf_y_avg));
  put("response_transform", atom(env, o.response_transform == BART_TRANSFORM_LOG ? "log" : "none"));
  put("nonparametric_errors", flag(o.nonparametric_errors));
  put("error_prior", atom(env, "undefined"));
  put("sample_k", o.sample_k < 0 ? atom(env, "undefined") : flag(o.sample_k));
  put("sparse", o.sparse < 0 ? atom(env, "undefined") : flag(o.sparse));
  put("num_warm_start", enif_make_int(env, o.num_warm_start));
  put("factor_orders", enif_make_int(env, o.factor_orders));
  put("use_missing_data", flag(o.use_missing_data));
  put("missing_indicators", flag(o.missing_indicators));
  put("s_sq_y", atom(env, o.s_sq_y == BART_VARIANCE ? "variance" : o.s_sq_y == BART_OLS_DF ? "ols_df" : "ols"));
  put("sig_sq_est", o.sig_sq_est == o.sig_sq_est ? enif_make_double(env, o.sig_sq_est) : atom(env, "undefined"));
  put("seed", o.has_seed != 0 ? enif_make_int(env, o.seed) : atom(env, "undefined"));
  return map;
}
ERL_NIF_TERM nif_default_options(ErlNifEnv* env, int, const ERL_NIF_TERM[]) {
  bart_options o;
  bart_options_default(&o, sizeof o);
  return options_map(env, o);
}

ERL_NIF_TERM nif_stop_new(ErlNifEnv* env, int, const ERL_NIF_TERM[]) {
  void* memory = enif_alloc_resource(STOP, sizeof(Stop));
  if (memory == nullptr) {
    return error_of(env, BART_FAILED, "out of memory");
  }
  Stop* stop = new (memory) Stop;
  stop->raised.store(0);
  ErlNifPid self;
  enif_self(env, &self);
  if (enif_monitor_process(env, stop, &self, &stop->monitor) != 0) {
    stop->raised.store(1);  // the process is dying already
  }
  const ERL_NIF_TERM term = enif_make_resource(env, stop);
  enif_release_resource(stop);
  return ok(env, term);
}

ERL_NIF_TERM nif_stop_set(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  void* object;
  int32_t raised;
  if (!enif_get_resource(env, argv[0], STOP, &object) || !get_flag(env, argv[1], &raised)) {
    return enif_make_badarg(env);
  }
  static_cast<Stop*>(object)->raised.store(raised);
  return atom(env, "ok");
}

template <class R, class M>
ERL_NIF_TERM new_resource(ErlNifEnv* env, ErlNifResourceType* type, M* model, void (*free)(M*));

// What a function gives that started a build
ERL_NIF_TERM started(ErlNifEnv* env, bart_status status, bart_build* build, const std::string& message) {
  return status == BART_OK ? new_resource<Build>(env, BUILD, build, bart_build_free) : error_of(env, status, message);
}

// fit(Columns, NumRows, Y, Options, Progress, CallerFlag, UserFlag)
ERL_NIF_TERM nif_fit(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    Table table;
    Array<double> y;
    Options options;
    Progress progress;
    Flags flags;
    if (!table.read(env, argv[0], argv[1]) || !y.read(env, argv[2]) || !progress.read(env, argv[4]) || !flags.read(env, argv[5], argv[6])) {
      return enif_make_badarg(env);
    }
    if (!table.problem.empty()) {
      return invalid(env, table.problem);
    }
    if (y.size != static_cast<std::size_t>(table.num_rows) || !options.read(env, argv[3], table.num_columns)) {
      return enif_make_badarg(env);
    }
    bart_model* model = nullptr;
    std::string message;
    if (progress.background) {
      bart_build* build = nullptr;
      const bart_status begun = on_thread(env, flags, &message, [&] { return bart_fit_start(table.table, y.data, &options.o, options.num_threads, &build); });
      return started(env, begun, build, message);
    }
    const bart_status status = on_thread(env, flags, &message, [&] {
      return bart_fit(table.table, y.data, &options.o, options.num_threads, progress.function(), &progress, &model);
    });
    return status == BART_OK ? new_model(env, model) : error_of(env, status, message);
  });
}

// The text that write(buffer, size) gives; false if it fails, with the error in bart_last_error()
template <class F>
bool read_text(F write, std::string* out) {
  std::size_t size = 0;
  if (write(nullptr, &size) != BART_OK) {
    return false;
  }
  std::vector<char> text(size + 1);
  if (write(text.data(), &size) != BART_OK) {
    return false;
  }
  *out = text.data();
  return true;
}
// The same as {ok, Binary}
template <class F>
ERL_NIF_TERM text_term(ErlNifEnv* env, F write) {
  std::string text;
  return read_text(write, &text) ? ok(env, binary_of(env, text)) : error_of(env, BART_INVALID, bart_last_error());
}

ERL_NIF_TERM results_term(ErlNifEnv* env, bart_results* r);

// Results that are freed when this ends, unless results_term() took them
struct Results {
  bart_results* r = nullptr;
  ~Results() { bart_results_free(r); }
  bart_results* take() {
    bart_results* given = r;
    r = nullptr;
    return given;
  }
};

// The value of {ok, Value}
ERL_NIF_TERM value_of(ErlNifEnv* env, ERL_NIF_TERM term) {
  const ERL_NIF_TERM* parts;
  int arity;
  enif_get_tuple(env, term, &arity, &parts);
  return parts[1];
}

// The options of bart_fit_cv(): a map with the names of bart_cv_options, lists as binaries; what it does not have keeps the engine's default
struct CvOptions {
  bart_cv_options o;
  Array<int32_t> trees, cuts, drawn, sparse, noise, folds;
  Array<double> k, nu, q, alpha;

  bool read(ErlNifEnv* env, ERL_NIF_TERM map, int32_t num_rows) {
    bart_cv_options_default(&o, sizeof o);
    if (!enif_is_map(env, map)) {
      return false;
    }
    ERL_NIF_TERM value;
    const auto given = [&](const char* name) { return enif_get_map_value(env, map, atom(env, name), &value) != 0; };
    const auto list = [&](const char* name, auto& from, auto& to, int32_t* count) {
      if (!given(name)) {
        return true;
      }
      if (!from.read(env, value) || from.size == 0 || from.size > 100000000) {
        return false;
      }
      to = from.data;
      *count = static_cast<int32_t>(from.size);
      return true;
    };
    int32_t num_q = 0, num_fold = num_rows;
    return list("num_trees_cvs", trees, o.num_trees_cvs, &o.num_num_trees_cvs) && list("k_cvs", k, o.k_cvs, &o.num_k_cvs) &&
           list("nu_cvs", nu, o.nu_cvs, &o.num_nu_q_cvs) && list("q_cvs", q, o.q_cvs, &num_q) && num_q == o.num_nu_q_cvs &&
           list("alpha_cvs", alpha, o.alpha_cvs, &o.num_alpha_cvs) && list("num_cuts_cvs", cuts, o.num_cuts_cvs, &o.num_num_cuts_cvs) &&
           list("sample_k_cvs", drawn, o.sample_k_cvs, &o.num_sample_k_cvs) && list("sparse_cvs", sparse, o.sparse_cvs, &o.num_sparse_cvs) &&
           list("heteroskedastic_cvs", noise, o.heteroskedastic_cvs, &o.num_heteroskedastic_cvs) &&
           list("folds", folds, o.folds, &num_fold) && num_fold == num_rows && (!given("num_folds") || get_int(env, value, &o.num_folds)) &&
           (!given("search") || get_int(env, value, &o.search)) && (!given("search_budget") || get_int(env, value, &o.search_budget)) &&
           (!given("loss") || get_int(env, value, &o.loss)) && (!given("prob_rule") || get_number(env, value, &o.prob_rule)) &&
           (!given("cv_chain_share") || get_number(env, value, &o.cv_chain_share)) &&
           (!given("share_models") || get_flag(env, value, &o.share_models));
  }
};

// summary(Model, Label1, Label0, ProbRule) -> {ok, Binary}: R's summary() of the model; the labels are binaries, or undefined for "1" and "0"
ERL_NIF_TERM nif_summary(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_model* m = model_of(env, argv[0]);
    std::string label_1, label_0;
    const bool named = !is_atom(env, argv[1], "undefined");
    double prob_rule = 0;
    if (m == nullptr || (named && (!get_text(env, argv[1], &label_1) || !get_text(env, argv[2], &label_0))) || !get_number(env, argv[3], &prob_rule)) {
      return enif_make_badarg(env);
    }
    const char* l1 = named ? label_1.c_str() : nullptr;
    const char* l0 = named ? label_0.c_str() : nullptr;
    return text_term(env, [&](char* buffer, std::size_t* size) { return bart_summary(m, l1, l0, prob_rule, buffer, size); });
  });
}

// replicates(Columns, NumRows, Y, Options, NumModels, Progress, CallerFlag, UserFlag) -> {ok, [Ref]}: the models of R's bartMachineArr after
// the first
ERL_NIF_TERM nif_replicates(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    Table table;
    Array<double> y;
    Options options;
    Progress progress;
    Flags flags;
    int32_t count = 0;
    if (!table.read(env, argv[0], argv[1]) || !y.read(env, argv[2]) || !get_int(env, argv[4], &count) || !progress.read(env, argv[5]) ||
        !flags.read(env, argv[6], argv[7])) {
      return enif_make_badarg(env);
    }
    if (!table.problem.empty()) {
      return invalid(env, table.problem);
    }
    if (count < 1 || count > 1000000) {
      return invalid(env, "there must be at least one replicate");
    }
    if (y.size != static_cast<std::size_t>(table.num_rows) || !options.read(env, argv[3], table.num_columns)) {
      return enif_make_badarg(env);
    }
    std::vector<bart_model*> models(static_cast<std::size_t>(count), nullptr);
    std::string message;
    const bart_status status = on_thread(env, flags, &message, [&] {
      return bart_replicates(table.table, y.data, &options.o, count, options.num_threads, progress.function(), &progress, models.data());
    });
    if (status != BART_OK) {
      return error_of(env, status, message);  // the engine gives all the models or none
    }
    // a model whose resource is made belongs to the garbage collector; the others are freed here if memory runs out
    std::vector<ERL_NIF_TERM> terms;
    for (std::size_t i = 0; i < models.size(); i++) {
      Model* resource = static_cast<Model*>(enif_alloc_resource(MODEL, sizeof(Model)));
      if (resource == nullptr) {
        for (std::size_t j = i; j < models.size(); j++) {
          bart_free(models[j]);
        }
        return error_of(env, BART_FAILED, "out of memory");
      }
      resource->model = models[i];
      terms.push_back(enif_make_resource(env, resource));
      enif_release_resource(resource);
    }
    return ok(env, enif_make_list_from_array(env, terms.data(), static_cast<unsigned>(terms.size())));
  });
}

ERL_NIF_TERM nif_serialize(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_model* model = model_of(env, argv[0]);
    std::size_t size = 0;
    if (model == nullptr) {
      return enif_make_badarg(env);
    }
    if (bart_serialize(model, nullptr, &size) != BART_OK) {
      return error_of(env, BART_FAILED, bart_last_error());
    }
    std::vector<unsigned char> bytes(size);
    if (bart_serialize(model, bytes.data(), &size) != BART_OK) {
      return error_of(env, BART_FAILED, bart_last_error());
    }
    return ok(env, binary_of(env, bytes.data(), size));
  });
}

ERL_NIF_TERM nif_deserialize(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    ErlNifBinary bytes;
    if (!enif_inspect_binary(env, argv[0], &bytes)) {
      return enif_make_badarg(env);
    }
    bart_model* model = nullptr;
    const bart_status status = bart_deserialize(bytes.data, bytes.size, &model);
    return status == BART_OK ? new_model(env, model) : error_of(env, status, bart_last_error());
  });
}

// set_labels(Model, [Label1, Label0]) -> ok: the names of the classes, that of the class coded 1 first, before other processes use the model
ERL_NIF_TERM nif_set_labels(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    void* object;
    std::vector<std::string> labels;
    ERL_NIF_TERM list = argv[1], head;
    if (!enif_get_resource(env, argv[0], MODEL, &object)) {
      return enif_make_badarg(env);
    }
    while (enif_get_list_cell(env, list, &head, &list)) {
      labels.emplace_back();
      if (!get_text(env, head, &labels.back())) {
        return enif_make_badarg(env);
      }
    }
    if (labels.size() != 2) {
      return enif_make_badarg(env);
    }
    const char* const pointers[] = {labels[0].c_str(), labels[1].c_str()};
    const bart_status status = bart_set_labels(static_cast<Model*>(object)->model, pointers);
    return status == BART_OK ? atom(env, "ok") : error_of(env, status, bart_last_error());
  });
}

// What a model is: a map
ERL_NIF_TERM nif_info(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_model* m = model_of(env, argv[0]);
    if (m == nullptr) {
      return enif_make_badarg(env);
    }
    ERL_NIF_TERM map = enif_make_new_map(env);
    const auto put = [&](const char* name, ERL_NIF_TERM value) { enif_make_map_put(env, map, atom(env, name), value, &map); };
    const auto text = [&](const char* s) { return binary_of(env, std::string(s == nullptr ? "" : s)); };
    put("classification", atom(env, bart_is_classification(m) != 0 ? "true" : "false"));
    std::vector<ERL_NIF_TERM> labels;  // of the classes, that of the class coded 1 first; none if they are not known
    for (int32_t i = 0; i < bart_num_labels(m); i++) {
      labels.push_back(text(bart_label(m, i)));
    }
    put("labels", enif_make_list_from_array(env, labels.data(), static_cast<unsigned>(labels.size())));
    put("num_trees", enif_make_int(env, bart_num_trees(m)));
    put("num_samples", enif_make_int(env, bart_num_samples(m)));
    put("num_iterations", enif_make_int(env, bart_num_iterations(m)));
    put("num_chains", enif_make_int(env, bart_num_chains(m)));
    put("num_burn_in", enif_make_int(env, bart_num_burn_in(m)));
    put("num_rows", enif_make_int(env, bart_num_rows(m)));
    std::vector<ERL_NIF_TERM> features, columns;
    for (int32_t j = 0; j < bart_num_features(m); j++) {
      features.push_back(text(bart_feature_name(m, j)));
    }
    for (int32_t j = 0; j < bart_num_columns(m); j++) {
      std::vector<ERL_NIF_TERM> levels;
      for (int32_t l = 0; l < bart_column_num_levels(m, j); l++) {
        levels.push_back(text(bart_column_level(m, j, l)));
      }
      columns.push_back(enif_make_tuple2(env, text(bart_column_name(m, j)), enif_make_list_from_array(env, levels.data(), static_cast<unsigned>(levels.size()))));
    }
    put("features", enif_make_list_from_array(env, features.data(), static_cast<unsigned>(features.size())));
    put("columns", enif_make_list_from_array(env, columns.data(), static_cast<unsigned>(columns.size())));
    return map;
  });
}

// What is in a model, without new data: data(Model, What) -> {ok, Binary}. {split_counts, CountTrees} and {inclusion_shares, CountTrees}: with true
// the trees that use a feature are counted, not the splits.
ERL_NIF_TERM nif_data(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_model* m = model_of(env, argv[0]);
    if (m == nullptr) {
      return enif_make_badarg(env);
    }
    const std::size_t draws = bart_num_samples(m), trees = bart_num_trees(m), p = bart_num_features(m);
    const std::size_t record = (static_cast<std::size_t>(bart_num_iterations(m)) + 1) * bart_num_chains(m);
    const ERL_NIF_TERM what = argv[1];
    const ERL_NIF_TERM* parts;
    int arity;
    int32_t count_trees;
    bart_status status;
    ERL_NIF_TERM result;
    if (is_atom(env, what, "sigsqs") || is_atom(env, what, "convergence") || is_atom(env, what, "sigsq_record") || is_atom(env, what, "acceptance_record")) {
      std::vector<double> out(is_atom(env, what, "sigsqs") ? draws : is_atom(env, what, "convergence") ? 3 : record);
      status = is_atom(env, what, "sigsqs")         ? bart_sigsqs(m, out.data())
               : is_atom(env, what, "convergence")  ? bart_convergence(m, out.data())
               : is_atom(env, what, "sigsq_record") ? bart_sigsq_record(m, out.data())
                                                    : bart_acceptance_record(m, out.data());
      result = binary_of(env, out);
    } else if (is_atom(env, what, "split_probabilities") || is_atom(env, what, "split_concentrations")) {
      std::vector<double> out(is_atom(env, what, "split_probabilities") ? p : std::max<std::size_t>(record, 1));
      status = is_atom(env, what, "split_probabilities") ? bart_split_probabilities(m, out.data()) : bart_split_concentrations(m, out.data());
      result = binary_of(env, out);
    } else if (is_atom(env, what, "interaction_counts")) {
      std::vector<int32_t> out(p * p);
      status = bart_interaction_counts(m, out.data());
      result = binary_of(env, out);
    } else if (enif_get_tuple(env, what, &arity, &parts) && arity == 2 && get_flag(env, parts[1], &count_trees) && is_atom(env, parts[0], "split_counts")) {
      std::vector<int32_t> out(draws * p);
      status = bart_inclusion_counts(m, count_trees, out.data());
      result = binary_of(env, out);
    } else if (enif_get_tuple(env, what, &arity, &parts) && arity == 2 && get_flag(env, parts[1], &count_trees) && is_atom(env, parts[0], "inclusion_shares")) {
      std::vector<double> out(p);
      status = bart_inclusion_shares(m, count_trees, out.data());
      result = binary_of(env, out);
    } else if (is_atom(env, what, "tree_shapes")) {
      std::vector<int32_t> depths(draws * trees), nodes(draws * trees);
      status = bart_tree_shapes(m, depths.data(), nodes.data());
      result = enif_make_tuple2(env, binary_of(env, depths), binary_of(env, nodes));
    } else {
      return enif_make_badarg(env);
    }
    return status == BART_OK ? ok(env, result) : error_of(env, status, bart_last_error());
  });
}

// predict(Model, What, Columns, NumRows, NumThreads, CallerFlag, UserFlag) -> {ok, Binary}
// What: mean | {mean, SummarizePosteriorVia} (BART_SUMMARIZE_VIA_...) | posterior | {credible, ConfLevel} | {prediction, ConfLevel, NumDrawsPerRow} | {partial_dependence, Feature, Values}
ERL_NIF_TERM nif_predict(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_model* m = model_of(env, argv[0]);
    Table table;
    Flags flags;
    int32_t threads;
    if (m == nullptr || !table.read(env, argv[2], argv[3]) || !get_int(env, argv[4], &threads) || !flags.read(env, argv[5], argv[6])) {
      return enif_make_badarg(env);
    }
    if (!table.problem.empty()) {
      return invalid(env, table.problem);
    }
    const std::size_t n = table.num_rows, draws = bart_num_samples(m);
    const ERL_NIF_TERM* parts = nullptr;
    int arity = 0;
    const ERL_NIF_TERM what = argv[1];
    enif_get_tuple(env, what, &arity, &parts);
    double conf_level = 0;
    int32_t extra = 0;
    Array<double> values;
    std::vector<double> out;
    std::string message;
    bart_status status;
    if (is_atom(env, what, "mean")) {
      out.resize(n);
      status = on_thread(env, flags, &message, [&] { return bart_predict(m, table.table, threads, out.data()); });
    } else if (arity == 2 && is_atom(env, parts[0], "mean") && get_int(env, parts[1], &extra)) {
      out.resize(n);
      status = on_thread(env, flags, &message, [&] { return bart_predict_via(m, table.table, extra, threads, out.data()); });
    } else if (is_atom(env, what, "posterior")) {
      out.resize(n * draws);
      status = on_thread(env, flags, &message, [&] { return bart_posterior(m, table.table, threads, out.data()); });
    } else if (arity == 2 && is_atom(env, parts[0], "credible") && get_number(env, parts[1], &conf_level)) {
      out.resize(2 * n);
      status = on_thread(env, flags, &message, [&] { return bart_credible_intervals(m, table.table, conf_level, threads, out.data()); });
    } else if (arity == 3 && is_atom(env, parts[0], "prediction") && get_number(env, parts[1], &conf_level) && get_int(env, parts[2], &extra)) {
      out.resize(2 * n);
      status = on_thread(env, flags, &message, [&] { return bart_prediction_intervals(m, table.table, conf_level, extra, threads, out.data()); });
    } else if (arity == 3 && is_atom(env, parts[0], "partial_dependence") && get_int(env, parts[1], &extra) && values.read(env, parts[2])) {
      if (values.size == 0 || values.size > 100000000) {
        return invalid(env, "there are no values");
      }
      out.resize(values.size * draws);
      status = on_thread(env, flags, &message, [&] {
        return bart_partial_dependence(m, table.table, extra, values.data, static_cast<int32_t>(values.size), threads, out.data());
      });
    } else {
      return enif_make_badarg(env);
    }
    return status == BART_OK ? ok(env, binary_of(env, out)) : error_of(env, status, message);
  });
}

// average_prediction(Models, Columns, NumRows, NumThreads, CallerFlag, UserFlag) -> {ok, Binary}: R's average of a bartMachineArr
ERL_NIF_TERM nif_average_prediction(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    unsigned count = 0;
    Table table;
    Flags flags;
    int32_t threads;
    if (!enif_get_list_length(env, argv[0], &count) || count > 1000000 || !table.read(env, argv[1], argv[2]) || !get_int(env, argv[3], &threads) ||
        !flags.read(env, argv[4], argv[5])) {
      return enif_make_badarg(env);
    }
    // the terms of argv keep the models alive until the NIF returns
    std::vector<const bart_model*> models;
    ERL_NIF_TERM list = argv[0], head;
    while (enif_get_list_cell(env, list, &head, &list)) {
      const bart_model* m = model_of(env, head);
      if (m == nullptr) {
        return enif_make_badarg(env);
      }
      models.push_back(m);
    }
    if (!table.problem.empty()) {
      return invalid(env, table.problem);
    }
    std::vector<double> out(table.num_rows);
    std::string message;
    const bart_status status = on_thread(env, flags, &message, [&] {
      return bart_average_prediction(models.data(), static_cast<int32_t>(models.size()), table.table, threads, out.data());
    });
    return status == BART_OK ? ok(env, binary_of(env, out)) : error_of(env, status, message);
  });
}

// The extended options of a cross-validation of a regression; term: {Heteroskedastic, NumVarianceTrees, VariancePriorSd}, the last two undefined for the engine's default
bool noise_options(ErlNifEnv* env, ERL_NIF_TERM term, bart_extended_options* e) {
  const ERL_NIF_TERM* parts;
  int arity;
  bart_extended_options_default(e, sizeof *e);
  return enif_get_tuple(env, term, &arity, &parts) && arity == 3 && get_flag(env, parts[0], &e->heteroskedastic) &&
         (is_atom(env, parts[1], "undefined") || get_int(env, parts[1], &e->num_variance_trees)) &&
         (is_atom(env, parts[2], "undefined") || get_number(env, parts[2], &e->variance_prior_sd));
}

// study(What, Columns, NumRows, Y, Options, Progress, CallerFlag, UserFlag): what builds many models, or needs the data and the options
ERL_NIF_TERM nif_study(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    Table table;
    Array<double> y;
    Options options;
    Progress progress;
    Flags flags;
    if (!table.read(env, argv[1], argv[2]) || !y.read(env, argv[3]) || !progress.read(env, argv[5]) || !flags.read(env, argv[6], argv[7])) {
      return enif_make_badarg(env);
    }
    if (!table.problem.empty()) {
      return invalid(env, table.problem);
    }
    if (y.size != static_cast<std::size_t>(table.num_rows) || !options.read(env, argv[4], table.num_columns)) {
      return enif_make_badarg(env);
    }
    const bart_table* t = table.table;
    const bart_options* o = &options.o;
    const int32_t threads = options.num_threads;
    const std::size_t n = table.num_rows;
    std::string message;
    // the number of features, which sizes most results
    int32_t features = 0;
    if (bart_count_features(t, o, &features) != BART_OK) {
      return error_of(env, BART_INVALID, bart_last_error());
    }
    const std::size_t p = features;
    const ERL_NIF_TERM* parts = nullptr;
    int arity = 0;
    enif_get_tuple(env, argv[0], &arity, &parts);
    const auto is = [&](const char* name, int size) { return arity == size && is_atom(env, parts[0], name); };
    bart_status status;
    ERL_NIF_TERM result;
    if (is_atom(env, argv[0], "feature_names")) {
      std::size_t size = 0;
      if (bart_feature_names_of(t, o, nullptr, &size) != BART_OK) {
        return error_of(env, BART_INVALID, bart_last_error());
      }
      std::vector<char> names(size + 1);
      status = bart_feature_names_of(t, o, names.data(), &size);
      result = binary_of(env, names.data(), size);
    } else if (is("cross_validate", 11) || is("cross_validate", 12)) {
      // {cross_validate, NumPoints, K, Q, Nu, Alpha, NumTrees, {Fold, NumFolds}, Loss, ProbRule, SummarizePosteriorVia}: binaries, empty for what the grid does not vary;
      // -> {ok, Items}. An element more, that of noise_options(), for regressions that may be heteroskedastic
      Array<double> k, q, nu, alpha;
      Array<int32_t> trees, fold;
      int32_t points, num_folds, loss, via;
      double prob_rule;
      const ERL_NIF_TERM* folds;
      int two;
      if (!get_int(env, parts[1], &points) || points < 1 || points > 1000000 || !k.read(env, parts[2]) || !q.read(env, parts[3]) ||
          !nu.read(env, parts[4]) || !alpha.read(env, parts[5]) || !trees.read(env, parts[6]) || !enif_get_tuple(env, parts[7], &two, &folds) ||
          two != 2 || !fold.read(env, folds[0]) || !get_int(env, folds[1], &num_folds) || !get_int(env, parts[8], &loss) ||
          !get_number(env, parts[9], &prob_rule) || !get_int(env, parts[10], &via)) {
        return enif_make_badarg(env);
      }
      const bool of_noise = arity == 12;
      bart_extended_options noise;
      if (of_noise && !noise_options(env, parts[11], &noise)) {
        return enif_make_badarg(env);
      }
      const std::size_t np = points;
      for (std::size_t size : {k.size, q.size, nu.size, alpha.size, trees.size}) {
        if (size != 0 && size != np) {
          return enif_make_badarg(env);
        }
      }
      if (fold.size != 0 && fold.size != n) {
        return invalid(env, "there must be one fold per row");
      }
      const bart_grid grid = {points, k.or_null(), q.or_null(), nu.or_null(), alpha.or_null(), trees.or_null()};
      Results out;
      status = on_thread(env, flags, &message, [&] {
        return bart_k_fold_cv_via(t, y.data, o, of_noise ? &noise : nullptr, &grid, fold.or_null(), num_folds, loss, prob_rule, via, threads, progress.function(), &progress, &out.r);
      });
      return status == BART_OK ? results_term(env, out.take()) : error_of(env, status, message);
    } else if (is("fit_messages", 3)) {  // {fit_messages, TargetLevel, IntegerResponse} -> {ok, Text}
      std::string target;
      int32_t whole;
      if (!get_text(env, parts[1], &target) || !get_flag(env, parts[2], &whole)) {
        return enif_make_badarg(env);
      }
      return text_term(env, [&](char* buffer, std::size_t* size) { return bart_fit_messages(t, o, target.c_str(), whole, buffer, size); });
    } else if (is("cv_messages", 2) || is("fit_cv", 2) || is("fit_cv", 3)) {
      // {cv_messages, CvOptions} -> {ok, Text}, before the settings are tried; {fit_cv, CvOptions} -> {ok, {{model | extended, Model}, Items, Text of the choice}},
      // the model an extended one with response_transform log; {fit_cv, CvOptions, that of noise_options()} for a regression whose models may be heteroskedastic.
      // In the background {ok, Build}, as everywhere: build_call() then gives the model and the items
      CvOptions cv;
      if (!cv.read(env, parts[1], table.num_rows)) {
        return enif_make_badarg(env);
      }
      if (is("cv_messages", 2)) {
        return text_term(env, [&](char* buffer, std::size_t* size) { return bart_cv_messages(o, &cv.o, nullptr, buffer, size); });
      }
      bart_model* model = nullptr;
      bart_extended* extended = nullptr;
      const bool of_log = o->response_transform == BART_TRANSFORM_LOG, of_noise = arity == 3;
      bart_extended_options noise;
      if (of_noise && !noise_options(env, parts[2], &noise)) {
        return enif_make_badarg(env);
      }
      if (progress.background) {
        bart_build* build = nullptr;
        status = on_thread(env, flags, &message, [&] {
          return of_noise ? bart_fit_regression_cv_start(t, y.data, o, &noise, &cv.o, threads, &build)
                 : of_log ? bart_fit_extended_cv_start(t, y.data, o, &cv.o, threads, &build)
                          : bart_fit_cv_start(t, y.data, o, &cv.o, threads, &build);
        });
        return started(env, status, build, message);
      }
      Results stats;
      status = on_thread(env, flags, &message, [&] {
        if (of_noise) {
          return bart_fit_regression_cv(t, y.data, o, &noise, &cv.o, threads, progress.function(), &progress, &model, &extended, &stats.r);
        }
        return of_log ? bart_fit_extended_cv(t, y.data, o, &cv.o, threads, progress.function(), &progress, &extended, &stats.r)
                      : bart_fit_cv(t, y.data, o, &cv.o, threads, progress.function(), &progress, &model, &stats.r);
      });
      if (status != BART_OK) {
        return error_of(env, status, message);
      }
      // owns the model from here on
      ERL_NIF_TERM made = value_of(env, extended != nullptr ? new_resource<Extended>(env, EXTENDED, extended, bart_extended_free) : new_model(env, model));
      made = enif_make_tuple2(env, atom(env, extended != nullptr ? "extended" : "model"), made);
      std::string text;
      if (!read_text([&](char* buffer, std::size_t* size) { return bart_cv_messages(o, &cv.o, stats.r, buffer, size); }, &text)) {
        return error_of(env, BART_INVALID, bart_last_error());
      }
      return ok(env, enif_make_tuple3(env, made, value_of(env, results_term(env, stats.take())), binary_of(env, text)));
    } else if (is("select_variables_cv", 8)) {
      // {select_variables_cv, {Fold, NumFolds}, NumReplicates, NumPermutations, NumTrees, Alpha, NumTreesFinal, ProbRule} -> {ok, Items}
      Array<int32_t> fold;
      int32_t num_folds, replicates, permutations, trees, trees_final;
      double alpha, prob_rule;
      const ERL_NIF_TERM* folds;
      int two;
      if (!enif_get_tuple(env, parts[1], &two, &folds) || two != 2 || !fold.read(env, folds[0]) || !get_int(env, folds[1], &num_folds) ||
          !get_int(env, parts[2], &replicates) || !get_int(env, parts[3], &permutations) || !get_int(env, parts[4], &trees) ||
          !get_number(env, parts[5], &alpha) || !get_int(env, parts[6], &trees_final) || !get_number(env, parts[7], &prob_rule) ||
          (fold.size != 0 && fold.size != n)) {
        return enif_make_badarg(env);
      }
      Results out;
      status = on_thread(env, flags, &message, [&] {
        return bart_select_variables_cv(t, y.data, o, fold.or_null(), num_folds, replicates, permutations, trees, alpha, trees_final, prob_rule, threads,
                                        progress.function(), &progress, &out.r);
      });
      return status == BART_OK ? results_term(env, out.take()) : error_of(env, status, message);
    } else if (is("permutation_test", 4)) {
      // {permutation_test, Columns, NumPermutations, StopAfter}: StopAfter 0 for no stop; the fits of the permutations done
      Array<int32_t> columns;
      int32_t permutations, stop_after, done = 0;
      if (!columns.read(env, parts[1]) || !get_int(env, parts[2], &permutations) || !get_int(env, parts[3], &stop_after)) {
        return enif_make_badarg(env);
      }
      if (permutations < 1 || permutations > 100000000) {
        return invalid(env, "there must be at least one permutation");
      }
      double fit = 0, p_value = 0;
      std::vector<double> fits(permutations);
      status = on_thread(env, flags, &message, [&] {
        return bart_permutation_test_ex(t, y.data, o, columns.or_null(), static_cast<int32_t>(columns.size), permutations, stop_after, threads,
                                        progress.function(), &progress, &fit, fits.data(), &done, &p_value);
      });
      fits.resize(static_cast<std::size_t>(std::max(done, 0)));
      result = enif_make_tuple3(env, binary_of(env, &fit, sizeof fit), binary_of(env, fits), binary_of(env, &p_value, sizeof p_value));
    } else if (is("linearity_test", 3)) {
      // {linearity_test, NumPermutations, StopAfter}: the response is y itself, not its residuals; the fits of the sign-flip draws done
      int32_t permutations, stop_after, done = 0;
      if (!get_int(env, parts[1], &permutations) || !get_int(env, parts[2], &stop_after)) {
        return enif_make_badarg(env);
      }
      if (permutations < 1 || permutations > 100000000) {
        return invalid(env, "there must be at least one permutation");
      }
      double fit = 0, p_value = 0;
      std::vector<double> fits(permutations);
      status = on_thread(env, flags, &message, [&] {
        return bart_linearity_test(t, y.data, o, permutations, stop_after, threads, progress.function(), &progress, &fit, fits.data(), &done,
                                   &p_value);
      });
      fits.resize(static_cast<std::size_t>(std::max(done, 0)));
      result = enif_make_tuple3(env, binary_of(env, &fit, sizeof fit), binary_of(env, fits), binary_of(env, &p_value, sizeof p_value));
    } else if (is_atom(env, argv[0], "ols_residuals")) {
      std::vector<double> out(n);
      status = bart_ols_residuals(t, y.data, out.data());
      result = binary_of(env, out);
    } else if (is("model_matrix", 2)) {
      // {model_matrix, Defaults}: with Defaults true the matrix of R's dummify_data(), else that of the options
      int32_t defaults;
      if (!get_flag(env, parts[1], &defaults)) {
        return enif_make_badarg(env);
      }
      std::vector<double> out(n * p);
      status = bart_model_matrix(t, defaults ? nullptr : o, out.data());
      result = binary_of(env, out);
    } else if (is("select_variables", 5)) {
      int32_t average, permutations, trees;
      double alpha;
      if (!get_int(env, parts[1], &average) || !get_int(env, parts[2], &permutations) || !get_int(env, parts[3], &trees) || !get_number(env, parts[4], &alpha)) {
        return enif_make_badarg(env);
      }
      std::vector<double> inclusion(p), local(p), se(p);
      std::vector<int32_t> chosen(3 * p);
      double max = 0;
      status = on_thread(env, flags, &message, [&] {
        return bart_select_variables_with_cutoffs(t, y.data, o, average, permutations, trees, alpha, threads, progress.function(), &progress,
                                                  inclusion.data(), chosen.data(), local.data(), &max, se.data());
      });
      const ERL_NIF_TERM terms[] = {binary_of(env, inclusion), binary_of(env, chosen), binary_of(env, local), binary_of(env, &max, sizeof max),
                                    binary_of(env, se)};
      result = enif_make_tuple_from_array(env, terms, 5);
    } else if (is("replicate_inclusion", 3)) {
      int32_t models, count_trees;
      if (!get_int(env, parts[1], &models) || !get_flag(env, parts[2], &count_trees)) {
        return enif_make_badarg(env);
      }
      if (models < 1 || models > 1000000) {
        return invalid(env, "there must be at least one model");
      }
      std::vector<double> out(static_cast<std::size_t>(models) * p);
      status = on_thread(env, flags, &message, [&] {
        return bart_replicate_inclusion(t, y.data, o, models, count_trees, threads, progress.function(), &progress, out.data());
      });
      result = binary_of(env, out);
    } else if (is("replicate_interactions", 2)) {
      int32_t models;
      if (!get_int(env, parts[1], &models)) {
        return enif_make_badarg(env);
      }
      std::vector<double> mean(p * p), sd(p * p);
      status = on_thread(env, flags, &message, [&] {
        return bart_replicate_interactions(t, y.data, o, models, threads, progress.function(), &progress, mean.data(), sd.data());
      });
      result = enif_make_tuple2(env, binary_of(env, mean), binary_of(env, sd));
    } else if (is("rmse_by_num_trees", 5)) {
      Array<int32_t> sizes;
      int32_t replicates, in_sample;
      double holdout_share;
      if (!sizes.read(env, parts[1]) || !get_int(env, parts[2], &replicates) || !get_flag(env, parts[3], &in_sample) || !get_number(env, parts[4], &holdout_share)) {
        return enif_make_badarg(env);
      }
      if (sizes.size == 0 || replicates < 1 || replicates > 1000000) {
        return invalid(env, "there must be a number of trees and a replicate");
      }
      std::vector<double> out(sizes.size * replicates);
      status = on_thread(env, flags, &message, [&] {
        return bart_rmse_by_num_trees(t, y.data, o, sizes.data, static_cast<int32_t>(sizes.size), replicates, in_sample, holdout_share, threads,
                                      progress.function(), &progress, out.data());
      });
      result = binary_of(env, out);
    } else {
      return enif_make_badarg(env);
    }
    return status == BART_OK ? ok(env, result) : error_of(env, status, message.empty() ? bart_last_error() : message);
  });
}

// ---- figures

ERL_NIF_TERM new_figure(ErlNifEnv* env, bart_status status, bart_figure* figure) {
  if (status != BART_OK) {
    return error_of(env, status, bart_last_error());
  }
  Figure* resource = static_cast<Figure*>(enif_alloc_resource(FIGURE, sizeof(Figure)));
  if (resource == nullptr) {
    bart_figure_free(figure);
    return error_of(env, BART_FAILED, "out of memory");
  }
  resource->figure = figure;
  const ERL_NIF_TERM term = enif_make_resource(env, resource);
  enif_release_resource(resource);
  return ok(env, term);
}

bool get_names(ErlNifEnv* env, ERL_NIF_TERM list, std::vector<std::string>* names, std::vector<const char*>* pointers) {
  ERL_NIF_TERM head;
  while (enif_get_list_cell(env, list, &head, &list)) {
    names->emplace_back();
    if (!get_text(env, head, &names->back())) {
      return false;
    }
  }
  for (const std::string& name : *names) {
    pointers->push_back(name.c_str());
  }
  return enif_is_empty_list(env, list) != 0;
}

// plot(What): a tuple whose first element names the figure. The sizes of all binaries are checked here: the engine cannot.
ERL_NIF_TERM nif_plot(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const ERL_NIF_TERM* a;
    int arity;
    if (!enif_get_tuple(env, argv[0], &arity, &a) || arity < 2) {
      return enif_make_badarg(env);
    }
    const auto is = [&](const char* name, int size) { return arity == size && is_atom(env, a[0], name); };
    const ERL_NIF_TERM bad = invalid(env, "the parts of the figure have different sizes");
    bart_figure* figure = nullptr;
    // the builder runs before its figure is read: as two arguments of one call they would have no order
    const auto made = [&](bart_status status) { return new_figure(env, status, figure); };
    Array<double> x, y, lower, upper;
    Array<int32_t> counts;
    std::vector<std::string> names;
    std::vector<const char*> pointers;
    int32_t i1 = 0, i2 = 0, i3 = 0;
    double d1 = 0, d2 = 0;
    std::string text;
    const bart_model* m = arity == 2 || is("sigsq_histogram", 4) ? model_of(env, a[1]) : nullptr;
    if (is("residuals_qq", 2) && x.read(env, a[1])) {
      return made(bart_plot_residuals_qq(x.or_null(), static_cast<int32_t>(x.size), &figure));
    } else if (is("residuals_vs", 4) && x.read(env, a[1]) && y.read(env, a[2]) && get_flag(env, a[3], &i1)) {
      if (x.size != y.size) {
        return bad;
      }
      return made(bart_plot_residuals_vs(x.or_null(), y.or_null(), static_cast<int32_t>(x.size), i1, &figure));
    } else if (is("sigsqs", 2) && m != nullptr) {
      return made(bart_plot_sigsqs(m, &figure));
    } else if (is("acceptance", 2) && m != nullptr) {
      return made(bart_plot_acceptance(m, &figure));
    } else if (is("tree_num_nodes", 2) && m != nullptr) {
      return made(bart_plot_tree_num_nodes(m, &figure));
    } else if (is("tree_depths", 2) && m != nullptr) {
      return made(bart_plot_tree_depths(m, &figure));
    } else if (is("sigsq_histogram", 4) && m != nullptr && get_number(env, a[2], &d1) && get_flag(env, a[3], &i1)) {
      return made(bart_plot_sigsq_histogram(m, d1, i1, &figure));
    } else if (is("y_vs_yhat", 8) && x.read(env, a[1]) && y.read(env, a[2]) && lower.read(env, a[3]) && upper.read(env, a[4]) && get_int(env, a[5], &i1) &&
               get_number(env, a[6], &d1) && get_flag(env, a[7], &i2)) {
      if (x.size != y.size || i1 < 0 || i1 > 2 || (i1 != 0 && (lower.size != x.size || upper.size != x.size))) {
        return bad;
      }
      return made(bart_plot_y_vs_yhat(x.or_null(), y.or_null(), i1 == 0 ? nullptr : lower.or_null(), i1 == 0 ? nullptr : upper.or_null(),
                                                 static_cast<int32_t>(x.size), i1, d1, i2, &figure));
    } else if ((is("var_importance", 6) || is("interactions", 6)) && get_names(env, a[1], &names, &pointers) && x.read(env, a[2]) && y.read(env, a[3]) &&
               get_int(env, a[4], &i1) && get_int(env, a[5], &i2)) {
      const std::size_t p = names.size(), size = is("interactions", 6) ? p * p : p;
      if (p == 0 || x.size != size || y.size != size) {
        return bad;
      }
      const int32_t features = static_cast<int32_t>(p);
      return made(is("interactions", 6) ? bart_plot_interactions(pointers.data(), x.data, y.data, features, i1, i2, &figure)
                                              : bart_plot_var_importance(pointers.data(), x.data, y.data, features, i1, i2, &figure));
    } else if (is("partial_dependence", 6) && x.read(env, a[1]) && y.read(env, a[2]) && get_number(env, a[3], &d1) && get_text(env, a[4], &text) &&
               get_flag(env, a[5], &i1)) {
      if (x.size == 0 || y.size == 0 || y.size % x.size != 0) {
        return bad;
      }
      return made(bart_plot_partial_dependence(x.data, static_cast<int32_t>(x.size), y.data, static_cast<int32_t>(y.size / x.size), d1, text.c_str(),
                                                     i1, &figure));
    } else if (is("multiclass_partial_dependence", 6) && x.read(env, a[1]) && y.read(env, a[2]) && get_number(env, a[3], &d1) && get_text(env, a[4], &text) &&
               get_names(env, a[5], &names, &pointers)) {
      const std::size_t cells = x.size * names.size();
      if (cells == 0 || y.size == 0 || y.size % cells != 0) {
        return bad;
      }
      return made(bart_plot_multiclass_partial_dependence(x.data, static_cast<int32_t>(x.size), y.data, static_cast<int32_t>(y.size / cells), pointers.data(),
                                                          static_cast<int32_t>(names.size()), d1, text.c_str(), &figure));
    } else if (is("multiclass_var_importance", 4) && get_names(env, a[1], &names, &pointers) && x.read(env, a[2]) && get_int(env, a[3], &i1)) {
      if (names.empty() || x.size != names.size()) {
        return bad;
      }
      return made(bart_plot_multiclass_var_importance(pointers.data(), x.data, static_cast<int32_t>(names.size()), i1, &figure));
    } else if (is("multiclass_permutation_test", 5) && get_number(env, a[1], &d1) && x.read(env, a[2]) && get_number(env, a[3], &d2) &&
               get_text(env, a[4], &text)) {
      return made(bart_plot_multiclass_permutation_test(d1, x.or_null(), static_cast<int32_t>(x.size), d2, text.c_str(), &figure));
    } else if (is("ordinal_permutation_test", 5) && get_number(env, a[1], &d1) && x.read(env, a[2]) && get_number(env, a[3], &d2) && get_text(env, a[4], &text)) {
      return made(bart_plot_ordinal_permutation_test(d1, x.or_null(), static_cast<int32_t>(x.size), d2, text.c_str(), &figure));
    } else if (is("rmse_by_num_trees", 4) && counts.read(env, a[1]) && x.read(env, a[2]) && get_flag(env, a[3], &i1)) {
      if (counts.size == 0 || x.size == 0 || x.size % counts.size != 0) {
        return bad;
      }
      return made(bart_plot_rmse_by_num_trees(counts.data, static_cast<int32_t>(counts.size), x.data, static_cast<int32_t>(x.size / counts.size), i1,
                                                    &figure));
    } else if (is("permutation_test", 7) && get_number(env, a[1], &d1) && x.read(env, a[2]) && get_number(env, a[3], &d2) && get_flag(env, a[4], &i1) &&
               get_int(env, a[5], &i2) && get_text(env, a[6], &text)) {
      return made(bart_plot_permutation_test(d1, x.or_null(), static_cast<int32_t>(x.size), d2, i1, i2, text.c_str(), &figure));
    } else if (is("variable_selection", 8) && get_names(env, a[1], &names, &pointers) && x.read(env, a[2]) && counts.read(env, a[3]) &&
               lower.read(env, a[4]) && get_number(env, a[5], &d1) && upper.read(env, a[6]) && get_int(env, a[7], &i3)) {
      const std::size_t p = names.size();
      if (p == 0 || x.size != p || counts.size != 3 * p || lower.size != p || upper.size != p) {
        return bad;
      }
      return made(bart_plot_variable_selection(pointers.data(), static_cast<int32_t>(p), x.data, counts.data, lower.data, d1, upper.data, i3, &figure));
    }
    return enif_make_badarg(env);
  });
}

// figure(Figure, rgba | png | json, Width, Height, Scale) -> {ok, Binary}
ERL_NIF_TERM nif_figure(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    void* object;
    int32_t width, height;
    double scale;
    if (!enif_get_resource(env, argv[0], FIGURE, &object) || !get_int(env, argv[2], &width) || !get_int(env, argv[3], &height) ||
        !get_number(env, argv[4], &scale)) {
      return enif_make_badarg(env);
    }
    const bart_figure* figure = static_cast<Figure*>(object)->figure;
    std::size_t size = 0;
    if (is_atom(env, argv[1], "json")) {
      if (bart_figure_json(figure, nullptr, &size) != BART_OK) {
        return error_of(env, BART_FAILED, bart_last_error());
      }
      std::vector<char> text(size + 1);
      if (bart_figure_json(figure, text.data(), &size) != BART_OK) {
        return error_of(env, BART_FAILED, bart_last_error());
      }
      return ok(env, binary_of(env, std::string(text.data())));
    }
    if (width < 1 || height < 1 || width > 20000 || height > 20000 || !(scale > 0) || scale > 100) {
      return invalid(env, "a figure is 1 to 20000 pixels wide and high, and its scale positive");
    }
    if (is_atom(env, argv[1], "rgba")) {
      std::vector<std::uint8_t> pixels(static_cast<std::size_t>(width) * height * 4);
      const bart_status status = bart_figure_render(figure, width, height, scale, pixels.data());
      return status == BART_OK ? ok(env, binary_of(env, pixels)) : error_of(env, status, bart_last_error());
    }
    if (is_atom(env, argv[1], "png")) {
      if (bart_figure_png(figure, width, height, scale, nullptr, &size) != BART_OK) {
        return error_of(env, BART_FAILED, bart_last_error());
      }
      std::vector<std::uint8_t> bytes(size);
      const bart_status status = bart_figure_png(figure, width, height, scale, bytes.data(), &size);
      return status == BART_OK ? ok(env, binary_of(env, bytes.data(), size)) : error_of(env, status, bart_last_error());
    }
    return enif_make_badarg(env);
  });
}

ERL_NIF_TERM nif_shapiro_wilk(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    Array<double> x;
    if (!x.read(env, argv[0])) {
      return enif_make_badarg(env);
    }
    double w = 0, p = 0;
    const bart_status status = bart_shapiro_wilk(x.or_null(), static_cast<int32_t>(x.size), &w, &p);
    return status == BART_OK ? ok(env, enif_make_tuple2(env, enif_make_double(env, w), enif_make_double(env, p))) : error_of(env, status, bart_last_error());
  });
}

// ---- the models built on the fits (bartMachine 2.3.0)

ERL_NIF_TERM nif_serialize_version(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_model* model = model_of(env, argv[0]);
    int32_t version;
    if (model == nullptr || !get_int(env, argv[1], &version)) {
      return enif_make_badarg(env);
    }
    std::size_t size = 0;
    bart_status status = bart_serialize_version(model, version, nullptr, &size);
    if (status != BART_OK) {
      return error_of(env, status, bart_last_error());
    }
    std::vector<unsigned char> bytes(size);
    status = bart_serialize_version(model, version, bytes.data(), &size);
    return status == BART_OK ? ok(env, binary_of(env, bytes.data(), size)) : error_of(env, status, bart_last_error());
  });
}

const char* kind_name(int32_t kind) { return bart_kind_name(kind); }

ERL_NIF_TERM nif_default_wrapper_options(ErlNifEnv* env, int, const ERL_NIF_TERM[]) {
  bart_wrapper_options w;
  bart_wrapper_options_default(&w, sizeof w);
  ERL_NIF_TERM map = enif_make_new_map(env);
  const auto put = [&](const char* name, ERL_NIF_TERM value) { enif_make_map_put(env, map, atom(env, name), value, &map); };
  const auto flag = [&](int32_t v) { return atom(env, v != 0 ? "true" : "false"); };
  put("conf_level", enif_make_double(env, w.conf_level));
  put("added_weights", atom(env, "undefined"));
  put("binary", flag(w.binary));
  put("propensity", atom(env, w.propensity == BART_PROPENSITY_NONE ? "none" : w.propensity == BART_PROPENSITY_GIVEN ? "given" : "estimated"));
  put("propensity_scores", atom(env, "undefined"));
  put("overlap_rule", atom(env, w.overlap_chisq != 0 ? "chisq" : "sd"));
  put("overlap_cut", w.overlap_cut == w.overlap_cut ? enif_make_double(env, w.overlap_cut) : atom(env, "undefined"));
  put("exclude_flagged", flag(w.exclude_flagged));
  put("event_level", atom(env, "undefined"));
  put("num_time_points", enif_make_int(env, w.num_time_points));
  put("log_transform", flag(w.log_transform));
  put("family", atom(env, w.negative_binomial != 0 ? "negative_binomial" : "poisson"));
  put("exposure", atom(env, "undefined"));
  put("prior_sd", w.prior_sd == w.prior_sd ? enif_make_double(env, w.prior_sd) : atom(env, "undefined"));
  put("dispersion_prior", enif_make_list2(env, enif_make_double(env, w.dispersion_prior[0]), enif_make_double(env, w.dispersion_prior[1])));
  put("sparse_covariates_only", flag(w.sparse_covariates_only));
  return map;
}

// The options of bart_wrapper_options: a map with every member, as bartmachine:default_wrapper_options/0 gives it, numbers in binaries
struct WrapperOptions {
  bart_wrapper_options w;
  Array<double> weights, scores, exposure, prior;
  std::string level;
  bool read(ErlNifEnv* env, ERL_NIF_TERM map) {
    bart_wrapper_options_default(&w, sizeof w);
    ERL_NIF_TERM value;
    const auto get = [&](const char* name) { return enif_get_map_value(env, map, atom(env, name), &value) != 0; };
    if (!(get("conf_level") && get_number(env, value, &w.conf_level)) || !(get("binary") && get_flag(env, value, &w.binary)) ||
        !(get("exclude_flagged") && get_flag(env, value, &w.exclude_flagged)) || !(get("num_time_points") && get_int(env, value, &w.num_time_points)) ||
        !(get("log_transform") && get_flag(env, value, &w.log_transform)) || !(get("sparse_covariates_only") && get_flag(env, value, &w.sparse_covariates_only))) {
      return false;
    }
    if (!get("added_weights")) {
      return false;
    }
    if (!is_atom(env, value, "undefined")) {
      static const double none = 0;
      if (!weights.read(env, value) || weights.size > 1000) {
        return false;
      }
      w.added_weights = weights.size == 0 ? &none : weights.data;  // an empty list is a list of the wrong length, not none
      w.num_added_weights = static_cast<int32_t>(weights.size);
    }
    if (!get("propensity")) {
      return false;
    }
    if (is_atom(env, value, "none")) {
      w.propensity = BART_PROPENSITY_NONE;
    } else if (is_atom(env, value, "estimated")) {
      w.propensity = BART_PROPENSITY_ESTIMATED;
    } else if (is_atom(env, value, "given")) {
      w.propensity = BART_PROPENSITY_GIVEN;
    } else {
      return false;
    }
    if (!get("propensity_scores")) {
      return false;
    }
    if (!is_atom(env, value, "undefined")) {
      if (!scores.read(env, value)) {
        return false;
      }
      w.propensity_scores = scores.or_null();
    }
    if (!get("overlap_rule") || !(is_atom(env, value, "sd") || is_atom(env, value, "chisq"))) {
      return false;
    }
    w.overlap_chisq = is_atom(env, value, "chisq");
    if (!get("overlap_cut") || !(is_atom(env, value, "undefined") || get_number(env, value, &w.overlap_cut))) {
      return false;
    }
    if (!get("event_level")) {
      return false;
    }
    if (!is_atom(env, value, "undefined")) {
      if (!get_text(env, value, &level)) {
        return false;
      }
      w.event_level = level.c_str();
    }
    if (!get("family") || !(is_atom(env, value, "poisson") || is_atom(env, value, "negative_binomial"))) {
      return false;
    }
    w.negative_binomial = is_atom(env, value, "negative_binomial");
    if (!get("exposure")) {
      return false;
    }
    if (!is_atom(env, value, "undefined")) {
      if (!exposure.read(env, value)) {
        return false;
      }
      w.exposure = exposure.or_null();
    }
    if (!get("prior_sd") || !(is_atom(env, value, "undefined") || get_number(env, value, &w.prior_sd))) {
      return false;
    }
    if (!get("dispersion_prior") || !prior.read(env, value) || prior.size != 2) {
      return false;
    }
    w.dispersion_prior[0] = prior.data[0];
    w.dispersion_prior[1] = prior.data[1];
    return true;
  }
};

const bart_wrapper* wrapper_of(ErlNifEnv* env, ERL_NIF_TERM term) {
  void* object;
  return enif_get_resource(env, term, WRAPPER, &object) ? static_cast<Wrapper*>(object)->model : nullptr;
}

ERL_NIF_TERM new_wrapper(ErlNifEnv* env, bart_wrapper* model) {
  Wrapper* resource = static_cast<Wrapper*>(enif_alloc_resource(WRAPPER, sizeof(Wrapper)));
  if (resource == nullptr) {
    bart_wrapper_free(model);
    return error_of(env, BART_FAILED, "out of memory");
  }
  resource->model = model;
  const ERL_NIF_TERM term = enif_make_resource(env, resource);
  enif_release_resource(resource);
  return ok(env, term);
}

// fit_wrapper(Kind, Columns, NumRows, Responses, Options, WrapperOptions, Progress, CallerFlag, UserFlag). Kind and Responses: {causal, Treatment, Y},
// {events, Time, Event}, {recurrent, Offsets, EventTimes, EndTime}, {hurdle, Y} or {count, Y}; the numbers in binaries. Kind is the number of added columns.
ERL_NIF_TERM nif_fit_wrapper(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    int32_t num_added;
    Table table;
    Options options;
    WrapperOptions wrapper;
    Progress progress;
    Flags flags;
    if (!get_int(env, argv[0], &num_added) || num_added < 0 || num_added > 3 || !table.read(env, argv[1], argv[2]) || !progress.read(env, argv[6]) ||
        !flags.read(env, argv[7], argv[8])) {
      return enif_make_badarg(env);
    }
    if (!table.problem.empty()) {
      return invalid(env, table.problem);
    }
    if (!options.read(env, argv[4], table.num_columns, num_added) || !wrapper.read(env, argv[5])) {
      return enif_make_badarg(env);
    }
    const std::size_t n = table.num_rows;
    if (wrapper.scores.size != 0 && wrapper.scores.size != n) {
      return invalid(env, "there must be one propensity score per row");
    }
    const ERL_NIF_TERM* parts;
    int arity;
    if (!enif_get_tuple(env, argv[3], &arity, &parts) || arity < 2) {
      return enif_make_badarg(env);
    }
    Array<double> a, b, c;
    Array<int32_t> codes;
    bart_wrapper* model = nullptr;
    bart_build* build = nullptr;
    const bool background = progress.background;
    std::string message;
    bart_status status;
    const bart_options* o = &options.o;
    const bart_wrapper_options* w = &wrapper.w;
    const int32_t threads = options.num_threads;
    if (arity == 3 && is_atom(env, parts[0], "causal") && a.read(env, parts[1]) && b.read(env, parts[2]) && a.size == n && b.size == n) {
      status = on_thread(env, flags, &message, [&] {
        return background ? bart_fit_causal_start(table.table, a.data, b.data, o, w, threads, &build)
                          : bart_fit_causal(table.table, a.data, b.data, o, w, threads, progress.function(), &progress, &model);
      });
    } else if (arity == 3 && is_atom(env, parts[0], "events") && a.read(env, parts[1]) && codes.read(env, parts[2]) && a.size == n && codes.size == n) {
      status = on_thread(env, flags, &message, [&] {
        return background ? bart_fit_events_start(table.table, a.data, codes.data, o, w, threads, &build)
                          : bart_fit_events(table.table, a.data, codes.data, o, w, threads, progress.function(), &progress, &model);
      });
    } else if (arity == 4 && is_atom(env, parts[0], "recurrent") && codes.read(env, parts[1]) && a.read(env, parts[2]) && b.read(env, parts[3]) &&
               codes.size == n + 1 && b.size == n && codes.data[0] == 0 && codes.data[n] == static_cast<int32_t>(a.size)) {
      for (std::size_t i = 0; i < n; i++) {
        if (codes.data[i + 1] < codes.data[i]) {
          return enif_make_badarg(env);
        }
      }
      status = on_thread(env, flags, &message, [&] {
        return background ? bart_fit_recurrent_start(table.table, codes.data, a.or_null(), b.data, o, w, threads, &build)
                          : bart_fit_recurrent(table.table, codes.data, a.or_null(), b.data, o, w, threads, progress.function(), &progress, &model);
      });
    } else if (arity == 2 && is_atom(env, parts[0], "hurdle") && a.read(env, parts[1]) && a.size == n) {
      status = on_thread(env, flags, &message, [&] {
        return background ? bart_fit_hurdle_start(table.table, a.data, o, w, threads, &build)
                          : bart_fit_hurdle(table.table, a.data, o, w, threads, progress.function(), &progress, &model);
      });
    } else if (arity == 2 && is_atom(env, parts[0], "count") && a.read(env, parts[1]) && a.size == n && (wrapper.exposure.size == 0 || wrapper.exposure.size == n)) {
      status = on_thread(env, flags, &message, [&] {
        return background ? bart_fit_count_start(table.table, a.data, o, w, threads, &build)
                          : bart_fit_count(table.table, a.data, o, w, threads, progress.function(), &progress, &model);
      });
    } else {
      return enif_make_badarg(env);
    }
    if (background) {
      return started(env, status, build, message);
    }
    return status == BART_OK ? new_wrapper(env, model) : error_of(env, status, message);
  });
}

ERL_NIF_TERM nif_wrapper_serialize(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_wrapper* model = wrapper_of(env, argv[0]);
    if (model == nullptr) {
      return enif_make_badarg(env);
    }
    std::size_t size = 0;
    if (bart_wrapper_serialize(model, nullptr, &size) != BART_OK) {
      return error_of(env, BART_FAILED, bart_last_error());
    }
    std::vector<unsigned char> bytes(size);
    if (bart_wrapper_serialize(model, bytes.data(), &size) != BART_OK) {
      return error_of(env, BART_FAILED, bart_last_error());
    }
    return ok(env, binary_of(env, bytes.data(), size));
  });
}

ERL_NIF_TERM nif_wrapper_deserialize(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    ErlNifBinary bytes;
    if (!enif_inspect_binary(env, argv[0], &bytes)) {
      return enif_make_badarg(env);
    }
    bart_wrapper* model = nullptr;
    const bart_status status = bart_wrapper_deserialize(bytes.data, bytes.size, &model);
    return status == BART_OK ? new_wrapper(env, model) : error_of(env, status, bart_last_error());
  });
}

ERL_NIF_TERM nif_kind_of(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    ErlNifBinary bytes;
    if (!enif_inspect_binary(env, argv[0], &bytes)) {
      return enif_make_badarg(env);
    }
    int32_t kind = 0;
    const bart_status status = bart_kind_of(bytes.data, bytes.size, &kind);
    return status == BART_OK ? ok(env, atom(env, kind_name(kind))) : error_of(env, status, bart_last_error());
  });
}

// What a model built on the fits is: a map
ERL_NIF_TERM nif_wrapper_info(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_wrapper* m = wrapper_of(env, argv[0]);
    if (m == nullptr) {
      return enif_make_badarg(env);
    }
    ERL_NIF_TERM map = enif_make_new_map(env);
    const auto put = [&](const char* name, ERL_NIF_TERM value) { enif_make_map_put(env, map, atom(env, name), value, &map); };
    const auto text = [&](const char* s) { return binary_of(env, std::string(s == nullptr ? "" : s)); };
    put("kind", atom(env, kind_name(bart_wrapper_kind(m))));
    put("use_missing_data", atom(env, bart_wrapper_use_missing_data(m) != 0 ? "true" : "false"));
    put("num_samples", enif_make_int(env, bart_wrapper_num_samples(m)));
    const char* level = bart_wrapper_event_level(m);
    put("event_level", level == nullptr ? atom(env, "undefined") : text(level));
    std::vector<ERL_NIF_TERM> roles, features, columns;
    for (int32_t r = 0; r < bart_wrapper_num_roles(m); r++) {
      roles.push_back(enif_make_tuple2(env, text(bart_wrapper_role(m, r)), enif_make_int(env, bart_wrapper_num_trees(m, r))));
    }
    for (int32_t j = 0; j < bart_wrapper_num_features(m); j++) {
      features.push_back(text(bart_wrapper_feature_name(m, j)));
    }
    for (int32_t j = 0; j < bart_wrapper_num_columns(m); j++) {
      std::vector<ERL_NIF_TERM> levels;
      for (int32_t l = 0; l < bart_wrapper_column_num_levels(m, j); l++) {
        levels.push_back(text(bart_wrapper_column_level(m, j, l)));
      }
      columns.push_back(enif_make_tuple2(env, text(bart_wrapper_column_name(m, j)), enif_make_list_from_array(env, levels.data(), static_cast<unsigned>(levels.size()))));
    }
    put("roles", enif_make_list_from_array(env, roles.data(), static_cast<unsigned>(roles.size())));
    put("features", enif_make_list_from_array(env, features.data(), static_cast<unsigned>(features.size())));
    put("columns", enif_make_list_from_array(env, columns.data(), static_cast<unsigned>(columns.size())));
    return map;
  });
}

// Results as a list of {Name, Dims, Binary of the numbers, column-major}; the results are freed
ERL_NIF_TERM results_term(ErlNifEnv* env, bart_results* r) {
  struct Free {
    bart_results* r;
    ~Free() { bart_results_free(r); }
  } free_them{r};
  std::vector<ERL_NIF_TERM> items;
  for (int32_t i = 0; i < bart_results_count(r); i++) {
    std::vector<ERL_NIF_TERM> dims;
    for (int32_t d = 0; d < bart_results_num_dims(r, i); d++) {
      dims.push_back(enif_make_int64(env, bart_results_dim(r, i, d)));
    }
    const std::size_t length = static_cast<std::size_t>(bart_results_length(r, i));
    items.push_back(enif_make_tuple3(env, binary_of(env, std::string(bart_results_name(r, i))),
                                     enif_make_list_from_array(env, dims.data(), static_cast<unsigned>(dims.size())),
                                     binary_of(env, bart_results_values(r, i), length * sizeof(double))));
  }
  return ok(env, enif_make_list_from_array(env, items.data(), static_cast<unsigned>(items.size())));
}

// wrapper_call(Model, What, Threads, CallerFlag, UserFlag). What: summary_text (-> {ok, Binary}), summary, fit_results, {causal_effects, Columns, NumRows, Scores, ConfLevel},
// {event_curves, Columns, NumRows, Horizon, ConfLevel}, {hazard_ratio, Columns1, NumRows1, Columns0, NumRows0, Event, ConfLevel},
// {recurrent, Columns, NumRows, Offsets, EventTimes, EndTime, ConfLevel}, {hurdle, Columns, NumRows, ConfLevel, Seed, KeepDraws},
// {count, Columns, NumRows, Exposure, ConfLevel, KeepDraws}
ERL_NIF_TERM nif_wrapper_call(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_wrapper* m = wrapper_of(env, argv[0]);
    int32_t threads;
    Flags flags;
    if (m == nullptr || !get_int(env, argv[2], &threads) || !flags.read(env, argv[3], argv[4])) {
      return enif_make_badarg(env);
    }
    const ERL_NIF_TERM what = argv[1];
    bart_results* out = nullptr;
    std::string message;
    bart_status status;
    if (is_atom(env, what, "summary_text")) {
      return text_term(env, [&](char* buffer, std::size_t* size) { return bart_wrapper_summary_text(m, buffer, size); });
    }
    if (is_atom(env, what, "summary") || is_atom(env, what, "fit_results")) {
      status = is_atom(env, what, "summary") ? bart_wrapper_summary(m, &out) : bart_wrapper_fit_results(m, &out);
      if (status != BART_OK) {
        message = bart_last_error();
      }
      return status == BART_OK ? results_term(env, out) : error_of(env, status, message);
    }
    const ERL_NIF_TERM* parts;
    int arity;
    Table table, other;
    if (!enif_get_tuple(env, what, &arity, &parts) || arity < 5 || !table.read(env, parts[1], parts[2])) {
      return enif_make_badarg(env);
    }
    if (!table.problem.empty()) {
      return invalid(env, table.problem);
    }
    const std::size_t n = table.num_rows;
    double conf_level, horizon;
    int32_t event, seed, keep;
    Array<double> a, b;
    Array<int32_t> offsets;
    if (arity == 5 && is_atom(env, parts[0], "causal_effects") && get_number(env, parts[4], &conf_level)) {
      const bool none = is_atom(env, parts[3], "undefined");
      if (!none && !(a.read(env, parts[3]) && a.size == n)) {
        return invalid(env, "there must be one propensity score per row");
      }
      status = on_thread(env, flags, &message, [&] {
        return bart_wrapper_causal_effects(m, table.table, none ? nullptr : a.data, conf_level, threads, &out);
      });
    } else if (arity == 5 && is_atom(env, parts[0], "event_curves") &&
               (is_atom(env, parts[3], "nan") ? (horizon = std::numeric_limits<double>::quiet_NaN(), true) : get_number(env, parts[3], &horizon)) && get_number(env, parts[4], &conf_level)) {
      status = on_thread(env, flags, &message, [&] { return bart_wrapper_event_curves(m, table.table, horizon, conf_level, threads, &out); });
    } else if (arity == 7 && is_atom(env, parts[0], "hazard_ratio") && other.read(env, parts[3], parts[4]) && get_int(env, parts[5], &event) &&
               get_number(env, parts[6], &conf_level)) {
      if (!other.problem.empty()) {
        return invalid(env, other.problem);
      }
      status = on_thread(env, flags, &message, [&] { return bart_wrapper_hazard_ratio(m, table.table, other.table, event, conf_level, threads, &out); });
    } else if (arity == 7 && is_atom(env, parts[0], "recurrent") && offsets.read(env, parts[3]) && a.read(env, parts[4]) && b.read(env, parts[5]) &&
               get_number(env, parts[6], &conf_level) && offsets.size == n + 1 && b.size == n && offsets.data[0] == 0 &&
               offsets.data[n] == static_cast<int32_t>(a.size)) {
      for (std::size_t i = 0; i < n; i++) {
        if (offsets.data[i + 1] < offsets.data[i]) {
          return enif_make_badarg(env);
        }
      }
      status = on_thread(env, flags, &message, [&] {
        return bart_wrapper_recurrent(m, table.table, offsets.data, a.or_null(), b.data, conf_level, threads, &out);
      });
    } else if (arity == 6 && is_atom(env, parts[0], "count") && (is_atom(env, parts[3], "undefined") || (a.read(env, parts[3]) && a.size == n)) &&
               get_number(env, parts[4], &conf_level) && get_flag(env, parts[5], &keep)) {
      const bool none = is_atom(env, parts[3], "undefined");
      status = on_thread(env, flags, &message, [&] { return bart_wrapper_count(m, table.table, none ? nullptr : a.data, conf_level, keep, threads, &out); });
    } else if (arity == 6 && is_atom(env, parts[0], "hurdle") && get_number(env, parts[3], &conf_level) &&
               (is_atom(env, parts[4], "undefined") || get_int(env, parts[4], &seed)) && get_flag(env, parts[5], &keep)) {
      const bool fresh = is_atom(env, parts[4], "undefined");
      status = on_thread(env, flags, &message, [&] { return bart_wrapper_hurdle(m, table.table, conf_level, fresh ? nullptr : &seed, keep, threads, &out); });
    } else {
      return enif_make_badarg(env);
    }
    return status == BART_OK ? results_term(env, out) : error_of(env, status, message);
  });
}

// ---- multiclass classification (bartMachine 2.3.0)

const char* method_name(int32_t m) { return m == BART_MULTICLASS_SEQUENTIAL ? "sequential" : m == BART_MULTICLASS_PROBIT ? "probit" : m == BART_MULTICLASS_LOGIT ? "logit" : "probit_independent"; }

ERL_NIF_TERM nif_default_multiclass_options(ErlNifEnv* env, int, const ERL_NIF_TERM[]) {
  bart_multiclass_options m;
  bart_multiclass_options_default(&m, sizeof m);
  ERL_NIF_TERM map = enif_make_new_map(env);
  const auto put = [&](const char* name, ERL_NIF_TERM value) { enif_make_map_put(env, map, atom(env, name), value, &map); };
  const auto maybe = [&](double v) { return v == v ? enif_make_double(env, v) : atom(env, "undefined"); };
  put("method", atom(env, method_name(m.method)));
  put("class_order", atom(env, "undefined"));
  put("reference_class", atom(env, "undefined"));
  put("gamma_variance", enif_make_double(env, m.gamma_variance));
  put("phi_df", maybe(m.phi_df));
  put("phi_scale", maybe(m.phi_scale));
  put("num_mc", enif_make_int(env, m.num_mc));
  return map;
}

const bart_multiclass* multiclass_of(ErlNifEnv* env, ERL_NIF_TERM term) {
  void* object;
  return enif_get_resource(env, term, MULTICLASS, &object) ? static_cast<Multiclass*>(object)->model : nullptr;
}

ERL_NIF_TERM new_multiclass(ErlNifEnv* env, bart_multiclass* model) {
  Multiclass* resource = static_cast<Multiclass*>(enif_alloc_resource(MULTICLASS, sizeof(Multiclass)));
  if (resource == nullptr) {
    bart_multiclass_free(model);
    return error_of(env, BART_FAILED, "out of memory");
  }
  resource->model = model;
  const ERL_NIF_TERM term = enif_make_resource(env, resource);
  enif_release_resource(resource);
  return ok(env, term);
}

// fit_multiclass(What, Columns, NumRows, Codes, Labels, Options, MulticlassOptions, Progress, CallerFlag, UserFlag). What: fit (-> {ok, Model}),
// fit_messages and {cv_messages, CvOptions} (-> {ok, Text}), {fit_cv, CvOptions} (-> {ok, {{multiclass, Model}, Items, Text}}), {permutation_test, Columns, NumPermutations}
// (-> {ok, {Fit, PermutedFits, PValue}}). MulticlassOptions: method, class_order
// (undefined or the codes in a binary), reference_class (undefined or a code), gamma_variance, phi_df, phi_scale (undefined or numbers), num_mc.
ERL_NIF_TERM nif_fit_multiclass(ErlNifEnv* env, int, const ERL_NIF_TERM arguments[]) {
  return guarded(env, [&] {
    const ERL_NIF_TERM what = arguments[0];
    const ERL_NIF_TERM* argv = arguments + 1;
    Table table;
    Array<int32_t> codes, order;
    Options options;
    Progress progress;
    Flags flags;
    std::vector<std::string> labels;
    ERL_NIF_TERM list = argv[3], head;
    while (enif_get_list_cell(env, list, &head, &list)) {
      labels.emplace_back();
      if (!get_text(env, head, &labels.back())) {
        return enif_make_badarg(env);
      }
    }
    if (!table.read(env, argv[0], argv[1]) || !codes.read(env, argv[2]) || !progress.read(env, argv[6]) || !flags.read(env, argv[7], argv[8])) {
      return enif_make_badarg(env);
    }
    if (!table.problem.empty()) {
      return invalid(env, table.problem);
    }
    if (codes.size != static_cast<std::size_t>(table.num_rows) || !options.read(env, argv[4], table.num_columns)) {
      return enif_make_badarg(env);
    }
    for (std::size_t i = 0; i < codes.size; i++) {
      if (codes.data[i] < 0 || codes.data[i] >= static_cast<int32_t>(labels.size())) {
        return enif_make_badarg(env);
      }
    }
    bart_multiclass_options m;
    bart_multiclass_options_default(&m, sizeof m);
    ERL_NIF_TERM value;
    const ERL_NIF_TERM map = argv[5];
    const auto get = [&](const char* name) { return enif_get_map_value(env, map, atom(env, name), &value) != 0; };
    if (!get("method")) {
      return enif_make_badarg(env);
    }
    if (is_atom(env, value, "sequential")) {
      m.method = BART_MULTICLASS_SEQUENTIAL;
    } else if (is_atom(env, value, "probit_independent")) {
      m.method = BART_MULTICLASS_PROBIT_INDEPENDENT;
    } else if (is_atom(env, value, "probit")) {
      m.method = BART_MULTICLASS_PROBIT;
    } else if (is_atom(env, value, "logit")) {
      m.method = BART_MULTICLASS_LOGIT;
    } else {
      return invalid(env, "method must be probit_independent, probit, logit or sequential");
    }
    static const int32_t none = 0;
    if (!get("class_order")) {
      return enif_make_badarg(env);
    }
    if (!is_atom(env, value, "undefined")) {
      if (!order.read(env, value)) {
        return enif_make_badarg(env);
      }
      m.class_order = order.size == 0 ? &none : order.data;  // an empty order is one of the wrong length, not none
      m.num_class_order = static_cast<int32_t>(order.size);
    }
    if (!get("reference_class") || !(is_atom(env, value, "undefined") || get_int(env, value, &m.reference_class)) ||
        !(get("gamma_variance") && get_number(env, value, &m.gamma_variance)) ||
        !get("phi_df") || !(is_atom(env, value, "undefined") || get_number(env, value, &m.phi_df)) ||
        !get("phi_scale") || !(is_atom(env, value, "undefined") || get_number(env, value, &m.phi_scale)) ||
        !(get("num_mc") && get_int(env, value, &m.num_mc))) {
      return enif_make_badarg(env);
    }
    std::vector<const char*> pointers;
    for (const std::string& l : labels) {
      pointers.push_back(l.c_str());
    }
    if (is_atom(env, what, "fit_messages")) {
      return text_term(env, [&](char* buffer, std::size_t* size) {
        return bart_multiclass_fit_messages(static_cast<int32_t>(labels.size()), &m, buffer, size);
      });
    }
    const char* const* names = pointers.empty() ? nullptr : pointers.data();
    const int32_t num_classes = static_cast<int32_t>(pointers.size());
    bart_multiclass* model = nullptr;
    std::string message;
    bart_build* build = nullptr;
    if (is_atom(env, what, "fit") && progress.background) {
      const bart_status begun = on_thread(env, flags, &message, [&] {
        return bart_fit_multiclass_start(table.table, codes.data, names, num_classes, &options.o, &m, options.num_threads, &build);
      });
      return started(env, begun, build, message);
    }
    if (is_atom(env, what, "fit")) {
      const bart_status status = on_thread(env, flags, &message, [&] {
        return bart_fit_multiclass(table.table, codes.data, names, num_classes, &options.o, &m, options.num_threads, progress.function(), &progress, &model);
      });
      return status == BART_OK ? new_multiclass(env, model) : error_of(env, status, message);
    }
    const ERL_NIF_TERM* parts;
    int arity;
    CvOptions cv;
    if (!enif_get_tuple(env, what, &arity, &parts)) {
      return enif_make_badarg(env);
    }
    if (arity == 3 && is_atom(env, parts[0], "permutation_test")) {
      Array<int32_t> columns;
      int32_t permutations;
      if (!columns.read(env, parts[1]) || !get_int(env, parts[2], &permutations)) {
        return enif_make_badarg(env);
      }
      if (permutations < 1 || permutations > 100000000) {
        return invalid(env, "there must be at least one permutation");
      }
      double fit = 0, p_value = 0;
      std::vector<double> fits(permutations);
      const bart_status status = on_thread(env, flags, &message, [&] {
        return bart_multiclass_permutation_test(table.table, codes.data, names, num_classes, &options.o, &m, columns.or_null(),
                                                static_cast<int32_t>(columns.size), permutations, options.num_threads, progress.function(), &progress,
                                                &fit, fits.data(), &p_value);
      });
      return status == BART_OK
                 ? ok(env, enif_make_tuple3(env, binary_of(env, &fit, sizeof fit), binary_of(env, fits), binary_of(env, &p_value, sizeof p_value)))
                 : error_of(env, status, message);
    }
    if (arity != 2 || !cv.read(env, parts[1], table.num_rows)) {
      return enif_make_badarg(env);
    }
    if (is_atom(env, parts[0], "cv_messages")) {
      return text_term(env, [&](char* buffer, std::size_t* size) { return bart_multiclass_cv_messages(&options.o, &m, &cv.o, nullptr, buffer, size); });
    }
    if (!is_atom(env, parts[0], "fit_cv")) {
      return enif_make_badarg(env);
    }
    if (progress.background) {
      const bart_status begun = on_thread(env, flags, &message, [&] {
        return bart_fit_multiclass_cv_start(table.table, codes.data, names, num_classes, &options.o, &m, &cv.o, options.num_threads, &build);
      });
      return started(env, begun, build, message);
    }
    Results stats;
    const bart_status status = on_thread(env, flags, &message, [&] {
      return bart_fit_multiclass_cv(table.table, codes.data, names, num_classes, &options.o, &m, &cv.o, options.num_threads, progress.function(),
                                    &progress, &model, &stats.r);
    });
    if (status != BART_OK) {
      return error_of(env, status, message);
    }
    const ERL_NIF_TERM made = enif_make_tuple2(env, atom(env, "multiclass"), value_of(env, new_multiclass(env, model)));  // owns the model from here on
    std::string text;
    if (!read_text([&](char* buffer, std::size_t* size) { return bart_multiclass_cv_messages(&options.o, &m, &cv.o, stats.r, buffer, size); }, &text)) {
      return error_of(env, BART_INVALID, bart_last_error());
    }
    return ok(env, enif_make_tuple3(env, made, value_of(env, results_term(env, stats.take())), binary_of(env, text)));
  });
}

ERL_NIF_TERM nif_multiclass_serialize(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_multiclass* model = multiclass_of(env, argv[0]);
    if (model == nullptr) {
      return enif_make_badarg(env);
    }
    std::size_t size = 0;
    if (bart_multiclass_serialize(model, nullptr, &size) != BART_OK) {
      return error_of(env, BART_FAILED, bart_last_error());
    }
    std::vector<unsigned char> bytes(size);
    if (bart_multiclass_serialize(model, bytes.data(), &size) != BART_OK) {
      return error_of(env, BART_FAILED, bart_last_error());
    }
    return ok(env, binary_of(env, bytes.data(), size));
  });
}

ERL_NIF_TERM nif_multiclass_deserialize(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    ErlNifBinary bytes;
    if (!enif_inspect_binary(env, argv[0], &bytes)) {
      return enif_make_badarg(env);
    }
    bart_multiclass* model = nullptr;
    const bart_status status = bart_multiclass_deserialize(bytes.data, bytes.size, &model);
    return status == BART_OK ? new_multiclass(env, model) : error_of(env, status, bart_last_error());
  });
}

ERL_NIF_TERM nif_multiclass_info(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_multiclass* m = multiclass_of(env, argv[0]);
    if (m == nullptr) {
      return enif_make_badarg(env);
    }
    ERL_NIF_TERM map = enif_make_new_map(env);
    const auto put = [&](const char* name, ERL_NIF_TERM value) { enif_make_map_put(env, map, atom(env, name), value, &map); };
    const auto text = [&](const char* s) { return binary_of(env, std::string(s == nullptr ? "" : s)); };
    const int32_t k = bart_multiclass_num_classes(m);
    std::vector<ERL_NIF_TERM> classes, order_terms, features, columns;
    for (int32_t c = 0; c < k; c++) {
      classes.push_back(text(bart_multiclass_class_label(m, c)));
    }
    std::vector<int32_t> order(k > 0 ? k : 1);
    const int32_t n = bart_multiclass_class_order(m, order.data());
    for (int32_t i = 0; i < n && i < k; i++) {
      if (order[i] >= 0 && order[i] < k) {
        order_terms.push_back(classes[order[i]]);
      }
    }
    for (int32_t j = 0; j < bart_multiclass_num_features(m); j++) {
      features.push_back(text(bart_multiclass_feature_name(m, j)));
    }
    for (int32_t j = 0; j < bart_multiclass_num_columns(m); j++) {
      std::vector<ERL_NIF_TERM> levels;
      for (int32_t l = 0; l < bart_multiclass_column_num_levels(m, j); l++) {
        levels.push_back(text(bart_multiclass_column_level(m, j, l)));
      }
      columns.push_back(enif_make_tuple2(env, text(bart_multiclass_column_name(m, j)), enif_make_list_from_array(env, levels.data(), static_cast<unsigned>(levels.size()))));
    }
    const int32_t reference = bart_multiclass_reference_class(m);
    put("kind", atom(env, kind_name(bart_multiclass_kind(m))));
    put("method", atom(env, method_name(bart_multiclass_method(m))));
    put("classes", enif_make_list_from_array(env, classes.data(), static_cast<unsigned>(classes.size())));
    put("class_order", enif_make_list_from_array(env, order_terms.data(), static_cast<unsigned>(order_terms.size())));
    put("reference_class", reference >= 0 && reference < k ? classes[reference] : atom(env, "undefined"));
    put("num_samples", enif_make_int(env, bart_multiclass_num_samples(m)));
    put("num_trees", enif_make_int(env, bart_multiclass_num_trees(m)));
    put("features", enif_make_list_from_array(env, features.data(), static_cast<unsigned>(features.size())));
    put("columns", enif_make_list_from_array(env, columns.data(), static_cast<unsigned>(columns.size())));
    return map;
  });
}

// Convergence diagnostics: p has NumRows, Rows (an int32 binary, or undefined), RhatThreshold, GewekeFrac1, GewekeFrac2, GewekeZThreshold and
// MaxRowsShown; compute(num_rows, rows, rhat, frac1, frac2, z, out) and write(results, max_rows_shown, buffer, size) call the engine.
// -> {ok, {Items, Text}}
template <class Compute, class Write>
ERL_NIF_TERM diagnostics_term(ErlNifEnv* env, const Flags& flags, const ERL_NIF_TERM* p, Compute compute, Write write) {
  int32_t num_rows, shown;
  double rhat, frac1, frac2, z;
  Array<int32_t> rows;
  const bool has_rows = !is_atom(env, p[1], "undefined");
  if (!get_int(env, p[0], &num_rows) || (has_rows && !rows.read(env, p[1])) || !get_number(env, p[2], &rhat) || !get_number(env, p[3], &frac1) ||
      !get_number(env, p[4], &frac2) || !get_number(env, p[5], &z) || !get_int(env, p[6], &shown)) {
    return enif_make_badarg(env);
  }
  Results out;
  std::string message, text;
  const bart_status status = on_thread(env, flags, &message, [&] {
    return compute(has_rows ? static_cast<int32_t>(rows.size) : num_rows, has_rows ? rows.data : nullptr, rhat, frac1, frac2, z, &out.r);
  });
  if (status != BART_OK) {
    return error_of(env, status, message);
  }
  if (!read_text([&](char* buffer, std::size_t* size) { return write(out.r, shown, buffer, size); }, &text)) {
    return error_of(env, BART_INVALID, bart_last_error());
  }
  return ok(env, enif_make_tuple2(env, value_of(env, results_term(env, out.take())), binary_of(env, text)));
}

// multiclass_call(Model, What, Threads, CallerFlag, UserFlag). What: summary (-> {ok, Binary}), fit_results, covariances, {probabilities, Columns, NumRows} (-> {Mean, Draws}),
// {credible_intervals, Columns, NumRows, ConfLevel}, {partial_dependence, Columns, NumRows, Feature, Values} (values x draws x classes),
// {inclusion, CountTrees} (-> {ok, Items}), {convergence_diagnostics, Columns, NumRows, and the arguments of diagnostics_term()}
ERL_NIF_TERM nif_multiclass_call(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_multiclass* m = multiclass_of(env, argv[0]);
    int32_t threads;
    Flags flags;
    if (m == nullptr || !get_int(env, argv[2], &threads) || !flags.read(env, argv[3], argv[4])) {
      return enif_make_badarg(env);
    }
    const std::size_t k = bart_multiclass_num_classes(m), draws = bart_multiclass_num_samples(m);
    const ERL_NIF_TERM what = argv[1];
    if (is_atom(env, what, "summary")) {
      return text_term(env, [&](char* buffer, std::size_t* size) { return bart_multiclass_summary(m, buffer, size); });
    }
    if (is_atom(env, what, "fit_results")) {
      bart_results* out = nullptr;
      const bart_status status = bart_multiclass_fit_results(m, &out);
      return status == BART_OK ? results_term(env, out) : error_of(env, status, bart_last_error());
    }
    if (is_atom(env, what, "covariances")) {
      std::vector<double> out(k > 0 ? (k - 1) * (k - 1) * draws : 0);
      const bart_status status = bart_multiclass_covariances(m, out.data());
      return status == BART_OK ? ok(env, binary_of(env, out)) : error_of(env, status, bart_last_error());
    }
    const ERL_NIF_TERM* parts;
    int arity;
    Table table;
    if (!enif_get_tuple(env, what, &arity, &parts)) {
      return enif_make_badarg(env);
    }
    int32_t count_trees;
    if (arity == 2 && is_atom(env, parts[0], "inclusion") && get_flag(env, parts[1], &count_trees)) {
      bart_results* out = nullptr;
      const bart_status status = bart_multiclass_inclusion(m, count_trees, &out);
      return status == BART_OK ? results_term(env, out) : error_of(env, status, bart_last_error());
    }
    if (arity < 3 || !table.read(env, parts[1], parts[2])) {
      return enif_make_badarg(env);
    }
    if (!table.problem.empty()) {
      return invalid(env, table.problem);
    }
    const std::size_t n = table.num_rows;
    std::string message;
    double conf_level;
    int32_t feature;
    Array<double> values;
    if (arity == 5 && is_atom(env, parts[0], "partial_dependence") && get_int(env, parts[3], &feature) && values.read(env, parts[4])) {
      std::vector<double> out(values.size * draws * k);
      const bart_status status = on_thread(env, flags, &message, [&] {
        return bart_multiclass_partial_dependence(m, table.table, feature, values.or_null(), static_cast<int32_t>(values.size), threads, out.data());
      });
      return status == BART_OK ? ok(env, binary_of(env, out)) : error_of(env, status, message);
    }
    if (arity == 3 && is_atom(env, parts[0], "probabilities")) {
      std::vector<double> mean(n * k), all(n * draws * k);
      const bart_status status = on_thread(env, flags, &message, [&] { return bart_multiclass_probabilities(m, table.table, threads, mean.data(), all.data()); });
      return status == BART_OK ? ok(env, enif_make_tuple2(env, binary_of(env, mean), binary_of(env, all))) : error_of(env, status, message);
    }
    if (arity == 4 && is_atom(env, parts[0], "credible_intervals") && get_number(env, parts[3], &conf_level)) {
      std::vector<double> out(n * 2 * k);
      const bart_status status = on_thread(env, flags, &message, [&] { return bart_multiclass_credible_intervals(m, table.table, conf_level, threads, out.data()); });
      return status == BART_OK ? ok(env, binary_of(env, out)) : error_of(env, status, message);
    }
    if (arity == 10 && is_atom(env, parts[0], "convergence_diagnostics")) {
      return diagnostics_term(env, flags, parts + 3,
          [&](int32_t num_rows, const int32_t* rows, double rhat, double frac1, double frac2, double z, bart_results** out) {
            return bart_multiclass_convergence_diagnostics(m, table.table, num_rows, rows, rhat, frac1, frac2, z, threads, out);
          },
          [&](const bart_results* r, int32_t shown, char* buffer, std::size_t* size) { return bart_multiclass_convergence_text(m, r, shown, buffer, size); });
    }
    return enif_make_badarg(env);
  });
}

// multiclass_errors(Codes, Probabilities, NumClasses)
ERL_NIF_TERM nif_multiclass_errors(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    Array<int32_t> codes;
    Array<double> prob;
    int32_t k;
    if (!codes.read(env, argv[0]) || !prob.read(env, argv[1]) || !get_int(env, argv[2], &k) || k < 1 || prob.size != codes.size * static_cast<std::size_t>(k)) {
      return enif_make_badarg(env);
    }
    bart_results* out = nullptr;
    const bart_status status = bart_multiclass_errors(codes.or_null(), prob.or_null(), static_cast<int32_t>(codes.size), k, &out);
    return status == BART_OK ? results_term(env, out) : error_of(env, status, bart_last_error());
  });
}

// reduce(Binary of n x m doubles, column-major, N, M, OfRows, Mean, SkipNaN): bart_reduce()
ERL_NIF_TERM nif_reduce(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    Array<double> x;
    int32_t n, m, of_rows, mean, skip_nan;
    if (!x.read(env, argv[0]) || !get_int(env, argv[1], &n) || !get_int(env, argv[2], &m) || !get_flag(env, argv[3], &of_rows) ||
        !get_flag(env, argv[4], &mean) || !get_flag(env, argv[5], &skip_nan) || n < 0 || m < 0 ||
        x.size != static_cast<std::size_t>(n) * static_cast<std::size_t>(m)) {
      return enif_make_badarg(env);
    }
    std::vector<double> out(of_rows != 0 ? n : m);
    const bart_status status = bart_reduce(x.or_null(), n, m, of_rows, mean, skip_nan, out.data());
    return status == BART_OK ? ok(env, binary_of(env, out)) : error_of(env, status, bart_last_error());
  });
}

// errors(Y, Prediction, Rule): Rule undefined for bart_regression_errors -> {ok, {L1, L2, Rmse, PseudoRsq}}; a number for
// bart_classification_errors -> {ok, {[A, B, C, D], Misclassified, Brier, LogLoss}}; {quantile, Quantile} for bart_quantile_errors -> {ok, [CheckLoss, PseudoR1, ShareBelow]}
ERL_NIF_TERM nif_errors(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    Array<double> y, p;
    if (!y.read(env, argv[0]) || !p.read(env, argv[1]) || y.size != p.size || y.size > 2147483647u) {
      return enif_make_badarg(env);
    }
    const int32_t n = static_cast<int32_t>(y.size);
    double rule;
    if (is_atom(env, argv[2], "undefined")) {
      double out[4];
      const bart_status status = bart_regression_errors(y.or_null(), p.or_null(), n, out);
      if (status != BART_OK) {
        return error_of(env, status, bart_last_error());
      }
      return ok(env, enif_make_tuple4(env, enif_make_double(env, out[0]), enif_make_double(env, out[1]), enif_make_double(env, out[2]),
                                      enif_make_double(env, out[3])));
    }
    const ERL_NIF_TERM* pair;
    int arity;
    if (enif_get_tuple(env, argv[2], &arity, &pair) && arity == 2 && is_atom(env, pair[0], "quantile") && get_number(env, pair[1], &rule)) {
      double out[3];
      const bart_status status = bart_quantile_errors(y.or_null(), p.or_null(), n, rule, out);
      if (status != BART_OK) {
        return error_of(env, status, bart_last_error());
      }
      // NaN: the response is constant
      return ok(env, enif_make_list3(env, enif_make_double(env, out[0]), out[1] == out[1] ? enif_make_double(env, out[1]) : atom(env, "nan"), enif_make_double(env, out[2])));
    }
    if (!get_number(env, argv[2], &rule)) {
      return enif_make_badarg(env);
    }
    int32_t counts[4];
    double out[3];
    const bart_status status = bart_classification_errors(y.or_null(), p.or_null(), n, rule, counts, out);
    if (status != BART_OK) {
      return error_of(env, status, bart_last_error());
    }
    ERL_NIF_TERM c[4];
    for (int i = 0; i < 4; i++) {
      c[i] = enif_make_int(env, counts[i]);
    }
    return ok(env, enif_make_tuple4(env, enif_make_list_from_array(env, c, 4), enif_make_double(env, out[0]), enif_make_double(env, out[1]),
                                    enif_make_double(env, out[2])));
  });
}

// The table {Columns, NumRows} of a term, or none for undefined. false: a wrong term.
bool optional_table(ErlNifEnv* env, ERL_NIF_TERM term, Table* table, bool* given) {
  *given = !is_atom(env, term, "undefined");
  if (!*given) {
    return true;
  }
  const ERL_NIF_TERM* parts;
  int arity;
  return enif_get_tuple(env, term, &arity, &parts) && arity == 2 && table->read(env, parts[0], parts[1]);
}

// model_call(Model, What, Threads, CallerFlag, UserFlag), the functions of 2.3.0 on a model. Tables are {Columns, NumRows}, or undefined for none.
// What: {convergence_diagnostics, Training, NumRows, Rows, RhatThreshold, GewekeFrac1, GewekeFrac2, GewekeZThreshold, MaxRowsShown} (Rows: int32
// binary, or undefined; -> {ok, {Items, Text}}), {leaves, Table} (-> {ok, Int32s}), {same_leaf, Training, New} (-> {ok, Bytes}),
// {projection_weights, Training, New[, Y]} (-> {ok, Doubles}; with the response Y of the training data R's regression_kludge), {node_table, Training, Sample} (from 0; -> {ok, Items})
ERL_NIF_TERM nif_model_call(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_model* m = model_of(env, argv[0]);
    int32_t threads;
    Flags flags;
    const ERL_NIF_TERM* parts;
    int arity;
    if (m == nullptr || !get_int(env, argv[2], &threads) || !flags.read(env, argv[3], argv[4]) || !enif_get_tuple(env, argv[1], &arity, &parts) ||
        arity < 2) {
      return enif_make_badarg(env);
    }
    const auto is = [&](const char* name, int size) { return arity == size && is_atom(env, parts[0], name); };
    Table first, second;
    bool has_first = false, has_second = false;
    if (!optional_table(env, parts[1], &first, &has_first)) {
      return enif_make_badarg(env);
    }
    if (((arity == 3 && !is("node_table", 3)) || is("projection_weights", 4)) && !optional_table(env, parts[2], &second, &has_second)) {
      return enif_make_badarg(env);
    }
    for (const Table* t : {&first, &second}) {
      if (!t->problem.empty()) {
        return invalid(env, t->problem);
      }
    }
    const bart_table* a = has_first ? first.table : nullptr;
    const bart_table* b = has_second ? second.table : nullptr;
    const std::size_t g = static_cast<std::size_t>(bart_num_samples(m)), trees = static_cast<std::size_t>(bart_num_trees(m));
    std::string message;
    bart_status status;
    if (is("convergence_diagnostics", 9)) {
      return diagnostics_term(env, flags, parts + 2,
          [&](int32_t num_rows, const int32_t* rows, double rhat, double frac1, double frac2, double z, bart_results** out) {
            return bart_convergence_diagnostics(m, a, num_rows, rows, rhat, frac1, frac2, z, threads, out);
          },
          [](const bart_results* r, int32_t shown, char* buffer, std::size_t* size) { return bart_convergence_text(r, shown, buffer, size); });
    }
    if (is("leaves", 2) && has_first) {
      std::vector<int32_t> out(static_cast<std::size_t>(first.num_rows) * g * trees);
      status = on_thread(env, flags, &message, [&] { return bart_leaves(m, a, out.data()); });
      return status == BART_OK ? ok(env, binary_of(env, out)) : error_of(env, status, message);
    }
    if ((is("same_leaf", 3) || is("projection_weights", 3) || is("projection_weights", 4)) && has_first) {
      const std::size_t n = first.num_rows, n_star = has_second ? second.num_rows : n;
      if (is("same_leaf", 3)) {
        std::vector<uint8_t> out(n_star * g * trees * n);
        status = on_thread(env, flags, &message, [&] { return bart_same_leaf(m, a, b, out.data()); });
        return status == BART_OK ? ok(env, binary_of(env, out)) : error_of(env, status, message);
      }
      std::vector<double> out(n_star * n);
      Array<double> y;
      if (arity == 4 && !(y.read(env, parts[3]) && y.size == n)) {
        return invalid(env, "y must have a number per row of the training data");
      }
      status = on_thread(env, flags, &message, [&] {
        return arity == 4 ? bart_scaled_projection_weights(m, a, y.data, b, threads, out.data()) : bart_projection_weights(m, a, b, threads, out.data());
      });
      return status == BART_OK ? ok(env, binary_of(env, out)) : error_of(env, status, message);
    }
    int32_t sample;
    if (is("node_table", 3) && get_int(env, parts[2], &sample)) {
      bart_results* out = nullptr;
      status = on_thread(env, flags, &message, [&] { return bart_node_table(m, a, sample, &out); });
      return status == BART_OK ? results_term(env, out) : error_of(env, status, message);
    }
    return enif_make_badarg(env);
  });
}

// (model, message or a folder, caller's flag, user's flag): the line that R prints before it draws the trees of every sample, {ok, Text}, or the drawing of
// them to files in that folder, ok
ERL_NIF_TERM nif_tree_illustrations(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_model* m = model_of(env, argv[0]);
    Flags flags;
    if (m == nullptr || !flags.read(env, argv[2], argv[3])) {
      return enif_make_badarg(env);
    }
    if (is_atom(env, argv[1], "message")) {
      return text_term(env, [&](char* buffer, std::size_t* size) { return bart_tree_illustrations_message(m, buffer, size); });
    }
    std::string folder, message;
    if (!get_text(env, argv[1], &folder)) {
      return enif_make_badarg(env);
    }
    const bart_status status = on_thread(env, flags, &message, [&] { return bart_print_tree_illustrations(m, folder.c_str(), nullptr, nullptr); });
    return status == BART_OK ? atom(env, "ok") : error_of(env, status, message);
  });
}

// ---- the models with additions to the sampler, and Bayesian causal forests (bartMachine 2.3.0)

const bart_extended* extended_of(ErlNifEnv* env, ERL_NIF_TERM term) {
  void* object;
  return enif_get_resource(env, term, EXTENDED, &object) ? static_cast<Extended*>(object)->model : nullptr;
}
const bart_bcf* bcf_of(ErlNifEnv* env, ERL_NIF_TERM term) {
  void* object;
  return enif_get_resource(env, term, BCF, &object) ? static_cast<Bcf*>(object)->model : nullptr;
}

// {ok, Resource} with a resource R of the type that owns the model from here on
template <class R, class M>
ERL_NIF_TERM new_resource(ErlNifEnv* env, ErlNifResourceType* type, M* model, void (*free)(M*)) {
  R* resource = static_cast<R*>(enif_alloc_resource(type, sizeof(R)));
  if (resource == nullptr) {
    free(model);
    return error_of(env, BART_FAILED, "out of memory");
  }
  resource->model = model;
  const ERL_NIF_TERM term = enif_make_resource(env, resource);
  enif_release_resource(resource);
  return ok(env, term);
}

// {ok, Binary} of what write(buffer, size) gives
template <class F>
ERL_NIF_TERM bytes_term(ErlNifEnv* env, F write) {
  std::size_t size = 0;
  if (write(nullptr, &size) != BART_OK) {
    return error_of(env, BART_FAILED, bart_last_error());
  }
  std::vector<unsigned char> bytes(size);
  if (write(bytes.data(), &size) != BART_OK) {
    return error_of(env, BART_FAILED, bart_last_error());
  }
  return ok(env, binary_of(env, bytes.data(), size));
}

ERL_NIF_TERM text_or_empty(ErlNifEnv* env, const char* s) { return binary_of(env, std::string(s == nullptr ? "" : s)); }

// A list of count texts, text(i) each
template <class F>
ERL_NIF_TERM texts_term(ErlNifEnv* env, int32_t count, F text) {
  std::vector<ERL_NIF_TERM> terms;
  for (int32_t i = 0; i < count; i++) {
    terms.push_back(text_or_empty(env, text(i)));
  }
  return enif_make_list_from_array(env, terms.data(), static_cast<unsigned>(terms.size()));
}

bool get_texts(ErlNifEnv* env, ERL_NIF_TERM list, std::vector<std::string>* texts, std::vector<const char*>* pointers) {
  ERL_NIF_TERM head;
  while (enif_get_list_cell(env, list, &head, &list)) {
    texts->emplace_back();
    if (!get_text(env, head, &texts->back())) {
      return false;
    }
  }
  for (const std::string& t : *texts) {
    pointers->push_back(t.c_str());
  }
  return enif_is_empty_list(env, list) != 0;
}

// What nif_fit_extended does with many ordinal models: study is feature_names, {cross_validate, NumPoints, K, Alpha, NumTrees, {Fold, NumFolds}, Loss}, {cv_messages, Cv},
// {fit_cv, Cv}, {permutation_test, Columns, NumPermutations, StopAfter}, {replicate_inclusion, Models, ByTrees}, {replicate_interactions, Models},
// {select_variables, NumReplicates, NumPermutations, NumTrees, Alpha} or {select_variables_cv, {Fold, NumFolds}, NumReplicates, NumPermutations, NumTrees, Alpha,
// NumTreesFinal}, with results as those of study
ERL_NIF_TERM ordinal_study(ErlNifEnv* env, ERL_NIF_TERM study, const Table& table, const int32_t* level, const std::vector<const char*>& labels, const Options& options,
                           const bart_extended_options* e, Progress& progress, const Flags& flags) {
  const bart_table* t = table.table;
  const bart_options* o = &options.o;
  const char* const* names = labels.empty() ? nullptr : labels.data();
  const int32_t k = static_cast<int32_t>(labels.size()), threads = options.num_threads;
  const std::size_t n = table.num_rows;
  if (is_atom(env, study, "feature_names")) {
    std::size_t size = 0;
    if (bart_ordinal_feature_names_of(t, o, e, nullptr, &size) != BART_OK) {
      return error_of(env, BART_INVALID, bart_last_error());
    }
    std::vector<char> features(size + 1);
    const bart_status status = bart_ordinal_feature_names_of(t, o, e, features.data(), &size);
    return status == BART_OK ? ok(env, binary_of(env, features.data(), size)) : error_of(env, status, bart_last_error());
  }
  const ERL_NIF_TERM* parts;
  int arity;
  if (!enif_get_tuple(env, study, &arity, &parts)) {
    return enif_make_badarg(env);
  }
  const auto is = [&](const char* name, int size) { return arity == size && is_atom(env, parts[0], name); };
  Array<int32_t> fold;
  int32_t num_folds = 0;
  const auto read_folds = [&](ERL_NIF_TERM term) {
    const ERL_NIF_TERM* folds;
    int two;
    return enif_get_tuple(env, term, &two, &folds) && two == 2 && fold.read(env, folds[0]) && get_int(env, folds[1], &num_folds) && (fold.size == 0 || fold.size == n);
  };
  std::string message;
  Results out;
  const auto results = [&](auto call) {
    const bart_status status = on_thread(env, flags, &message, call);
    return status == BART_OK ? results_term(env, out.take()) : error_of(env, status, message);
  };
  if (is("cross_validate", 7)) {
    Array<double> ks, alpha;
    Array<int32_t> trees;
    int32_t points, loss;
    if (!get_int(env, parts[1], &points) || points < 1 || points > 1000000 || !ks.read(env, parts[2]) || !alpha.read(env, parts[3]) || !trees.read(env, parts[4]) ||
        !read_folds(parts[5]) || !get_int(env, parts[6], &loss)) {
      return enif_make_badarg(env);
    }
    for (std::size_t size : {ks.size, alpha.size, trees.size}) {
      if (size != 0 && size != static_cast<std::size_t>(points)) {
        return enif_make_badarg(env);
      }
    }
    const bart_grid grid = {points, ks.or_null(), nullptr, nullptr, alpha.or_null(), trees.or_null()};
    return results([&] {
      return bart_ordinal_k_fold_cv(t, level, names, k, o, e, &grid, fold.or_null(), num_folds, loss, threads, progress.function(), &progress, &out.r);
    });
  }
  if (is("cv_messages", 2) || is("fit_cv", 2)) {
    CvOptions cv;
    if (!cv.read(env, parts[1], table.num_rows)) {
      return enif_make_badarg(env);
    }
    if (is("cv_messages", 2)) {
      return text_term(env, [&](char* buffer, std::size_t* size) { return bart_ordinal_cv_messages(o, e, &cv.o, nullptr, buffer, size); });
    }
    if (progress.background) {
      bart_build* build = nullptr;
      const bart_status begun = on_thread(env, flags, &message, [&] { return bart_fit_ordinal_cv_start(t, level, names, k, o, e, &cv.o, threads, &build); });
      return started(env, begun, build, message);
    }
    bart_extended* model = nullptr;
    const bart_status status = on_thread(env, flags, &message, [&] {
      return bart_fit_ordinal_cv(t, level, names, k, o, e, &cv.o, threads, progress.function(), &progress, &model, &out.r);
    });
    if (status != BART_OK) {
      return error_of(env, status, message);
    }
    const ERL_NIF_TERM made =
        enif_make_tuple2(env, atom(env, "extended"), value_of(env, new_resource<Extended>(env, EXTENDED, model, bart_extended_free)));  // owns the model from here on
    std::string text;
    if (!read_text([&](char* buffer, std::size_t* size) { return bart_ordinal_cv_messages(o, e, &cv.o, out.r, buffer, size); }, &text)) {
      return error_of(env, BART_INVALID, bart_last_error());
    }
    return ok(env, enif_make_tuple3(env, made, value_of(env, results_term(env, out.take())), binary_of(env, text)));
  }
  if (is("permutation_test", 4)) {
    Array<int32_t> columns;
    int32_t permutations, stop_after, done = 0;
    if (!columns.read(env, parts[1]) || !get_int(env, parts[2], &permutations) || permutations < 1 || !get_int(env, parts[3], &stop_after)) {
      return enif_make_badarg(env);
    }
    double fit = 0, p_value = 0;
    std::vector<double> fits(permutations);
    const bart_status status = on_thread(env, flags, &message, [&] {
      return bart_ordinal_permutation_test(t, level, names, k, o, e, columns.or_null(), static_cast<int32_t>(columns.size), permutations, stop_after, threads,
                                           progress.function(), &progress, &fit, fits.data(), &done, &p_value);
    });
    if (status != BART_OK) {
      return error_of(env, status, message);
    }
    fits.resize(done < 0 ? 0 : done);
    return ok(env, enif_make_tuple3(env, binary_of(env, &fit, sizeof fit), binary_of(env, fits), binary_of(env, &p_value, sizeof p_value)));
  }
  int32_t models, by_trees, permutations, trees, trees_final;
  double alpha;
  if (is("replicate_inclusion", 3) && get_int(env, parts[1], &models) && get_flag(env, parts[2], &by_trees)) {
    return results([&] {
      return bart_ordinal_replicate_inclusion(t, level, names, k, o, e, models, by_trees, threads, progress.function(), &progress, &out.r);
    });
  }
  if (is("replicate_interactions", 2) && get_int(env, parts[1], &models)) {
    return results([&] { return bart_ordinal_replicate_interactions(t, level, names, k, o, e, models, threads, progress.function(), &progress, &out.r); });
  }
  if (is("select_variables", 5) && get_int(env, parts[1], &models) && get_int(env, parts[2], &permutations) && get_int(env, parts[3], &trees) &&
      get_number(env, parts[4], &alpha)) {
    return results([&] {
      return bart_ordinal_select_variables(t, level, names, k, o, e, models, permutations, trees, alpha, threads, progress.function(), &progress, &out.r);
    });
  }
  if (is("select_variables_cv", 7) && read_folds(parts[1]) && get_int(env, parts[2], &models) && get_int(env, parts[3], &permutations) &&
      get_int(env, parts[4], &trees) && get_number(env, parts[5], &alpha) && get_int(env, parts[6], &trees_final)) {
    return results([&] {
      return bart_ordinal_select_variables_cv(t, level, names, k, o, e, fold.or_null(), num_folds, models, permutations, trees, alpha, trees_final, threads,
                                              progress.function(), &progress, &out.r);
    });
  }
  return enif_make_badarg(env);
}

// fit_extended(What, Columns, NumRows, Y, Options, ExtendedOptions, Progress, CallerFlag, UserFlag). What: extended (Y: doubles) or ordinal (Y: int32
// levels from 0), or {fit_messages, extended | ordinal, TargetLevel, IntegerResponse} -> {ok, Text}, what R prints before it fits,
// or {ordinal, Study}: see ordinal_study(). ExtendedOptions: a map with linear_covariates (names), random_intercepts (a name), y_upper (doubles), heteroskedastic,
// num_variance_trees, variance_prior_sd, ordinal_link, labels and prob_rule; what it does not have keeps the engine's default.
ERL_NIF_TERM nif_fit_extended(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    Table table;
    Options options;
    Progress progress;
    Flags flags;
    if (!table.read(env, argv[1], argv[2]) || !progress.read(env, argv[6]) || !flags.read(env, argv[7], argv[8])) {
      return enif_make_badarg(env);
    }
    if (!table.problem.empty()) {
      return invalid(env, table.problem);
    }
    if (!options.read(env, argv[4], table.num_columns) || !enif_is_map(env, argv[5])) {
      return enif_make_badarg(env);
    }
    const std::size_t n = table.num_rows;
    bart_extended_options e;
    bart_extended_options_default(&e, sizeof e);
    std::vector<std::string> linear, labels;
    std::vector<const char*> linear_names, label_names;
    std::string group;
    Array<double> upper;
    ERL_NIF_TERM value;
    const auto given = [&](const char* name) { return enif_get_map_value(env, argv[5], atom(env, name), &value) != 0; };
    if ((given("linear_covariates") && !get_texts(env, value, &linear, &linear_names)) || (given("labels") && !get_texts(env, value, &labels, &label_names)) ||
        (given("heteroskedastic") && !get_flag(env, value, &e.heteroskedastic)) ||
        (given("num_variance_trees") && !get_int(env, value, &e.num_variance_trees)) || (given("ordinal_link") && !get_int(env, value, &e.ordinal_link)) ||
        (given("prob_rule") && !get_number(env, value, &e.prob_rule)) || (given("variance_prior_sd") && !get_number(env, value, &e.variance_prior_sd))) {
      return enif_make_badarg(env);
    }
    if (given("random_intercepts")) {
      if (!get_text(env, value, &group)) {
        return enif_make_badarg(env);
      }
      e.random_intercepts = group.c_str();
    }
    if (given("y_upper")) {
      if (!upper.read(env, value) || upper.size != n) {
        return enif_make_badarg(env);
      }
      e.y_upper = upper.data;
    }
    e.linear_covariates = linear_names.empty() ? nullptr : linear_names.data();
    e.num_linear_covariates = static_cast<int32_t>(linear_names.size());
    const char* const* names = label_names.empty() ? nullptr : label_names.data();
    const ERL_NIF_TERM* parts;
    int arity;
    if (enif_get_tuple(env, argv[0], &arity, &parts) && arity == 2 && is_atom(env, parts[0], "ordinal")) {
      Array<int32_t> level;
      if (!level.read(env, argv[3]) || level.size != n) {
        return enif_make_badarg(env);
      }
      return ordinal_study(env, parts[1], table, level.data, label_names, options, &e, progress, flags);
    }
    if (enif_get_tuple(env, argv[0], &arity, &parts)) {
      std::string target;
      int32_t whole;
      if (arity != 4 || !is_atom(env, parts[0], "fit_messages") || !get_text(env, parts[2], &target) || !get_flag(env, parts[3], &whole)) {
        return enif_make_badarg(env);
      }
      const int32_t ordinal = is_atom(env, parts[1], "ordinal") ? 1 : 0;
      return text_term(env, [&](char* buffer, std::size_t* size) {
        return bart_extended_fit_messages(table.table, &options.o, &e, ordinal, target.c_str(), whole, buffer, size);
      });
    }
    bart_extended* model = nullptr;
    bart_build* build = nullptr;
    std::string message;
    bart_status status;
    Array<double> y;
    Array<int32_t> level;
    if (is_atom(env, argv[0], "extended") && y.read(env, argv[3]) && y.size == n && (names == nullptr || label_names.size() == 2)) {
      status = on_thread(env, flags, &message, [&] {
        return progress.background ? bart_fit_extended_start(table.table, y.data, names, &options.o, &e, options.num_threads, &build)
                                   : bart_fit_extended(table.table, y.data, names, &options.o, &e, options.num_threads, progress.function(), &progress, &model);
      });
    } else if (is_atom(env, argv[0], "ordinal") && level.read(env, argv[3]) && level.size == n) {
      status = on_thread(env, flags, &message, [&] {
        const int32_t num_labels = static_cast<int32_t>(label_names.size());
        return progress.background ? bart_fit_ordinal_start(table.table, level.data, names, num_labels, &options.o, &e, options.num_threads, &build)
                                   : bart_fit_ordinal(table.table, level.data, names, num_labels, &options.o, &e, options.num_threads, progress.function(),
                                                      &progress, &model);
      });
    } else {
      return enif_make_badarg(env);
    }
    if (progress.background) {
      return started(env, status, build, message);
    }
    return status == BART_OK ? new_resource<Extended>(env, EXTENDED, model, bart_extended_free) : error_of(env, status, message);
  });
}

// What results have, as a list: {Name, Dims, Binary of the numbers, column-major} for numbers and {Name, [Text]} for texts
ERL_NIF_TERM items_term(ErlNifEnv* env, const bart_results* r) {
  std::vector<ERL_NIF_TERM> items;
  for (int32_t i = 0; i < bart_results_count(r); i++) {
    const ERL_NIF_TERM name = binary_of(env, std::string(bart_results_name(r, i)));
    const int64_t num_texts = bart_results_num_texts(r, i);
    if (num_texts > 0) {
      std::vector<ERL_NIF_TERM> texts;
      for (int64_t j = 0; j < num_texts; j++) {
        texts.push_back(text_or_empty(env, bart_results_text(r, i, j)));
      }
      items.push_back(enif_make_tuple2(env, name, enif_make_list_from_array(env, texts.data(), static_cast<unsigned>(texts.size()))));
      continue;
    }
    std::vector<ERL_NIF_TERM> dims;
    for (int32_t d = 0; d < bart_results_num_dims(r, i); d++) {
      dims.push_back(enif_make_int64(env, bart_results_dim(r, i, d)));
    }
    items.push_back(enif_make_tuple3(env, name, enif_make_list_from_array(env, dims.data(), static_cast<unsigned>(dims.size())),
                                     binary_of(env, bart_results_values(r, i), static_cast<std::size_t>(bart_results_length(r, i)) * sizeof(double))));
  }
  return enif_make_list_from_array(env, items.data(), static_cast<unsigned>(items.size()));
}

// build_call(Build, What). What: progress -> {ok, [{Name, Dims, Numbers} | {Name, [Text]}]}, without the convergence; stop -> {ok, Binary}, what R prints;
// model -> {ok, {model | extended | multiclass | wrapper | bcf, Ref}}, once it is done; stats -> {ok, Items} of a cross-validation. None of them waits or takes long.
ERL_NIF_TERM nif_build_call(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    void* object;
    if (!enif_get_resource(env, argv[0], BUILD, &object)) {
      return enif_make_badarg(env);
    }
    bart_build* build = static_cast<Build*>(object)->model;
    const auto error = [&](bart_status status) { return error_of(env, status, bart_last_error()); };
    if (is_atom(env, argv[1], "progress")) {
      Results now;
      const bart_status status = bart_build_progress(build, &now.r);
      return status == BART_OK ? ok(env, items_term(env, now.r)) : error(status);
    } else if (is_atom(env, argv[1], "stop")) {
      int32_t was_running = 0;
      const bart_status status = bart_build_stop(build, &was_running);
      return status == BART_OK ? ok(env, binary_of(env, std::string(bart_build_stop_text(was_running)))) : error(status);
    } else if (is_atom(env, argv[1], "stats")) {
      Results stats;
      const bart_status status = bart_build_stats(build, &stats.r);
      return status == BART_OK ? results_term(env, stats.take()) : error(status);
    } else if (!is_atom(env, argv[1], "model")) {
      return enif_make_badarg(env);
    }
    const auto made = [&](const char* kind, ERL_NIF_TERM result) {
      const ERL_NIF_TERM* parts;
      int arity;
      const bool worked = enif_get_tuple(env, result, &arity, &parts) && is_atom(env, parts[0], "ok");
      return worked ? ok(env, enif_make_tuple2(env, atom(env, kind), parts[1])) : result;
    };
    const int32_t kind = bart_build_kind(build);
    if (kind == BART_OF_EXTENDED) {
      bart_extended* model = nullptr;
      const bart_status status = bart_build_extended(build, &model);
      return status == BART_OK ? made("extended", new_resource<Extended>(env, EXTENDED, model, bart_extended_free)) : error(status);
    } else if (kind == BART_OF_MULTICLASS) {
      bart_multiclass* model = nullptr;
      const bart_status status = bart_build_multiclass(build, &model);
      return status == BART_OK ? made("multiclass", new_multiclass(env, model)) : error(status);
    } else if (kind == BART_OF_WRAPPER) {
      bart_wrapper* model = nullptr;
      const bart_status status = bart_build_wrapper(build, &model);
      return status == BART_OK ? made("wrapper", new_wrapper(env, model)) : error(status);
    } else if (kind == BART_OF_BCF) {
      bart_bcf* model = nullptr;
      const bart_status status = bart_build_bcf(build, &model);
      return status == BART_OK ? made("bcf", new_resource<Bcf>(env, BCF, model, bart_bcf_free)) : error(status);
    }
    // without a kind there is no model, and this function has the error
    bart_model* model = nullptr;
    const bart_status status = bart_build_model(build, &model);
    return status == BART_OK ? made("model", new_model(env, model)) : error(status);
  });
}

// build_progress(Build, Convergence, Whole, CallerFlag) -> {ok, {Items, Text}}: the items of build_call(Build, progress), with Convergence also the convergence so far, and what R
// prints of them. The convergence can take a second or two, so it runs on a dirty scheduler, which keeps the build meanwhile.
ERL_NIF_TERM nif_build_progress(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    void* object;
    int32_t convergence, whole;
    Flags flags;
    if (!enif_get_resource(env, argv[0], BUILD, &object) || !get_flag(env, argv[1], &convergence) || !get_flag(env, argv[2], &whole) ||
        !flags.read(env, argv[3], atom(env, "undefined"))) {
      return enif_make_badarg(env);
    }
    const bart_build* build = static_cast<Build*>(object)->model;
    Results now;
    std::string message, text;
    const bart_status status =
        on_thread(env, flags, &message, [&] { return convergence != 0 ? bart_build_progress_convergence(build, &now.r) : bart_build_progress(build, &now.r); });
    if (status != BART_OK) {
      return error_of(env, status, message);
    }
    if (!read_text([&](char* buffer, std::size_t* size) { return bart_build_text(now.r, whole, buffer, size); }, &text)) {
      return error_of(env, BART_FAILED, bart_last_error());
    }
    return ok(env, enif_make_tuple2(env, items_term(env, now.r), binary_of(env, text)));
  });
}

// build_look(Build, CallerFlag) -> {ok, {Items, Text, Figure}}: as build_progress() with the convergence, and the draws so far with R's plot of them; Figure is undefined if no
// chain has begun
ERL_NIF_TERM nif_build_look(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    void* object;
    Flags flags;
    if (!enif_get_resource(env, argv[0], BUILD, &object) || !flags.read(env, argv[1], atom(env, "undefined"))) {
      return enif_make_badarg(env);
    }
    const bart_build* build = static_cast<Build*>(object)->model;
    Results now;
    std::string message, text;
    const bart_status status = on_thread(env, flags, &message, [&] { return bart_build_progress_draws(build, &now.r); });
    if (status != BART_OK) {
      return error_of(env, status, message);
    }
    if (!read_text([&](char* buffer, std::size_t* size) { return bart_build_text(now.r, 0, buffer, size); }, &text)) {
      return error_of(env, BART_FAILED, bart_last_error());
    }
    bart_figure* figure = nullptr;
    const bart_status drawn = bart_plot_build(now.r, &figure);
    if (drawn == BART_OK && figure == nullptr) {
      return ok(env, enif_make_tuple3(env, items_term(env, now.r), binary_of(env, text), atom(env, "undefined")));
    }
    const ERL_NIF_TERM made = new_figure(env, drawn, figure);  // {ok, Figure} or an error
    const ERL_NIF_TERM* parts;
    int arity;
    const bool worked = enif_get_tuple(env, made, &arity, &parts) && is_atom(env, parts[0], "ok");
    return worked ? ok(env, enif_make_tuple3(env, items_term(env, now.r), binary_of(env, text), parts[1])) : made;
  });
}

ERL_NIF_TERM nif_extended_serialize(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_extended* m = extended_of(env, argv[0]);
    if (m == nullptr) {
      return enif_make_badarg(env);
    }
    return bytes_term(env, [&](unsigned char* buffer, std::size_t* size) { return bart_extended_serialize(m, buffer, size); });
  });
}

ERL_NIF_TERM nif_extended_deserialize(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    ErlNifBinary bytes;
    if (!enif_inspect_binary(env, argv[0], &bytes)) {
      return enif_make_badarg(env);
    }
    bart_extended* model = nullptr;
    const bart_status status = bart_extended_deserialize(bytes.data, bytes.size, &model);
    return status == BART_OK ? new_resource<Extended>(env, EXTENDED, model, bart_extended_free) : error_of(env, status, bart_last_error());
  });
}

// What an extended model is: a map
ERL_NIF_TERM nif_extended_info(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_extended* m = extended_of(env, argv[0]);
    if (m == nullptr) {
      return enif_make_badarg(env);
    }
    ERL_NIF_TERM map = enif_make_new_map(env);
    const auto put = [&](const char* name, ERL_NIF_TERM value) { enif_make_map_put(env, map, atom(env, name), value, &map); };
    const auto flag = [&](int32_t v) { return atom(env, v != 0 ? "true" : "false"); };
    const char* group = bart_extended_random_intercepts(m);
    put("kind", atom(env, kind_name(bart_extended_kind(m))));
    put("classification", flag(bart_extended_is_classification(m)));
    put("censored", flag(bart_extended_is_censored(m)));
    put("heteroskedastic", flag(bart_extended_is_heteroskedastic(m)));
    put("log_response", flag(bart_extended_is_log_response(m)));
    const double quantile = bart_extended_quantile(m);
    put("quantile", quantile == quantile ? enif_make_double(env, quantile) : atom(env, "undefined"));
    put("nonparametric_errors", flag(bart_extended_has_nonparametric_errors(m)));
    put("num_samples", enif_make_int(env, bart_extended_num_samples(m)));
    put("labels", texts_term(env, bart_extended_num_labels(m), [&](int32_t i) { return bart_extended_label(m, i); }));
    put("linear_covariates", texts_term(env, bart_extended_num_linear_covariates(m), [&](int32_t i) { return bart_extended_linear_covariate(m, i); }));
    put("random_intercepts", group == nullptr ? atom(env, "undefined") : text_or_empty(env, group));
    put("groups", texts_term(env, bart_extended_num_groups(m), [&](int32_t i) { return bart_extended_group(m, i); }));
    return map;
  });
}

// extended_call(Model, What, Threads, CallerFlag, UserFlag). What: summary (-> {ok, Text}), trees (-> {ok, Model}), linear_part, cutpoints, fit_results,
// {predict, Columns, NumRows, ConfLevel, KeepDraws}, {aft_survival, Columns, NumRows, Times, LogScale, Horizon (or nan), ConfLevel, KeepDraws}
// (-> {ok, Items}), {error_density, Grid (empty: the engine's), ConfLevel} (-> {ok, Items}), {convergence_diagnostics, Columns (or undefined), NumRows, and the arguments of diagnostics_term()} (-> {ok, {Items, Text}})
ERL_NIF_TERM nif_extended_call(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_extended* m = extended_of(env, argv[0]);
    int32_t threads;
    Flags flags;
    if (m == nullptr || !get_int(env, argv[2], &threads) || !flags.read(env, argv[3], argv[4])) {
      return enif_make_badarg(env);
    }
    const ERL_NIF_TERM what = argv[1];
    if (is_atom(env, what, "summary")) {
      return text_term(env, [&](char* buffer, std::size_t* size) { return bart_extended_summary(m, buffer, size); });
    }
    if (is_atom(env, what, "trees")) {
      bart_model* trees = nullptr;
      const bart_status status = bart_extended_trees(m, &trees);
      return status == BART_OK ? new_model(env, trees) : error_of(env, status, bart_last_error());
    }
    Results out;
    if (is_atom(env, what, "linear_part") || is_atom(env, what, "cutpoints") || is_atom(env, what, "fit_results")) {
      const bart_status status = is_atom(env, what, "linear_part") ? bart_extended_linear_part(m, &out.r)
                                 : is_atom(env, what, "cutpoints") ? bart_extended_cutpoints(m, &out.r)
                                                                   : bart_extended_fit_results(m, &out.r);
      return status == BART_OK ? results_term(env, out.take()) : error_of(env, status, bart_last_error());
    }
    const ERL_NIF_TERM* parts;
    int arity;
    Table table;
    if (enif_get_tuple(env, what, &arity, &parts) && arity == 10 && is_atom(env, parts[0], "convergence_diagnostics")) {
      const bool has_table = !is_atom(env, parts[1], "undefined");
      if (has_table && !table.read(env, parts[1], parts[2])) {
        return enif_make_badarg(env);
      }
      if (!table.problem.empty()) {
        return invalid(env, table.problem);
      }
      const bart_table* training = has_table ? table.table : nullptr;
      return diagnostics_term(env, flags, parts + 3,
          [&](int32_t num_rows, const int32_t* rows, double rhat, double frac1, double frac2, double z, bart_results** to) {
            return bart_extended_convergence_diagnostics(m, training, num_rows, rows, rhat, frac1, frac2, z, threads, to);
          },
          [](const bart_results* r, int32_t shown, char* buffer, std::size_t* size) { return bart_convergence_text(r, shown, buffer, size); });
    }
    if (enif_get_tuple(env, what, &arity, &parts) && arity == 3 && is_atom(env, parts[0], "error_density")) {
      Array<double> grid;
      double level;
      if (!grid.read(env, parts[1]) || grid.size > 100000000 || !get_number(env, parts[2], &level)) {
        return enif_make_badarg(env);
      }
      std::string said;
      const bart_status status = on_thread(env, flags, &said, [&] {
        return bart_extended_error_density(m, grid.or_null(), static_cast<int32_t>(grid.size), level, threads, &out.r);
      });
      return status == BART_OK ? results_term(env, out.take()) : error_of(env, status, said);
    }
    if (!enif_get_tuple(env, what, &arity, &parts) || arity < 5 || !table.read(env, parts[1], parts[2])) {
      return enif_make_badarg(env);
    }
    if (!table.problem.empty()) {
      return invalid(env, table.problem);
    }
    double conf_level, horizon = std::numeric_limits<double>::quiet_NaN();
    int32_t keep, log_scale, via;
    Array<double> times;
    std::string message;
    bart_status status;
    if (arity == 6 && is_atom(env, parts[0], "predict") && get_number(env, parts[3], &conf_level) && get_flag(env, parts[4], &keep) && get_int(env, parts[5], &via)) {
      status = on_thread(env, flags, &message, [&] { return bart_extended_predict_via(m, table.table, conf_level, keep, via, threads, &out.r); });
    } else if (arity == 5 && is_atom(env, parts[0], "partial_dependence") && get_int(env, parts[3], &keep) && times.read(env, parts[4])) {
      status = on_thread(env, flags, &message, [&] {  // keep: the feature; times: its values
        return bart_ordinal_partial_dependence(m, table.table, keep, times.or_null(), static_cast<int32_t>(times.size), threads, &out.r);
      });
    } else if (arity == 8 && is_atom(env, parts[0], "aft_survival") && times.read(env, parts[3]) && get_flag(env, parts[4], &log_scale) &&
               (is_atom(env, parts[5], "nan") || get_number(env, parts[5], &horizon)) && get_number(env, parts[6], &conf_level) &&
               get_flag(env, parts[7], &keep)) {
      if (times.size == 0 || times.size > 100000000) {
        return invalid(env, "there are no times");
      }
      status = on_thread(env, flags, &message, [&] {
        return bart_extended_aft_survival(m, table.table, times.data, static_cast<int32_t>(times.size), log_scale, horizon, conf_level, keep, threads, &out.r);
      });
    } else {
      return enif_make_badarg(env);
    }
    return status == BART_OK ? results_term(env, out.take()) : error_of(env, status, message);
  });
}

// The options of bart_fit_bcf(): those of mu as default_options/0 gives them, and those of the effect
ERL_NIF_TERM nif_default_bcf_options(ErlNifEnv* env, int, const ERL_NIF_TERM[]) {
  bart_options o;
  bart_bcf_options b;
  bart_bcf_options_default(&o, sizeof o, &b, sizeof b);
  ERL_NIF_TERM map = options_map(env, o);
  const auto put = [&](const char* name, ERL_NIF_TERM value) { enif_make_map_put(env, map, atom(env, name), value, &map); };
  put("num_effect_trees", enif_make_int(env, b.num_effect_trees));
  put("effect_alpha", enif_make_double(env, b.effect_alpha));
  put("effect_beta", enif_make_double(env, b.effect_beta));
  put("effect_k", enif_make_double(env, b.effect_k));
  put("propensity_scores", atom(env, "undefined"));
  put("overlap_rule", atom(env, b.overlap_chisq != 0 ? "chisq" : "sd"));
  put("overlap_cut", b.overlap_cut == b.overlap_cut ? enif_make_double(env, b.overlap_cut) : atom(env, "undefined"));
  put("exclude_flagged", atom(env, b.exclude_flagged != 0 ? "true" : "false"));
  put("conf_level", enif_make_double(env, b.conf_level));
  put("impute", atom(env, b.impute != 0 ? "true" : "false"));
  return map;
}

// fit_bcf(Columns, NumRows, Treatment, Y, Options, Progress, CallerFlag, UserFlag): Options has all of default_bcf_options/0, the scores as doubles
ERL_NIF_TERM nif_fit_bcf(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    Table table;
    Options options;
    Progress progress;
    Flags flags;
    Array<double> treatment, y, scores;
    if (!table.read(env, argv[0], argv[1]) || !treatment.read(env, argv[2]) || !y.read(env, argv[3]) || !progress.read(env, argv[5]) ||
        !flags.read(env, argv[6], argv[7])) {
      return enif_make_badarg(env);
    }
    if (!table.problem.empty()) {
      return invalid(env, table.problem);
    }
    const std::size_t n = table.num_rows;
    bart_bcf_options b;
    bart_bcf_options_default(nullptr, 0, &b, sizeof b);
    ERL_NIF_TERM value;
    const auto get = [&](const char* name) { return enif_get_map_value(env, argv[4], atom(env, name), &value) != 0; };
    if (treatment.size != n || y.size != n || !options.read(env, argv[4], table.num_columns) ||
        !(get("num_effect_trees") && get_int(env, value, &b.num_effect_trees)) || !(get("effect_alpha") && get_number(env, value, &b.effect_alpha)) ||
        !(get("effect_beta") && get_number(env, value, &b.effect_beta)) || !(get("effect_k") && get_number(env, value, &b.effect_k)) ||
        !(get("exclude_flagged") && get_flag(env, value, &b.exclude_flagged)) || !(get("impute") && get_flag(env, value, &b.impute)) || !(get("conf_level") && get_number(env, value, &b.conf_level)) ||
        !(get("overlap_cut") && (is_atom(env, value, "undefined") || get_number(env, value, &b.overlap_cut))) ||
        !(get("overlap_rule") && (is_atom(env, value, "sd") || is_atom(env, value, "chisq")))) {
      return enif_make_badarg(env);
    }
    b.overlap_chisq = is_atom(env, value, "chisq");
    if (!get("propensity_scores")) {
      return enif_make_badarg(env);
    }
    if (!is_atom(env, value, "undefined")) {
      if (!scores.read(env, value) || scores.size != n) {
        return enif_make_badarg(env);
      }
      b.propensity_scores = scores.data;
    }
    bart_bcf* model = nullptr;
    std::string message;
    if (progress.background) {
      bart_build* build = nullptr;
      const bart_status begun =
          on_thread(env, flags, &message, [&] { return bart_fit_bcf_start(table.table, treatment.data, y.data, &options.o, &b, options.num_threads, &build); });
      return started(env, begun, build, message);
    }
    const bart_status status = on_thread(env, flags, &message, [&] {
      return bart_fit_bcf(table.table, treatment.data, y.data, &options.o, &b, options.num_threads, progress.function(), &progress, &model);
    });
    return status == BART_OK ? new_resource<Bcf>(env, BCF, model, bart_bcf_free) : error_of(env, status, message);
  });
}

ERL_NIF_TERM nif_bcf_serialize(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_bcf* m = bcf_of(env, argv[0]);
    if (m == nullptr) {
      return enif_make_badarg(env);
    }
    return bytes_term(env, [&](unsigned char* buffer, std::size_t* size) { return bart_bcf_serialize(m, buffer, size); });
  });
}

ERL_NIF_TERM nif_bcf_deserialize(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    ErlNifBinary bytes;
    if (!enif_inspect_binary(env, argv[0], &bytes)) {
      return enif_make_badarg(env);
    }
    bart_bcf* model = nullptr;
    const bart_status status = bart_bcf_deserialize(bytes.data, bytes.size, &model);
    return status == BART_OK ? new_resource<Bcf>(env, BCF, model, bart_bcf_free) : error_of(env, status, bart_last_error());
  });
}

ERL_NIF_TERM nif_bcf_info(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_bcf* m = bcf_of(env, argv[0]);
    if (m == nullptr) {
      return enif_make_badarg(env);
    }
    ERL_NIF_TERM map = enif_make_new_map(env);
    const auto put = [&](const char* name, ERL_NIF_TERM value) { enif_make_map_put(env, map, atom(env, name), value, &map); };
    std::vector<ERL_NIF_TERM> columns;
    for (int32_t j = 0; j < bart_bcf_num_columns(m); j++) {
      columns.push_back(enif_make_tuple2(env, text_or_empty(env, bart_bcf_column_name(m, j)),
                                         texts_term(env, bart_bcf_column_num_levels(m, j), [&](int32_t l) { return bart_bcf_column_level(m, j, l); })));
    }
    put("kind", atom(env, kind_name(BART_KIND_BCF)));
    put("num_samples", enif_make_int(env, bart_bcf_num_samples(m)));
    put("num_trees", enif_make_int(env, bart_bcf_num_trees(m)));
    put("num_effect_trees", enif_make_int(env, bart_bcf_num_effect_trees(m)));
    put("estimated_propensity", atom(env, bart_bcf_estimated_propensity(m) != 0 ? "true" : "false"));
    put("columns", enif_make_list_from_array(env, columns.data(), static_cast<unsigned>(columns.size())));
    return map;
  });
}

// bcf_call(Model, What, Threads, CallerFlag, UserFlag). What: summary_text (-> {ok, Text}), results, fit_results, {effects, Columns, NumRows, Scores (doubles or
// undefined), ConfLevel} (-> {ok, Items})
ERL_NIF_TERM nif_bcf_call(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_bcf* m = bcf_of(env, argv[0]);
    int32_t threads;
    Flags flags;
    if (m == nullptr || !get_int(env, argv[2], &threads) || !flags.read(env, argv[3], argv[4])) {
      return enif_make_badarg(env);
    }
    const ERL_NIF_TERM what = argv[1];
    if (is_atom(env, what, "summary_text")) {
      return text_term(env, [&](char* buffer, std::size_t* size) { return bart_bcf_summary_text(m, buffer, size); });
    }
    Results out;
    if (is_atom(env, what, "results") || is_atom(env, what, "fit_results")) {
      const bart_status status = is_atom(env, what, "results") ? bart_bcf_results(m, &out.r) : bart_bcf_fit_results(m, &out.r);
      return status == BART_OK ? results_term(env, out.take()) : error_of(env, status, bart_last_error());
    }
    const ERL_NIF_TERM* parts;
    int arity;
    Table table;
    double conf_level;
    if (!enif_get_tuple(env, what, &arity, &parts) || arity != 5 || !is_atom(env, parts[0], "effects") || !table.read(env, parts[1], parts[2]) ||
        !get_number(env, parts[4], &conf_level)) {
      return enif_make_badarg(env);
    }
    if (!table.problem.empty()) {
      return invalid(env, table.problem);
    }
    Array<double> scores;
    const bool none = is_atom(env, parts[3], "undefined");
    if (!none && !(scores.read(env, parts[3]) && scores.size == static_cast<std::size_t>(table.num_rows))) {
      return enif_make_badarg(env);
    }
    std::string message;
    const bart_status status = on_thread(env, flags, &message, [&] {
      return bart_bcf_effects(m, table.table, none ? nullptr : scores.data, conf_level, threads, &out.r);
    });
    return status == BART_OK ? results_term(env, out.take()) : error_of(env, status, message);
  });
}

// permutation_stop_after(StopAlpha, NumPermutations) -> {ok, Integer}; StopAlpha undefined: 0, no stop
ERL_NIF_TERM nif_permutation_stop_after(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    double alpha = std::numeric_limits<double>::quiet_NaN();
    int32_t permutations, out = 0;
    if ((!is_atom(env, argv[0], "undefined") && !get_number(env, argv[0], &alpha)) || !get_int(env, argv[1], &permutations)) {
      return enif_make_badarg(env);
    }
    const bart_status status = bart_permutation_stop_after(alpha, permutations, &out);
    return status == BART_OK ? ok(env, enif_make_int(env, out)) : error_of(env, status, bart_last_error());
  });
}

// permutations_warning(NumPermutations, Alpha) -> {ok, Text}: R's warning when nothing can be selected with so few; empty for none
ERL_NIF_TERM nif_permutations_warning(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    int32_t permutations;
    double alpha;
    if (!get_int(env, argv[0], &permutations) || !get_number(env, argv[1], &alpha)) {
      return enif_make_badarg(env);
    }
    return text_term(env, [&](char* buffer, std::size_t* size) { return bart_permutations_warning(permutations, alpha, buffer, size); });
  });
}

// unreliable_means_warning(NumUnreliable, NumRows) -> {ok, Text}: R's warning about means of a model of log(y) that a few extreme draws rule; empty for none
ERL_NIF_TERM nif_unreliable_means_warning(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    int32_t unreliable, rows;
    if (!get_int(env, argv[0], &unreliable) || !get_int(env, argv[1], &rows)) {
      return enif_make_badarg(env);
    }
    return text_term(env, [&](char* buffer, std::size_t* size) { return bart_unreliable_means_warning(unreliable, rows, buffer, size); });
  });
}

// new_data_warning(Model of any kind, Columns, NumRows) -> {ok, Text}: R's warning about features that the training data did not have; empty for none
ERL_NIF_TERM nif_new_data_warning(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_model* m = model_of(env, argv[0]);
    const bart_wrapper* w = wrapper_of(env, argv[0]);
    const bart_multiclass* k = multiclass_of(env, argv[0]);
    const bart_extended* e = extended_of(env, argv[0]);
    const bart_bcf* b = bcf_of(env, argv[0]);
    Table table;
    if ((m == nullptr && w == nullptr && k == nullptr && e == nullptr && b == nullptr) || !table.read(env, argv[1], argv[2])) {
      return enif_make_badarg(env);
    }
    if (!table.problem.empty()) {
      return invalid(env, table.problem);
    }
    return text_term(env, [&](char* buffer, std::size_t* size) {
      return m != nullptr   ? bart_new_data_warning(m, table.table, buffer, size)
             : w != nullptr ? bart_wrapper_new_data_warning(w, table.table, buffer, size)
             : k != nullptr ? bart_multiclass_new_data_warning(k, table.table, buffer, size)
             : e != nullptr ? bart_extended_new_data_warning(e, table.table, buffer, size)
                            : bart_bcf_new_data_warning(b, table.table, buffer, size);
    });
  });
}

// fit_warning(Model built on the fits or causal forest) -> {ok, Text}: the warning about covariates with the name of a column that the model adds; empty for none
ERL_NIF_TERM nif_fit_warning(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_wrapper* w = wrapper_of(env, argv[0]);
    const bart_bcf* b = bcf_of(env, argv[0]);
    if (w == nullptr && b == nullptr) {
      return enif_make_badarg(env);
    }
    return text_term(env, [&](char* buffer, std::size_t* size) { return w != nullptr ? bart_wrapper_fit_warning(w, buffer, size) : bart_bcf_fit_warning(b, buffer, size); });
  });
}

// bcf_fit_messages(GivenScores) -> {ok, Text}: what R prints before it fits a causal forest; empty if the propensity scores are given
ERL_NIF_TERM nif_bcf_fit_messages(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    int32_t given;
    if (!get_flag(env, argv[0], &given)) {
      return enif_make_badarg(env);
    }
    bart_bcf_options b;
    bart_bcf_options_default(nullptr, 0, &b, sizeof b);
    const double score = 0.5;
    b.propensity_scores = given != 0 ? &score : nullptr;  // only whether there are any matters
    return text_term(env, [&](char* buffer, std::size_t* size) { return bart_bcf_fit_messages(&b, buffer, size); });
  });
}

// build_info() -> {ok, Text}: lines name=value
ERL_NIF_TERM nif_build_info(ErlNifEnv* env, int, const ERL_NIF_TERM[]) {
  return guarded(env, [&] { return text_term(env, [](char* buffer, std::size_t* size) { return bart_build_info(buffer, size); }); });
}

// set_gpu(Choice) -> ok
ERL_NIF_TERM nif_set_gpu(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    std::string choice;
    if (!get_text(env, argv[0], &choice)) {
      return enif_make_badarg(env);
    }
    const bart_status status = bart_set_gpu(choice.c_str());
    return status == BART_OK ? atom(env, "ok") : error_of(env, status, bart_last_error());
  });
}

// gpu_status(), gpu_devices() -> {ok, Text}
ERL_NIF_TERM nif_gpu_status(ErlNifEnv* env, int, const ERL_NIF_TERM[]) {
  return guarded(env, [&] { return text_term(env, [](char* buffer, std::size_t* size) { return bart_gpu_status(buffer, size); }); });
}
ERL_NIF_TERM nif_gpu_devices(ErlNifEnv* env, int, const ERL_NIF_TERM[]) {
  return guarded(env, [&] { return text_term(env, [](char* buffer, std::size_t* size) { return bart_gpu_devices(buffer, size); }); });
}

// summary_values(Model of any kind but those built on the fits and causal forests, ProbRule) -> {ok, Items}: the numbers of the list of R's summary()
ERL_NIF_TERM nif_summary_values(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_model* m = model_of(env, argv[0]);
    const bart_multiclass* k = multiclass_of(env, argv[0]);
    const bart_extended* e = extended_of(env, argv[0]);
    double prob_rule;
    if ((m == nullptr && k == nullptr && e == nullptr) || !get_number(env, argv[1], &prob_rule)) {
      return enif_make_badarg(env);
    }
    bart_results* out = nullptr;
    const bart_status status = m != nullptr   ? bart_summary_values(m, prob_rule, &out)
                               : k != nullptr ? bart_multiclass_summary_values(k, &out)
                                              : bart_extended_summary_values(e, &out);
    return status == BART_OK ? results_term(env, out) : error_of(env, status, bart_last_error());
  });
}

// held_out(Model as of summary_values, Columns, NumRows, Y (doubles; classes from 0), ProbRule, Threads, CallerFlag, UserFlag, Summary) -> {ok, {Items, Text}}: the
// held-out errors of R's summary() with new_data and new_y, and the text Summary of the model with them
ERL_NIF_TERM nif_held_out(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_model* m = model_of(env, argv[0]);
    const bart_multiclass* k = multiclass_of(env, argv[0]);
    const bart_extended* e = extended_of(env, argv[0]);
    Table table;
    Array<double> y;
    double prob_rule;
    int32_t threads;
    Flags flags;
    std::string text;
    if ((m == nullptr && k == nullptr && e == nullptr) || !table.read(env, argv[1], argv[2]) || !y.read(env, argv[3]) || !get_number(env, argv[4], &prob_rule) ||
        !get_int(env, argv[5], &threads) || !flags.read(env, argv[6], argv[7]) || !get_text(env, argv[8], &text)) {
      return enif_make_badarg(env);
    }
    if (!table.problem.empty()) {
      return invalid(env, table.problem);
    }
    int32_t rows = 0;
    if (!get_int(env, argv[2], &rows) || static_cast<std::size_t>(rows) != y.size) {
      return invalid(env, "new_y must have an element per row of the data");
    }
    const std::vector<int32_t> classes(y.data, y.data + (k != nullptr ? y.size : 0));
    Results out;
    std::string message;
    const bart_status status = on_thread(env, flags, &message, [&] {
      return m != nullptr   ? bart_held_out_errors(m, table.table, y.data, prob_rule, threads, &out.r)
             : k != nullptr ? bart_multiclass_held_out_errors(k, table.table, classes.data(), threads, &out.r)
                            : bart_extended_held_out_errors(e, table.table, y.data, threads, &out.r);
    });
    if (status != BART_OK) {
      return error_of(env, status, message);
    }
    std::string with;
    if (!read_text([&](char* buffer, std::size_t* size) { return bart_summary_with_held_out(text.c_str(), out.r, buffer, size); }, &with)) {
      return error_of(env, BART_INVALID, bart_last_error());
    }
    return ok(env, enif_make_tuple2(env, value_of(env, results_term(env, out.take())), binary_of(env, with)));
  });
}

// summarize_draws(Draws, N, ConfLevel) -> {ok, Doubles}: Draws are N x the number of draws, the result N x 4 (mean, sd, lower, upper)
ERL_NIF_TERM nif_summarize_draws(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    Array<double> draws;
    int32_t n;
    double conf_level;
    if (!draws.read(env, argv[0]) || !get_int(env, argv[1], &n) || n < 1 || draws.size % static_cast<std::size_t>(n) != 0 ||
        !get_number(env, argv[2], &conf_level)) {
      return enif_make_badarg(env);
    }
    std::vector<double> out(4 * static_cast<std::size_t>(n));
    const bart_status status = bart_summarize_draws(draws.data, n, static_cast<int32_t>(draws.size / static_cast<std::size_t>(n)), conf_level, out.data());
    return status == BART_OK ? ok(env, binary_of(env, out)) : error_of(env, status, bart_last_error());
  });
}

// assumption_tests() -> [{Name, Structure}] in the order of the codes of the tests, from 0
ERL_NIF_TERM nif_assumption_tests(ErlNifEnv* env, int, const ERL_NIF_TERM[]) {
  return guarded(env, [&] {
    std::vector<ERL_NIF_TERM> tests;
    for (int32_t i = 0; bart_assumption_test_name(i) != nullptr; i++) {
      tests.push_back(enif_make_tuple2(env, text_or_empty(env, bart_assumption_test_name(i)), text_or_empty(env, bart_assumption_test_structure(i))));
    }
    return enif_make_list_from_array(env, tests.data(), static_cast<unsigned>(tests.size()));
  });
}

// check(Model, What, Threads, Progress, CallerFlag, UserFlag) -> {ok, Items}: the tests of the assumptions about the noise. What: normality,
// {homoskedasticity, Columns, NumRows, Tests, NumFolds, NumPermutations, NumTrees, Seed} or {independence, Order, Group, Coordinates, NumCoordinates, Tests,
// MaxLag, KNeighbors, NumPermutations, BartPermutations, NumTrees, Seed}. Tests and Group: int32s; Order and Coordinates (column by column): doubles; an empty
// binary for none; Seed: undefined for a fresh one.
ERL_NIF_TERM nif_check(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_model* m = model_of(env, argv[0]);
    int32_t threads;
    Progress progress;
    Flags flags;
    if (m == nullptr || !get_int(env, argv[2], &threads) || !progress.read(env, argv[3]) || !flags.read(env, argv[4], argv[5])) {
      return enif_make_badarg(env);
    }
    Results out;
    std::string message;
    bart_status status;
    const ERL_NIF_TERM* parts;
    int arity = 0;
    int32_t seed = 0;
    const auto numbers = [&](int from, std::vector<int32_t>* values) {  // the integers from there on, and the seed at the end
      for (int i = from; i < arity - 1; i++) {
        values->push_back(0);
        if (!get_int(env, parts[i], &values->back())) {
          return false;
        }
      }
      return is_atom(env, parts[arity - 1], "undefined") || get_int(env, parts[arity - 1], &seed);
    };
    Array<int32_t> tests;
    std::vector<int32_t> v;
    if (is_atom(env, argv[1], "normality")) {
      status = on_thread(env, flags, &message, [&] { return bart_check_error_normality(m, &out.r); });
    } else if (enif_get_tuple(env, argv[1], &arity, &parts) && arity == 8 && is_atom(env, parts[0], "homoskedasticity")) {
      Table table;
      if (!table.read(env, parts[1], parts[2]) || !tests.read(env, parts[3]) || !numbers(4, &v)) {
        return enif_make_badarg(env);
      }
      if (!table.problem.empty()) {
        return invalid(env, table.problem);
      }
      const int32_t* given = is_atom(env, parts[arity - 1], "undefined") ? nullptr : &seed;
      status = on_thread(env, flags, &message, [&] {
        return bart_check_homoskedasticity(m, table.table, tests.or_null(), static_cast<int32_t>(tests.size), v[0], v[1], v[2], given, threads,
                                           progress.function(), &progress, &out.r);
      });
    } else if (arity == 12 && is_atom(env, parts[0], "independence")) {
      Array<double> order, coordinates;
      Array<int32_t> group;
      int32_t num_coordinates;
      if (!order.read(env, parts[1]) || !group.read(env, parts[2]) || !coordinates.read(env, parts[3]) || !get_int(env, parts[4], &num_coordinates) ||
          !tests.read(env, parts[5]) || !numbers(6, &v)) {
        return enif_make_badarg(env);
      }
      const std::size_t n = static_cast<std::size_t>(bart_num_rows(m));  // 0 for a model from a file, which the engine refuses with its reason
      if (n > 0 && ((order.size != 0 && order.size != n) || (group.size != 0 && group.size != n) ||
                    coordinates.size != static_cast<std::size_t>(num_coordinates) * (coordinates.size != 0 ? n : 0))) {
        return invalid(env, "order, groups and coordinates must have an element per row of the training data, " + std::to_string(n));
      }
      const int32_t* given = is_atom(env, parts[arity - 1], "undefined") ? nullptr : &seed;
      status = on_thread(env, flags, &message, [&] {
        return bart_check_independence(m, order.or_null(), group.or_null(), coordinates.or_null(), num_coordinates, tests.or_null(),
                                       static_cast<int32_t>(tests.size), v[0], v[1], v[2], v[3], v[4], given, threads, progress.function(), &progress, &out.r);
      });
    } else {
      return enif_make_badarg(env);
    }
    return status == BART_OK ? results_term(env, out.take()) : error_of(env, status, message);
  });
}

// ---- the checks of fitted models

// The options of the checks: a map with names of bart_check_options, which has only what the user gave; the rest keeps the engine's default. Numbers and
// lists are binaries, tables {Columns, NumRows}, statistics and statistic_names lists of a text or undefined.
struct CheckOptions {
  bart_check_options o;
  Table new_data, search_in;
  Array<double> new_y, new_exposure, new_y_upper, new_time, times, propensity, k_folds, conf_level, coverage_level;
  Array<int32_t> new_event, folds_vec;
  std::vector<std::string> texts[2];
  std::vector<const char*> pointers[2];

  bool read(ErlNifEnv* env, ERL_NIF_TERM map) {
    bart_check_options_default(&o, sizeof o);
    if (!enif_is_map(env, map)) {
      return false;
    }
    ERL_NIF_TERM value;
    const auto given = [&](const char* name) { return enif_get_map_value(env, map, atom(env, name), &value) != 0; };
    const auto list = [&](const char* name, auto& from, auto& to, int32_t* count) {
      if (!given(name)) {
        return true;
      }
      if (!from.read(env, value) || from.size > static_cast<std::size_t>(std::numeric_limits<int32_t>::max())) {
        return false;
      }
      to = from.or_null();
      *count = static_cast<int32_t>(from.size);
      return true;
    };
    const auto number = [&](const char* name, Array<double>& from, double* to) {  // in a binary, as it may be infinite
      if (!given(name)) {
        return true;
      }
      if (!from.read(env, value) || from.size != 1) {
        return false;
      }
      *to = from.data[0];
      return true;
    };
    const auto integer = [&](const char* name, int32_t* to) { return !given(name) || get_int(env, value, to); };
    const auto table = [&](const char* name, Table& from, const bart_table** to) {
      if (!given(name)) {
        return true;
      }
      const ERL_NIF_TERM* parts;
      int arity;
      if (!enif_get_tuple(env, value, &arity, &parts) || arity != 2 || !from.read(env, parts[0], parts[1])) {
        return false;
      }
      *to = from.table;
      return true;
    };
    o.has_seed = given("seed");
    return table("new_data", new_data, &o.new_data) && table("search_in", search_in, &o.search_in) && list("new_y", new_y, o.new_y, &o.num_new_y) &&
           list("new_exposure", new_exposure, o.new_exposure, &o.num_new_exposure) && list("new_y_upper", new_y_upper, o.new_y_upper, &o.num_new_y_upper) &&
           list("new_time", new_time, o.new_time, &o.num_new_time) && list("new_event", new_event, o.new_event, &o.num_new_event) &&
           list("times", times, o.times, &o.num_times) && list("propensity", propensity, o.propensity, &o.num_propensity) &&
           list("folds_vec", folds_vec, o.folds_vec, &o.num_folds_vec) && number("k_folds", k_folds, &o.k_folds) &&
           number("conf_level", conf_level, &o.conf_level) && number("coverage_level", coverage_level, &o.coverage_level) && integer("seed", &o.seed) && integer("num_bins", &o.num_bins) &&
           integer("out_of_fold", &o.out_of_fold) && integer("num_draws", &o.num_draws) && integer("num_groups", &o.num_groups) &&
           integer("log_scale", &o.log_scale) && integer("estimand", &o.estimand) && integer("model_propensity", &o.model_propensity) &&
           integer("max_depth", &o.max_depth) && integer("min_size", &o.min_size) && integer("num_sign_flips", &o.num_sign_flips) &&
           (!given("statistics") || (names(env, value, 0) && given("statistic_names") && names(env, value, 1) && set_statistics()));
  }

  std::string problem() const { return !new_data.problem.empty() ? new_data.problem : search_in.problem; }

 private:
  bool names(ErlNifEnv* env, ERL_NIF_TERM list, int which) {
    std::vector<bool> is_given;
    ERL_NIF_TERM head;
    while (enif_get_list_cell(env, list, &head, &list)) {
      texts[which].emplace_back();
      is_given.push_back(!is_atom(env, head, "undefined"));
      if (is_given.back() && !get_text(env, head, &texts[which].back())) {
        return false;
      }
    }
    for (std::size_t i = 0; i < is_given.size(); i++) {
      pointers[which].push_back(is_given[i] ? texts[which][i].c_str() : nullptr);
    }
    return enif_is_empty_list(env, list) != 0;
  }
  bool set_statistics() {
    if (pointers[0].size() != pointers[1].size()) {
      return false;
    }
    if (!pointers[0].empty()) {
      o.statistics = pointers[0].data();
      o.statistic_names = pointers[1].data();
      o.num_statistics = static_cast<int32_t>(pointers[0].size());
    }
    return true;
  }
};

const bart_results* check_of(ErlNifEnv* env, ERL_NIF_TERM term) {
  void* object;
  return enif_get_resource(env, term, CHECK, &object) ? static_cast<Check*>(object)->results : nullptr;
}

// {ok, {Check, Items}}: the results, which stay for their text and figures, and what they have, see items_term()
ERL_NIF_TERM check_term(ErlNifEnv* env, Results* made) {
  const ERL_NIF_TERM items = items_term(env, made->r);
  Check* resource = static_cast<Check*>(enif_alloc_resource(CHECK, sizeof(Check)));
  if (resource == nullptr) {
    return error_of(env, BART_FAILED, "out of memory");
  }
  resource->results = made->take();
  const ERL_NIF_TERM term = enif_make_resource(env, resource);
  enif_release_resource(resource);
  return ok(env, enif_make_tuple2(env, term, items));
}

// check_model(Model of any kind, What, Training ({Columns, NumRows}, or undefined), Options, Threads, Progress, CallerFlag, UserFlag) -> {ok, {Check, Items}}. What:
// the name of R's function
ERL_NIF_TERM nif_check_model(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    int32_t kind = -1;
    const void* model = nullptr;
    const auto is_a = [&](int32_t code, const void* m) {
      if (m != nullptr) {
        kind = code;
        model = m;
      }
    };
    is_a(BART_OF_MODEL, model_of(env, argv[0]));
    is_a(BART_OF_EXTENDED, extended_of(env, argv[0]));
    is_a(BART_OF_MULTICLASS, multiclass_of(env, argv[0]));
    is_a(BART_OF_WRAPPER, wrapper_of(env, argv[0]));
    is_a(BART_OF_BCF, bcf_of(env, argv[0]));
    Table training;
    CheckOptions options;
    int32_t threads;
    Progress progress;
    Flags flags;
    const ERL_NIF_TERM* parts;
    int arity;
    if (model == nullptr || !options.read(env, argv[3]) || !get_int(env, argv[4], &threads) || !progress.read(env, argv[5]) || !flags.read(env, argv[6], argv[7]) ||
        !(is_atom(env, argv[2], "undefined") || (enif_get_tuple(env, argv[2], &arity, &parts) && arity == 2 && training.read(env, parts[0], parts[1])))) {
      return enif_make_badarg(env);
    }
    const std::string problem = !training.problem.empty() ? training.problem : options.problem();
    if (!problem.empty()) {
      return invalid(env, problem);
    }
    using Function = bart_status (*)(int32_t, const void*, const bart_table*, const bart_check_options*, int32_t, bart_progress, void*, bart_results**);
    static const struct {
      const char* name;
      Function function;
    } KNOWN[] = {{"check_calibration", bart_check_calibration},
                 {"log_predictive_density", bart_log_predictive_density},
                 {"check_posterior_predictive", bart_check_posterior_predictive},
                 {"check_survival_predictions", bart_check_survival_predictions},
                 {"check_causal_assumptions", bart_check_causal_assumptions},
                 {"check_systematic_error_regions", bart_check_systematic_error_regions}};
    Function function = nullptr;
    for (const auto& known : KNOWN) {
      if (is_atom(env, argv[1], known.name)) {
        function = known.function;
      }
    }
    if (function == nullptr && !is_atom(env, argv[1], "check_extrapolation")) {
      return enif_make_badarg(env);
    }
    Results out;
    std::string message;
    const bart_status status = on_thread(env, flags, &message, [&] {
      return function != nullptr ? function(kind, model, training.table, &options.o, threads, progress.function(), &progress, &out.r)
                                 : bart_check_extrapolation(kind, model, training.table, &options.o, threads, &out.r);
    });
    return status == BART_OK ? check_term(env, &out) : error_of(env, status, message);
  });
}

// check_finish(Check, Observed, Replicated) -> {ok, {Check, Items}}: the values of the user's statistics of the responses (a number each) and of the simulated sets
// (sets x functions)
ERL_NIF_TERM nif_check_finish(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_results* unfinished = check_of(env, argv[0]);
    Array<double> observed, replicated;
    if (unfinished == nullptr || !observed.read(env, argv[1]) || !replicated.read(env, argv[2])) {
      return enif_make_badarg(env);
    }
    std::size_t num_sets = 0, num_functions = 0;
    for (int32_t i = 0; i < bart_results_count(unfinished); i++) {
      const std::string name = bart_results_name(unfinished, i);
      if (name == "replicates") {
        num_sets = static_cast<std::size_t>(bart_results_dim(unfinished, i, 1));
      } else if (name == "is_function") {
        const double* is_function = bart_results_values(unfinished, i);
        num_functions = static_cast<std::size_t>(std::count(is_function, is_function + bart_results_length(unfinished, i), 1.0));
      }
    }
    if (observed.size == 0 || observed.size != num_functions || replicated.size != num_sets * num_functions) {
      return enif_make_badarg(env);
    }
    Results out;
    const bart_status status = bart_finish_posterior_predictive(unfinished, observed.data, replicated.data, static_cast<int32_t>(num_functions), &out.r);
    return status == BART_OK ? check_term(env, &out) : error_of(env, status, bart_last_error());
  });
}

// check_text(Check, Digits) -> {ok, Text}: what R prints; Digits 0 for R's default
ERL_NIF_TERM nif_check_text(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_results* check = check_of(env, argv[0]);
    int32_t digits;
    if (check == nullptr || !get_int(env, argv[1], &digits)) {
      return enif_make_badarg(env);
    }
    return text_term(env, [&](char* buffer, std::size_t* size) { return bart_check_text(check, digits, buffer, size); });
  });
}

// check_figure(Check, Which) -> {ok, Figure}
ERL_NIF_TERM nif_check_figure(ErlNifEnv* env, int, const ERL_NIF_TERM argv[]) {
  return guarded(env, [&] {
    const bart_results* check = check_of(env, argv[0]);
    int32_t which;
    if (check == nullptr || !get_int(env, argv[1], &which)) {
      return enif_make_badarg(env);
    }
    bart_figure* figure = nullptr;
    const bart_status status = bart_plot_check(check, which, &figure);
    return new_figure(env, status, figure);
  });
}

int load(ErlNifEnv* env, void**, ERL_NIF_TERM) {
  const ErlNifResourceFlags flags = static_cast<ErlNifResourceFlags>(ERL_NIF_RT_CREATE | ERL_NIF_RT_TAKEOVER);
  ErlNifResourceTypeInit stop = {nullptr, nullptr, owner_down, 3, nullptr};
  MODEL = enif_open_resource_type(env, nullptr, "bartmachine_model", free_model, flags, nullptr);
  WRAPPER = enif_open_resource_type(env, nullptr, "bartmachine_wrapper", free_wrapper, flags, nullptr);
  MULTICLASS = enif_open_resource_type(env, nullptr, "bartmachine_multiclass", free_multiclass, flags, nullptr);
  EXTENDED = enif_open_resource_type(env, nullptr, "bartmachine_extended", free_extended, flags, nullptr);
  BCF = enif_open_resource_type(env, nullptr, "bartmachine_bcf", free_bcf, flags, nullptr);
  CHECK = enif_open_resource_type(env, nullptr, "bartmachine_check", free_check, flags, nullptr);
  FIGURE = enif_open_resource_type(env, nullptr, "bartmachine_figure", free_figure, flags, nullptr);
  BUILD = enif_open_resource_type(env, nullptr, "bartmachine_build", free_build, flags, nullptr);
  STOP = enif_open_resource_type_x(env, "bartmachine_stop", &stop, flags, nullptr);
  return MODEL != nullptr && FIGURE != nullptr && STOP != nullptr && WRAPPER != nullptr && MULTICLASS != nullptr && EXTENDED != nullptr && BCF != nullptr && CHECK != nullptr && BUILD != nullptr ? 0 : 1;
}

int upgrade(ErlNifEnv* env, void** data, void**, ERL_NIF_TERM info) { return load(env, data, info); }

ErlNifFunc functions[] = {
    {"version", 0, nif_version, 0},
    {"default_options", 0, nif_default_options, 0},
    {"stop_new", 0, nif_stop_new, 0},
    {"stop_set", 2, nif_stop_set, 0},
    {"build_call", 2, nif_build_call, 0},
    {"build_progress", 4, nif_build_progress, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"build_look", 2, nif_build_look, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"fit", 7, nif_fit, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"serialize", 1, nif_serialize, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"deserialize", 1, nif_deserialize, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"set_labels", 2, nif_set_labels, 0},
    {"info", 1, nif_info, 0},
    {"data", 2, nif_data, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"predict", 7, nif_predict, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"average_prediction", 6, nif_average_prediction, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"replicates", 8, nif_replicates, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"summary", 4, nif_summary, 0},
    {"study", 8, nif_study, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"plot", 1, nif_plot, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"figure", 5, nif_figure, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"shapiro_wilk", 1, nif_shapiro_wilk, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"serialize_version", 2, nif_serialize_version, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"default_wrapper_options", 0, nif_default_wrapper_options, 0},
    {"fit_wrapper", 9, nif_fit_wrapper, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"wrapper_serialize", 1, nif_wrapper_serialize, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"wrapper_deserialize", 1, nif_wrapper_deserialize, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"kind_of", 1, nif_kind_of, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"wrapper_info", 1, nif_wrapper_info, 0},
    {"wrapper_call", 5, nif_wrapper_call, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"default_multiclass_options", 0, nif_default_multiclass_options, 0},
    {"fit_multiclass", 10, nif_fit_multiclass, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"multiclass_serialize", 1, nif_multiclass_serialize, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"multiclass_deserialize", 1, nif_multiclass_deserialize, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"multiclass_info", 1, nif_multiclass_info, 0},
    {"multiclass_call", 5, nif_multiclass_call, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"multiclass_errors", 3, nif_multiclass_errors, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"reduce", 6, nif_reduce, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"errors", 3, nif_errors, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"model_call", 5, nif_model_call, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"permutation_stop_after", 2, nif_permutation_stop_after, 0},
    {"fit_extended", 9, nif_fit_extended, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"extended_serialize", 1, nif_extended_serialize, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"extended_deserialize", 1, nif_extended_deserialize, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"extended_info", 1, nif_extended_info, 0},
    {"extended_call", 5, nif_extended_call, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"default_bcf_options", 0, nif_default_bcf_options, 0},
    {"fit_bcf", 8, nif_fit_bcf, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"bcf_serialize", 1, nif_bcf_serialize, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"bcf_deserialize", 1, nif_bcf_deserialize, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"bcf_info", 1, nif_bcf_info, 0},
    {"bcf_call", 5, nif_bcf_call, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"bcf_fit_messages", 1, nif_bcf_fit_messages, 0},
    {"build_info", 0, nif_build_info, 0},
    {"set_gpu", 1, nif_set_gpu, 0},
    {"gpu_status", 0, nif_gpu_status, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"gpu_devices", 0, nif_gpu_devices, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"summary_values", 2, nif_summary_values, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"held_out", 9, nif_held_out, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"summarize_draws", 3, nif_summarize_draws, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"assumption_tests", 0, nif_assumption_tests, 0},
    {"check", 6, nif_check, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"check_model", 8, nif_check_model, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"check_finish", 3, nif_check_finish, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"check_text", 2, nif_check_text, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"check_figure", 2, nif_check_figure, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"tree_illustrations", 4, nif_tree_illustrations, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"permutations_warning", 2, nif_permutations_warning, 0},
    {"unreliable_means_warning", 2, nif_unreliable_means_warning, 0},
    {"new_data_warning", 3, nif_new_data_warning, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"fit_warning", 1, nif_fit_warning, 0},
};

}  // namespace

ERL_NIF_INIT(bartmachine_nif, functions, load, nullptr, upgrade, nullptr)
