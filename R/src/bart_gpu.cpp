#include "bart_core.h"
#include "bart_gpu.h"

#include "bart_gpu_api.h"
#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_parallel.h"

#include <algorithm>
#include <cstdlib>
#include <functional>
#include <mutex>

#if defined(_WIN32)
extern "C" {
__declspec(dllimport) void* __stdcall LoadLibraryExA(const char*, void*, unsigned long);
__declspec(dllimport) unsigned long __stdcall GetFullPathNameA(const char*, unsigned long, char*, char**);
__declspec(dllimport) unsigned long __stdcall GetLastError(void);
__declspec(dllimport) void* __stdcall GetProcAddress(void*, const char*);
}
#elif !defined(__EMSCRIPTEN__)
#include <dlfcn.h>
#endif

namespace bart {

namespace {

thread_local int cpu_only = 0;

// ---------------------------------------------------------------------------------------------------------------------
// The library and its devices

const std::vector<std::string> VENDORS{"nvidia", "amd", "apple", "intel", "other"};                    // in the order of auto
const std::vector<std::string> BACKENDS{"cuda", "hip", "metal", "level_zero", "opencl", "vulkan"};  // one GPU can be there through several

std::ptrdiff_t place_in(const std::vector<std::string>& all, const std::string& one) {
  return std::find(all.begin(), all.end(), one) - all.begin();
}

std::string variable(const char* name) {
  const char* value = std::getenv(name);
  return value == nullptr ? "" : value;
}

struct Device {
  int index;  // in the library
  GpuDevice is;
};

struct Gpu {
  std::mutex busy;  // held while the GPU works and for every use of what follows
  std::string choice;  // of use_gpu(); empty: the environment variable
  bool looked = false;
  const bart_gpu_api* api = nullptr;
  std::vector<Device> devices;
  std::string no_library;  // why there is none
  bool failed = false;     // the device did not work: it is not tried again until use_gpu()
  bool used = false;       // since the choice: then the status is that of the last use, else of what would be used
  std::string status = "CPU (no GPU was asked for)";
};

// Made when the library is loaded, not at its first use: a model that is built in the background may still ask for it when the program ends, and what is made
// first is destroyed last
Gpu the_gpu;
Gpu& gpu() { return the_gpu; }

bool is_choice(const std::string& s) { return s == "off" || s == "auto" || (s != "other" && place_in(VENDORS, s) < static_cast<std::ptrdiff_t>(VENDORS.size())); }

std::string error_of(const bart_gpu_api& api) {
  const char* text = api.last_error();
  return text == nullptr || *text == 0 ? "unknown error" : text;
}

// The function that the library exports, or null and why. The library stays loaded, as its runtime does not support being unloaded.
bart_gpu_get_api_function load_library(std::string& problem) {
  const std::string path = variable("BARTMACHINE_GPU_LIBRARY");
#if defined(_WIN32)
  // with its path, Windows looks for the DLLs that the library needs in the library's folder first, not in the program's. That takes a full path with backslashes
  const unsigned long NEXT_TO_LIBRARY = 0x8;  // LOAD_WITH_ALTERED_SEARCH_PATH
  std::vector<char> full(32768);
  const unsigned long length = path.empty() ? 0 : GetFullPathNameA(path.c_str(), static_cast<unsigned long>(full.size()), full.data(), nullptr);
  const bool has_full = length > 0 && length < full.size();
  void* library = LoadLibraryExA(path.empty() ? "bartmachine_gpu.dll" : has_full ? full.data() : path.c_str(), nullptr, has_full ? NEXT_TO_LIBRARY : 0);
  const unsigned long why = library == nullptr ? GetLastError() : 0;
  void* function = library == nullptr ? nullptr : GetProcAddress(library, "bart_gpu_get_api");
  if (library == nullptr) {
    problem = "the GPU library could not be loaded: Windows error " + std::to_string(why) + (why == 126 ? ", it or a DLL that it needs was not found" : "");
  }
#elif defined(__EMSCRIPTEN__)
  void* function = nullptr;
  problem = "there is no GPU support in WebAssembly";
#else
#if defined(__APPLE__)
  const char* usual = "libbartmachine_gpu.dylib";
#else
  const char* usual = "libbartmachine_gpu.so";
#endif
  void* library = dlopen(path.empty() ? usual : path.c_str(), RTLD_NOW | RTLD_LOCAL);
  void* function = library == nullptr ? nullptr : dlsym(library, "bart_gpu_get_api");
  if (library == nullptr) {
    const char* why = dlerror();
    problem = std::string("the GPU library could not be loaded: ") + (why == nullptr ? "unknown error" : why);
  }
#endif
  if (function == nullptr && problem.empty()) {
    problem = "the GPU library does not have the function bart_gpu_get_api";
  }
  return reinterpret_cast<bart_gpu_get_api_function>(function);
}

void look_for_devices(Gpu& g) {
  if (g.looked) {
    return;
  }
  g.looked = true;
  const bart_gpu_get_api_function get = load_library(g.no_library);
  if (get == nullptr) {
    return;
  }
  const bart_gpu_api* api = get();
  if (api == nullptr || api->version != BART_GPU_API_VERSION) {
    g.no_library = "the GPU library was built for another version of bartMachine";
    return;
  }
  g.api = api;
  const int num = api->num_devices();
  for (int i = 0; i < num; i++) {
    bart_gpu_device d;
    if (api->device(i, &d) == 0) {
      g.devices.push_back({i, {d.name, d.vendor, d.backend, d.has_double != 0, d.integrated != 0, static_cast<double>(d.memory)}});
    }
  }
  std::stable_sort(g.devices.begin(), g.devices.end(), [](const Device& a, const Device& b) {
    const auto va = place_in(VENDORS, a.is.vendor), vb = place_in(VENDORS, b.is.vendor);
    const auto ba = place_in(BACKENDS, a.is.backend), bb = place_in(BACKENDS, b.is.backend);
    return va != vb ? va < vb : a.is.memory != b.is.memory && ba == bb ? a.is.memory > b.is.memory : ba < bb;
  });
}

// The device to use, or null with the reason in the status. The caller holds the lock.
const Device* chosen_device(Gpu& g) {
  const std::string choice = g.choice.empty() ? variable("BARTMACHINE_GPU") : g.choice;
  if (choice.empty() || choice == "off") {
    g.status = "CPU (no GPU was asked for)";
    return nullptr;
  }
  if (!is_choice(choice)) {
    g.status = "CPU (BARTMACHINE_GPU must be off, auto, nvidia, amd, apple or intel, not " + choice + ")";
    return nullptr;
  }
  if (g.failed) {
    return nullptr;  // the status says why
  }
  look_for_devices(g);
  if (g.api == nullptr) {
    g.status = "CPU (" + g.no_library + ")";
    return nullptr;
  }
  for (const Device& d : g.devices) {
    if (choice == "auto" ? !d.is.integrated : choice == d.is.vendor) {
      return &d;
    }
  }
  std::string found;
  for (const Device& d : g.devices) {
    found += (found.empty() ? "; found: " : ", ") + d.is.name + (d.is.integrated ? " (part of the processor: slower than its cores, ask for " + d.is.vendor + " to use it)" : "");
  }
  g.status = "CPU (no " + (choice == "auto" ? "" : choice + " ") + "GPU was found" + found + ")";
  return nullptr;
}

std::string description(const GpuDevice& d) {
  return d.name + " (" + d.vendor + ", " + d.backend + ", " + (d.has_double ? "double" : "single") + " precision)";
}

// ---------------------------------------------------------------------------------------------------------------------
// The forest and the records for the GPU

struct EncodedForest {
  std::vector<int> columns;                // the predictors that are split on
  std::vector<std::vector<double>> cuts;  // of each of them the split values, in ascending order
  std::vector<std::int32_t> roots, first_values;
  std::vector<bart_gpu_node> nodes;
  std::vector<double> values;
};

// False if it is not possible: a split value is missing
bool encode_forest(const ForestView& f, EncodedForest& out) {
  const int num_nodes = f.tree_start[f.num_total_trees()];
  std::vector<std::vector<double>> cuts(f.p);
  for (int i = 0; i < num_nodes; i++) {
    if (f.split_attribute[i] >= 0) {
      if (std::isnan(f.value[i])) {
        return false;
      }
      cuts[f.split_attribute[i]].push_back(f.value[i]);
    }
  }
  std::vector<int> column_of(f.p, -1);
  for (int j = 0; j < f.p; j++) {
    if (!cuts[j].empty()) {
      check_for_interrupt();
      std::sort(cuts[j].begin(), cuts[j].end());
      cuts[j].erase(std::unique(cuts[j].begin(), cuts[j].end()), cuts[j].end());
      column_of[j] = static_cast<int>(out.columns.size());
      out.columns.push_back(j);
      out.cuts.push_back(std::move(cuts[j]));
    }
  }
  out.roots.assign(f.tree_start, f.tree_start + f.num_total_trees());
  out.nodes.resize(num_nodes);
  for (int k = 0; k < f.num_total_trees(); k++) {
    if (k % 1024 == 0) {
      check_for_interrupt();
    }
    const int start = f.tree_start[k];
    const std::int32_t first_value = static_cast<std::int32_t>(out.values.size());
    out.first_values.push_back(k >= f.num_trees && same_splits(f, k, k - f.num_trees) ? -1 - first_value : first_value);
    for (int i = start; i < f.tree_start[k + 1]; i++) {
      const int j = f.split_attribute[i];
      if (j < 0) {
        out.nodes[i] = {-1, 0, static_cast<std::int32_t>(out.values.size())};
        out.values.push_back(f.value[i]);
      } else {
        const std::vector<double>& c = out.cuts[column_of[j]];
        out.nodes[i] = {2 * column_of[j] + (f.missing_right[i] != 0 ? 1 : 0),
                        static_cast<std::int32_t>(std::lower_bound(c.begin(), c.end(), f.value[i]) - c.begin()), start + f.left_child[i]};
      }
    }
  }
  return true;
}

// A record's code is the number of split values below its value, so it is at most the rank of a split value exactly if the value is at most that split value
void encode_rows(const EncodedForest& e, const double* x, int n, int first, int count, int num_threads, std::int32_t* codes) {
  const std::size_t q = e.columns.size();
  parallel_blocks((count - 1) / BLOCK + 1, num_threads, [&]() {
    return [&](int b) {
      const int from = b * BLOCK, to = std::min(count, from + BLOCK);
      for (std::size_t j = 0; j < q; j++) {
        const double* column = x + static_cast<std::size_t>(e.columns[j]) * n + first;
        const std::vector<double>& c = e.cuts[j];
        for (int i = from; i < to; i++) {
          codes[i * q + j] = std::isnan(column[i]) ? -1 : static_cast<std::int32_t>(std::lower_bound(c.begin(), c.end(), column[i]) - c.begin());
        }
      }
    };
  });
}

// ---------------------------------------------------------------------------------------------------------------------
// The work, a part of the rows at a time

// Below this many rows, or trees times rows, the CPU is done before the GPU has its data
constexpr int FEWEST_ROWS = 1000;
constexpr std::int64_t LEAST_WORK = 20000000;
std::atomic<std::int64_t> least_work{LEAST_WORK};
// The rows of one call are chosen so that it takes about this long: the user can then stop the work, and a GPU that also draws the screen is not blocked for long
constexpr double SHORT_CALL = 0.05, LONG_CALL = 0.2;  // seconds
constexpr double FIRST_CALL = 1e8;                     // trees times rows
constexpr double MOST_BYTES = 1e9;                     // of the results of one call

struct Session {
  const bart_gpu_api& api;
  void* at;
  Session(const bart_gpu_api& a, void* s) : api(a), at(s) {}
  ~Session() {
    if (at != nullptr) {
      api.close(at);
    }
  }
  Session(const Session&) = delete;
  Session& operator=(const Session&) = delete;
};

// One call of the library, for count rows from first on
struct Call {
  const bart_gpu_api& api;
  void* session;
  const EncodedForest& forest;
  const std::int32_t* codes;
  int first, count;
  double* results;
};
struct Work {
  bool needs_double;
  double results_per_row;  // that ask gives
  double numbers_per_row;  // that the device needs for them
  bool own_room;           // the function makes room for the rows itself
  std::function<std::int32_t(const Call&)> ask;  // calls the library, and returns what it does
  std::function<void(const Call&)> use;          // takes the results
  std::function<std::int32_t(const bart_gpu_api&, void* session)> prepare = nullptr;
  bool all_rows = false;  // in one call
};

bool on_gpu(const ForestView& f, const double* x, int n, int num_threads, const Work& work) {
  const double trees = f.num_total_trees();
  if (cpu_only > 0 || in_block || forked()) {
    return false;
  }
  Gpu& g = gpu();
  const std::unique_lock<std::mutex> lock(g.busy, std::try_to_lock);
  if (!lock.owns_lock()) {
    return false;  // it works for another thread
  }
  const Device* device = chosen_device(g);
  if (device == nullptr) {
    return false;
  }
  g.used = true;
  if (n < FEWEST_ROWS || n * trees < static_cast<double>(least_work.load())) {
    g.status = "CPU (too few rows or trees to gain from the GPU)";
    return false;
  }
  if (work.needs_double && !device->is.has_double) {
    g.status = "CPU (" + device->is.name + " has no double precision, which this needs)";
    return false;
  }
  EncodedForest e;
  if (!encode_forest(f, e)) {
    g.status = "CPU (the trees have missing split values)";
    return false;
  }
  const std::size_t q = e.columns.size();
  const double number = device->is.has_double ? 8 : 4;
  const double forest_bytes = sizeof(bart_gpu_node) * static_cast<double>(e.nodes.size()) + number * e.values.size() + 8.0 * e.roots.size();
  const double room = std::min(MOST_BYTES, device->is.memory / 4);
  const double most = std::min(room / (number * work.numbers_per_row + 4.0 * q + 4.0 * f.num_trees), MOST_BYTES / (8 * work.results_per_row));
  if (forest_bytes > device->is.memory / 4 || most < BLOCK || (work.all_rows && most < n)) {
    g.status = "CPU (the memory of the GPU is too small for these trees)";
    return false;
  }
  const int max_rows = static_cast<int>(std::min<double>(n, most));
  const bart_gpu_forest forest{f.num_samples, f.num_trees, static_cast<std::int32_t>(q), static_cast<std::int64_t>(e.nodes.size()),
                               static_cast<std::int64_t>(e.values.size()), e.roots.data(), e.first_values.data(), e.nodes.data(), e.values.data()};
  const auto failed = [&]() {
    g.failed = true;
    g.status = "CPU (" + device->is.name + " failed: " + error_of(*g.api) + ")";
    return false;
  };
  const Session session(*g.api, g.api->open(device->index, &forest, work.own_room ? 0 : max_rows));
  if (session.at == nullptr || (work.prepare != nullptr && work.prepare(*g.api, session.at) != 0)) {
    return failed();
  }
  double rows = work.all_rows ? n : std::max<double>(BLOCK, FIRST_CALL / trees);
  std::vector<std::int32_t> codes;
  std::vector<double> results;
  for (int first = 0; first < n;) {
    const int count = static_cast<int>(std::min<double>({rows, static_cast<double>(max_rows), static_cast<double>(n - first)}));
    codes.resize(std::max(codes.size(), count * q));
    results.resize(std::max(results.size(), static_cast<std::size_t>(count * work.results_per_row)));
    if (q > 0) {
      encode_rows(e, x, n, first, count, num_threads, codes.data());
    }
    const auto start = std::chrono::steady_clock::now();
    const Call call{*g.api, session.at, e, codes.data(), first, count, results.data()};
    if (work.ask(call) != 0) {
      return failed();
    }
    const double seconds = std::chrono::duration<double>(std::chrono::steady_clock::now() - start).count();
    work.use(call);
    first += count;
    if (seconds < SHORT_CALL) {
      rows = std::min<double>(2 * rows, max_rows);
    } else if (seconds > LONG_CALL) {
      rows = std::max<double>(BLOCK, rows / 2);
    }
    check_for_interrupt();
  }
  g.status = description(device->is);
  return true;
}

// Where a quantile of G numbers is among them, as quantile_type7 has it: between the places at and next, by this share
struct Place {
  std::int32_t at, next;
  double share;
};
Place place_of_quantile(int G, double p) {
  if (p <= 0) {
    return {0, 0, 0};
  }
  if (p >= 1) {
    return {G - 1, G - 1, 0};
  }
  const double h = (G - 1) * p + 1;
  const int hf = static_cast<int>(std::floor(h));
  return h == hf ? Place{hf - 1, hf - 1, 0} : Place{hf - 1, hf, h - hf};
}

}  // namespace

CpuOnly::CpuOnly() { cpu_only++; }
CpuOnly::~CpuOnly() { cpu_only--; }

std::vector<GpuDevice> gpu_devices() {
  Gpu& g = gpu();
  const std::lock_guard<std::mutex> lock(g.busy);
  std::vector<GpuDevice> out;
  if (!forked()) {
    look_for_devices(g);
    for (const Device& d : g.devices) {
      out.push_back(d.is);
    }
  }
  return out;
}

bool use_gpu(const std::string& choice) {
  if (!choice.empty() && !is_choice(choice)) {
    return false;
  }
  Gpu& g = gpu();
  const std::lock_guard<std::mutex> lock(g.busy);
  g.choice = choice;
  g.failed = false;
  if (g.api == nullptr) {
    g.looked = false;  // the library may be there now
    g.no_library.clear();
  }
  g.used = false;
  return true;
}

void set_gpu_least_work(std::int64_t trees_times_rows) { least_work.store(trees_times_rows < 0 ? LEAST_WORK : trees_times_rows); }

std::string gpu_status() {
  Gpu& g = gpu();
  const std::lock_guard<std::mutex> lock(g.busy);
  if (!g.used && !forked()) {
    const Device* device = chosen_device(g);
    if (device != nullptr) {
      g.status = description(device->is) + ", not used yet";
    }
  }
  std::string line = g.status;
  std::replace(line.begin(), line.end(), '\n', ' ');
  return line;
}

bool gpu_may_help(int num_rows) {
  if (num_rows < FEWEST_ROWS || cpu_only > 0 || in_block || forked()) {
    return false;
  }
  Gpu& g = gpu();
  const std::unique_lock<std::mutex> lock(g.busy, std::try_to_lock);
  return lock.owns_lock() && chosen_device(g) != nullptr;
}

bool gpu_predict(const ForestView& f, const ResponseScale& scale, const double* x, int n, int num_threads, double* draws, double* mean) {
  const int G = f.num_samples;
  if (draws == nullptr && mean != nullptr && scale.classification) {
    Work means{true, 1, 1, false, [](const Call& c) { return c.api.mean_probabilities(c.session, c.codes, c.count, c.results); },
               [&](const Call& c) { std::copy(c.results, c.results + c.count, mean + c.first); }};
    if (on_gpu(f, x, n, num_threads, means)) {
      return true;
    }
  }
  const auto use = [&](const Call& c) {  // from here on as ForestEvaluator::evaluate
    parallel_blocks((c.count - 1) / BLOCK + 1, num_threads, [&]() {
      return [&](int b) {
        const int from = b * BLOCK, num = std::min(BLOCK, c.count - from);
        double at[BLOCK], totals[BLOCK] = {0};
        for (int g = 0; g < G; g++) {
          const double* sum = c.results + static_cast<std::size_t>(g) * c.count + from;
          std::copy(sum, sum + num, at);
          if (scale.classification) {
            kernels().normal_cdfs(at, at, num);
          } else {
            for (int i = 0; i < num; i++) {
              at[i] = scale.to_response(at[i]);
            }
          }
          for (int i = 0; i < num; i++) {
            totals[i] += at[i];
          }
          if (draws != nullptr) {
            std::copy(at, at + num, draws + static_cast<std::size_t>(g) * n + c.first + from);
          }
        }
        for (int i = 0; mean != nullptr && i < num; i++) {
          mean[c.first + from + i] = totals[i] / G;
        }
      };
    });
  };
  return on_gpu(f, x, n, num_threads,
                {false, static_cast<double>(G), static_cast<double>(G), false, [](const Call& c) { return c.api.tree_sums(c.session, c.codes, c.count, c.results); }, use});
}

namespace {

struct IntervalPlaces {
  Place low, high;
  std::int32_t at[4];
  IntervalPlaces(int G, double coverage) : low(place_of_quantile(G, (1 - coverage) / 2)), high(place_of_quantile(G, 1 - (1 - coverage) / 2)), at{low.at, low.next, high.at, high.next} {}
};
double between(double x0, double x1, const Place& place) { return place.at == place.next ? x0 : x0 + place.share * (x1 - x0); }

bart_gpu_response response_of(const ResponseScale& scale) { return {scale.classification ? 1 : 0, scale.y_min, scale.y_max - scale.y_min}; }

// The trees of several forests with the same samples as one forest: a sample has the trees of the first, then those of the second, and so on
ForestArrays joined(const std::vector<ForestView>& forests) {
  ForestArrays out;
  for (int g = 0; g < forests[0].num_samples; g++) {
    check_for_interrupt();
    for (const ForestView& f : forests) {
      const int first = g * f.num_trees, from = f.tree_start[first], to = f.tree_start[first + f.num_trees], shift = static_cast<int>(out.value.size()) - from;
      for (int m = 1; m <= f.num_trees; m++) {
        out.tree_start.push_back(f.tree_start[first + m] + shift);
      }
      out.split_attribute.insert(out.split_attribute.end(), f.split_attribute + from, f.split_attribute + to);
      out.value.insert(out.value.end(), f.value + from, f.value + to);
      out.left_child.insert(out.left_child.end(), f.left_child + from, f.left_child + to);
      out.missing_right.insert(out.missing_right.end(), f.missing_right + from, f.missing_right + to);
    }
  }
  return out;
}

constexpr int MOST_CLASSES = 16;  // of the kernels

bool fit_the_kernels(const ProbitClasses& c) {
  for (const ForestView& f : c.forests) {
    if (f.num_trees != c.forests[0].num_trees) {
      return false;
    }
  }
  return c.num_classes <= MOST_CLASSES;
}

bart_gpu_classes classes_of(const ProbitClasses& c) {
  return {static_cast<std::int32_t>(c.forests.size()), c.num_classes, c.normals.empty() ? 0 : c.num_normals, c.below, c.above, c.step, -1, 0};
}

std::function<std::int32_t(const bart_gpu_api&, void*)> normals_of(const ProbitClasses& c) {
  if (c.normals.empty()) {
    return nullptr;
  }
  return [&c](const bart_gpu_api& api, void* s) { return api.set_normals(s, c.normals.data(), static_cast<std::int64_t>(c.normals.size())); };
}

int position_of(const std::vector<int>& columns, int column) {
  const auto at = std::find(columns.begin(), columns.end(), column);
  return at == columns.end() ? -1 : static_cast<int>(at - columns.begin());
}
std::int32_t code_of(const std::vector<double>& cuts, double v) {
  return std::isnan(v) ? -1 : static_cast<std::int32_t>(std::lower_bound(cuts.begin(), cuts.end(), v) - cuts.begin());
}

}  // namespace

bool gpu_credible_intervals(const ForestView& f, const ResponseScale& scale, const double* x, int n, double coverage, int num_threads, double* intervals) {
  if (n == 0 || f.num_samples == 0) {
    return false;
  }
  const IntervalPlaces places(f.num_samples, coverage);
  return on_gpu(f, x, n, num_threads,
                {false, 4, static_cast<double>(f.num_samples) + 4, false,
                 [&](const Call& c) { return c.api.order_statistics(c.session, c.codes, c.count, places.at, c.results); },
                 [&](const Call& c) {
                   for (int i = 0; i < c.count; i++) {
                     // the response rises with the sum, so its order statistics are the responses of those of the sums
                     const double* four = c.results + 4 * static_cast<std::size_t>(i);
                     intervals[c.first + i] = between(scale.to_response(four[0]), scale.to_response(four[1]), places.low);
                     intervals[static_cast<std::size_t>(n) + c.first + i] = between(scale.to_response(four[2]), scale.to_response(four[3]), places.high);
                   }
                 }});
}

bool gpu_prediction_intervals(const ForestView& f, const ResponseScale& scale, const double* x, int n, const double* sigsqs, double coverage, int num_threads,
                              double* intervals) {
  const double p[2] = {(1 - coverage) / 2, 1 - (1 - coverage) / 2};
  if (n == 0 || f.num_samples == 0 || scale.classification || !(p[0] > 0 && p[1] < 1)) {
    return false;
  }
  const double start[2] = {normal_quantile(p[0]), normal_quantile(p[1])};
  std::vector<double> precisions(f.num_samples);
  for (int g = 0; g < f.num_samples; g++) {
    precisions[g] = 1 / std::max(std::sqrt(sigsqs[g]), 1e-150);
  }
  const bart_gpu_response response = response_of(scale);
  return on_gpu(f, x, n, num_threads,
                {true, 2, static_cast<double>(f.num_samples) + 2, true,
                 [&](const Call& c) { return c.api.prediction_intervals(c.session, c.codes, c.count, &response, precisions.data(), p, start, c.results); },
                 [&](const Call& c) {
                   std::copy(c.results, c.results + c.count, intervals + c.first);
                   std::copy(c.results + c.count, c.results + 2 * static_cast<std::size_t>(c.count), intervals + static_cast<std::size_t>(n) + c.first);
                 }});
}

bool gpu_class_probabilities(const ProbitClasses& c, const double* x, int n, int num_threads, double* draws, double* mean) {
  if (!fit_the_kernels(c)) {
    return false;
  }
  const ForestArrays all = joined(c.forests);
  const ForestView& f = c.forests[0];
  const ForestView view{f.num_samples, f.num_trees * static_cast<int>(c.forests.size()), f.p, all.tree_start.data(), all.split_attribute.data(), all.value.data(),
                        all.left_child.data(), all.missing_right.data()};
  const bart_gpu_classes classes = classes_of(c);
  const double parts = f.num_samples / 25.0 + 1;  // of the samples, one per thread (kernels.h)
  const double K = c.num_classes, cells = draws != nullptr ? K * f.num_samples : 0;
  return on_gpu(view, x, n, num_threads,
                {true, K + cells, K + cells + parts * (K + 0.5 * view.num_trees), true,
                 [&](const Call& call) {
                   return call.api.class_probabilities(call.session, call.codes, call.count, &classes, call.results,
                                                       draws == nullptr ? nullptr : call.results + static_cast<std::size_t>(call.count) * c.num_classes, nullptr);
                 },
                 [&](const Call& call) {
                   const std::size_t count = call.count, G = f.num_samples;
                   const double* from = call.results;
                   for (int k = 0; k < c.num_classes; k++, from += count) {
                     if (mean != nullptr) {
                       std::copy(from, from + count, mean + static_cast<std::size_t>(c.column_class[k]) * n + call.first);
                     }
                   }
                   for (int k = 0; draws != nullptr && k < c.num_classes; k++) {
                     for (std::size_t g = 0; g < G; g++, from += count) {
                       std::copy(from, from + count, draws + n * (g + G * c.column_class[k]) + call.first);
                     }
                   }
                 },
                 normals_of(c)});
}

bool gpu_class_partial_dependence(const ProbitClasses& c, const double* x, int n, int column, const std::vector<double>& values, int num_threads, double* out) {
  if (!fit_the_kernels(c)) {
    return false;
  }
  const ForestArrays all = joined(c.forests);
  const ForestView& f = c.forests[0];
  const ForestView view{f.num_samples, f.num_trees * static_cast<int>(c.forests.size()), f.p, all.tree_start.data(), all.split_attribute.data(), all.value.data(),
                        all.left_child.data(), all.missing_right.data()};
  const std::size_t V = values.size(), G = f.num_samples, K = c.num_classes, cells = G * K;
  std::vector<double> sums(cells * V, 0.0), part(cells);
  const bool done = on_gpu(view, x, n, num_threads,
                           {true, 1, static_cast<double>(cells) + (f.num_samples / 25.0 + 1) * (static_cast<double>(K) + 0.5 * view.num_trees), true,
                            [&](const Call& call) {
                              bart_gpu_classes classes = classes_of(c);
                              classes.column = position_of(call.forest.columns, column);
                              for (std::size_t v = 0; v < V; v++) {
                                if (classes.column >= 0) {
                                  classes.code = code_of(call.forest.cuts[classes.column], values[v]);
                                }
                                if (classes.column >= 0 || v == 0) {  // else no tree splits on it, and all values give the same
                                  const std::int32_t status = call.api.class_probabilities(call.session, call.codes, call.count, &classes, nullptr, nullptr, part.data());
                                  if (status != 0) {
                                    return status;
                                  }
                                }
                                for (std::size_t j = 0; j < cells; j++) {
                                  sums[v * cells + j] += part[j];
                                }
                              }
                              return std::int32_t{0};
                            },
                            [](const Call&) {}, normals_of(c)});
  for (std::size_t v = 0; done && v < V; v++) {
    for (std::size_t k = 0; k < K; k++) {
      for (std::size_t g = 0; g < G; g++) {
        out[v + V * (g + G * c.column_class[k])] = sums[v * cells + k * G + g] / n;
      }
    }
  }
  return done;
}

bool gpu_effects(const ForestView& f, const ResponseScale& scale, const double* x_0, const double* x_1, int n, double coverage, int num_threads, const EffectSummaries& out) {
  const int G = f.num_samples;
  if (n == 0 || G < 2) {
    return false;
  }
  const IntervalPlaces places(G, coverage);
  const bart_gpu_response response = response_of(scale);
  std::vector<std::int32_t> codes_1;
  return on_gpu(f, x_0, n, num_threads,
                {true, static_cast<double>(G) + 10, 4.0 * G + 10, true,
                 [&](const Call& c) {
                   codes_1.resize(c.count * c.forest.columns.size());
                   if (!codes_1.empty()) {
                     encode_rows(c.forest, x_1, n, c.first, c.count, num_threads, codes_1.data());
                   }
                   return c.api.effects(c.session, c.codes, codes_1.data(), c.count, &response, places.at, c.results, c.results + static_cast<std::size_t>(c.count) * G);
                 },
                 [&](const Call& c) {
                   const std::size_t count = c.count;
                   parallel_blocks(G, num_threads, [&]() {
                     return [&](int g) { std::copy(c.results + g * count, c.results + (g + 1) * count, out.draws + static_cast<std::size_t>(g) * n + c.first); };
                   });
                   for (std::size_t i = 0; i < count; i++) {
                     const double* v = c.results + count * G + 10 * i;
                     const std::size_t to = c.first + i;
                     out.mean[to] = v[0];
                     out.sd[to] = v[1];
                     out.lower[to] = between(v[2], v[3], places.low);
                     out.upper[to] = between(v[4], v[5], places.high);
                     out.mean_0[to] = v[6];
                     out.sd_0[to] = v[7];
                     out.mean_1[to] = v[8];
                     out.sd_1[to] = v[9];
                   }
                 }});
}

bool gpu_leaf_weights(const ForestView& f, const double* x, int n, const double* x_star, int n_star, const std::vector<int>& trees, const std::vector<double>& counts,
                      int num_threads, double* weights) {
  for (int k = 0; k < f.num_total_trees(); k++) {
    if (f.tree_start[k + 1] - f.tree_start[k] > 65535) {
      return false;  // the kernels number the leaves with 16 bits
    }
  }
  if (n_star == 0 || trees.empty()) {
    return false;
  }
  const std::vector<std::int32_t> list(trees.begin(), trees.end());
  std::vector<double> sums(static_cast<std::size_t>(n) * n_star, 0.0), part(sums.size());
  // some trees at a time, so that a call is short
  const bool done = on_gpu(f, x, n, num_threads,
                           {true, 1, static_cast<double>(n_star) + 256 * (1 + static_cast<double>(n_star) / n), true,
                            [&](const Call& c) {
                              std::vector<std::int32_t> codes_star(static_cast<std::size_t>(n_star) * c.forest.columns.size());
                              if (!codes_star.empty()) {
                                encode_rows(c.forest, x_star, n_star, 0, n_star, num_threads, codes_star.data());
                              }
                              return c.api.leaf_weights(c.session, c.codes, c.count, codes_star.data(), n_star, list.data(), counts.data(), static_cast<std::int32_t>(list.size()),
                                                        part.data());
                            },
                            [&](const Call&) { sums.swap(part); }, nullptr, true});
  if (done) {
    std::copy(sums.begin(), sums.end(), weights);
  }
  return done;
}

}  // namespace bart
