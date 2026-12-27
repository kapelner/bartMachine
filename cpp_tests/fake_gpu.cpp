// A GPU library whose devices are the CPU, for test_gpu.cpp: the code of gpu/trees.h, without AdaptiveCpp or a GPU.
//   FAKE_GPUS   the devices, as vendor:backend:has_double[:integrated],..., read once   (say "intel:opencl:0,nvidia:cuda:1")
//   FAKE_FAILS  the call that fails, from 1 on; without it none does
#include "../gpu/rows.h"

#include <algorithm>
#include <cmath>
#include <cstdlib>
#include <cstring>
#include <sstream>
#include <string>
#include <vector>

#ifdef _WIN32
#define FAKE_EXPORT extern "C" __declspec(dllexport)
#else
#define FAKE_EXPORT extern "C" __attribute__((visibility("default")))
#endif

namespace {

std::string error;
int calls = 0, all_calls = 0;

struct Session {
  bool has_double;
  int num_samples, num_trees, num_columns, max_rows;
  std::vector<int32_t> roots, first_values, leaves;
  std::vector<bart_gpu_node> nodes;
  std::vector<double> doubles;
  std::vector<float> floats;
  std::vector<double> normals{}, table{};
};

std::vector<bart_gpu_device> read_devices() {
  std::vector<bart_gpu_device> out;
  const char* text = std::getenv("FAKE_GPUS");
  std::istringstream all(text == nullptr ? "" : text);
  for (std::string one; std::getline(all, one, ',');) {
    std::istringstream parts(one);
    std::string vendor, backend, has_double, integrated;
    std::getline(parts, vendor, ':');
    std::getline(parts, backend, ':');
    std::getline(parts, has_double, ':');
    std::getline(parts, integrated, ':');
    bart_gpu_device d;
    std::memset(&d, 0, sizeof d);
    std::strcpy(d.name, ("fake " + vendor + " " + backend).c_str());
    std::strcpy(d.vendor, vendor.c_str());
    std::strcpy(d.backend, backend.c_str());
    d.has_double = has_double == "1";
    d.integrated = integrated == "1";
    d.memory = 1LL << 32;
    out.push_back(d);
  }
  return out;
}

const std::vector<bart_gpu_device>& devices() {
  static const std::vector<bart_gpu_device> all = read_devices();
  return all;
}

bool fails() {
  const char* at = std::getenv("FAKE_FAILS");
  error = "it was told to fail";
  all_calls++;
  return ++calls == (at == nullptr ? 0 : std::atoi(at));
}

// f(trees, scratch): for every type of number
template <class F>
void with_trees(Session& s, F f) {
  if (s.has_double) {
    std::vector<double> scratch(s.num_samples);
    f(bart_gpu::Trees<double>{s.num_samples, s.num_trees, s.num_columns, s.roots.data(), s.first_values.data(), s.nodes.data(), s.doubles.data()}, scratch.data());
  } else {
    std::vector<float> scratch(s.num_samples);
    f(bart_gpu::Trees<float>{s.num_samples, s.num_trees, s.num_columns, s.roots.data(), s.first_values.data(), s.nodes.data(), s.floats.data()}, scratch.data());
  }
}

int32_t num_devices() { return static_cast<int32_t>(devices().size()); }
int32_t device(int32_t i, bart_gpu_device* out) {
  *out = devices()[i];
  return 0;
}
void* open(int32_t i, const bart_gpu_forest* f, int32_t max_rows) {
  calls = 0;
  return new Session{devices()[i].has_double != 0, f->num_samples, f->num_trees, f->num_columns, max_rows,
                     std::vector<int32_t>(f->roots, f->roots + static_cast<std::size_t>(f->num_samples) * f->num_trees),
                     std::vector<int32_t>(f->first_values, f->first_values + static_cast<std::size_t>(f->num_samples) * f->num_trees), std::vector<int32_t>(f->num_trees),
                     std::vector<bart_gpu_node>(f->nodes, f->nodes + f->num_nodes), std::vector<double>(f->values, f->values + f->num_values),
                     std::vector<float>(f->values, f->values + f->num_values)};
}
void close(void* s) { delete static_cast<Session*>(s); }

int32_t tree_sums(void* at, const int32_t* codes, int32_t n, double* sums) {
  Session& s = *static_cast<Session*>(at);
  if (n > s.max_rows || fails()) {
    return 1;
  }
  with_trees(s, [&](const auto& trees, auto*) {
    for (int i = 0; i < n; i++) {
      for (int g = 0; g < s.num_samples; g++) {
        sums[static_cast<std::size_t>(g) * n + i] = tree_sum(trees, codes + static_cast<std::size_t>(i) * s.num_columns, g, s.leaves.data(), 1);
      }
    }
  });
  return 0;
}

// f(trees, session) if the device has double and does not fail
template <class F>
int32_t with_doubles(void* at, F f) {
  Session& s = *static_cast<Session*>(at);
  if (!s.has_double || fails()) {
    return 1;
  }
  if (s.table.empty()) {
    s.table.resize(static_cast<std::size_t>(bart_gpu::TABLE_POINTS) * bart_gpu::TABLE_TERMS);
    bart_gpu::fill_table(s.table.data());
  }
  f(bart_gpu::Trees<double>{s.num_samples, s.num_trees, s.num_columns, s.roots.data(), s.first_values.data(), s.nodes.data(), s.doubles.data()}, s);
  return 0;
}
bart_gpu::Response response_of(const bart_gpu_response* r) { return {r->classification, r->y_min, r->y_range}; }

int32_t mean_probabilities(void* at, const int32_t* codes, int32_t n, double* means) {
  return with_doubles(at, [&](const auto& trees, Session& s) {
    for (int i = 0; i < n; i++) {
      means[i] = mean_probability(trees, s.table.data(), codes + static_cast<std::size_t>(i) * s.num_columns, s.leaves.data(), 1);
    }
  });
}

int32_t set_normals(void* at, const double* normals, int64_t size) {
  static_cast<Session*>(at)->normals.assign(normals, normals + size);
  return 0;
}

int32_t class_probabilities(void* at, const int32_t* codes, int32_t n, const bart_gpu_classes* c, double* means, double* draws, double* sums) {
  return with_doubles(at, [&](const auto& trees, Session& s) {
    const std::size_t rows = n, cells = static_cast<std::size_t>(s.num_samples) * c->num_classes;
    std::vector<double> mean(rows * c->num_classes), all(rows * cells);
    const bart_gpu::Classes classes{c->num_utilities, c->num_classes, c->num_normals, c->below, c->above, c->step, c->column, c->code};
    std::vector<int32_t> leaves(s.num_trees);
    for (std::size_t i = 0; i < rows; i++) {
      for (int from = 0; from < s.num_samples; from += 25) {  // as the kernel, in parts, and for a known and for any number of classes
        std::vector<double> total(c->num_classes);
        const auto part = i % 2 == 0 && c->num_classes == 4 ? bart_gpu::class_probabilities<4> : bart_gpu::class_probabilities<0>;
        part(trees, s.table.data(), s.normals.data(), classes, from, std::min(from + 25, s.num_samples), codes + i * s.num_columns, leaves.data(), 1, total.data(), all.data() + i, n);
        for (int k = 0; k < c->num_classes; k++) {
          mean[k * rows + i] += total[k] / s.num_samples;
        }
      }
    }
    if (means != nullptr) {
      std::copy(mean.begin(), mean.end(), means);
    }
    if (draws != nullptr) {
      std::copy(all.begin(), all.end(), draws);
    }
    for (std::size_t j = 0; sums != nullptr && j < cells; j++) {
      sums[j] = 0;
      for (std::size_t i = 0; i < rows; i++) {
        sums[j] += all[j * rows + i];
      }
    }
  });
}

int32_t prediction_intervals(void* at, const int32_t* codes, int32_t n, const bart_gpu_response* r, const double* precisions, const double* p, const double* start, double* ends) {
  return with_doubles(at, [&](const auto& trees, Session& s) {
    bart_gpu::Tails tails;
    double mean_variance = 0;
    for (int e = 0; e < 2; e++) {
      tails.p[e] = p[e];
      tails.start[e] = start[e];
      tails.density[e] = std::exp(-0.5 * start[e] * start[e]) * 0.39894228040143267794;
    }
    for (int g = 0; g < s.num_samples; g++) {
      mean_variance += 1 / (precisions[g] * precisions[g]) / s.num_samples;
    }
    std::vector<double> draws(s.num_samples);
    for (int i = 0; i < n; i++) {
      double two[2];
      prediction_interval(trees, s.table.data(), response_of(r), precisions, mean_variance, tails, codes + static_cast<std::size_t>(i) * s.num_columns, s.leaves.data(), draws.data(), 1,
                          two);
      ends[i] = two[0];
      ends[static_cast<std::size_t>(n) + i] = two[1];
    }
  });
}

int32_t effects(void* at, const int32_t* codes_0, const int32_t* codes_1, int32_t n, const bart_gpu_response* r, const int32_t* places, double* draws, double* summaries) {
  return with_doubles(at, [&](const auto& trees, Session& s) {
    std::vector<int32_t> leaves(static_cast<std::size_t>(s.num_trees) * n);
    std::vector<int32_t> leaves_1 = leaves;
    std::vector<double> draws_0(static_cast<std::size_t>(s.num_samples) * n), sorted(s.num_samples);
    std::vector<double> draws_1 = draws_0;
    for (int i = 0; i < n; i++) {
      const std::size_t row = static_cast<std::size_t>(i) * s.num_columns;
      effect_summary(trees, s.table.data(), response_of(r), codes_0 + row, codes_1 + row, places, leaves.data() + i, leaves_1.data() + i, draws_0.data() + i, draws_1.data() + i,
                     draws + i, sorted.data(), n, summaries + static_cast<std::size_t>(i) * bart_gpu::EFFECT_NUMBERS);
    }
  });
}

int32_t leaf_weights(void* at, const int32_t* codes, int32_t n, const int32_t* codes_star, int32_t n_star, const int32_t* list, const double* counts, int32_t num, double* weights) {
  return with_doubles(at, [&](const auto& trees, Session& s) {
    const auto leaves_of = [&](const int32_t* c, int rows) {
      std::vector<uint16_t> out(static_cast<std::size_t>(rows) * num);
      for (int r = 0; r < num; r++) {
        for (int i = 0; i < rows; i++) {
          int32_t l;
          walked_value(trees, c + static_cast<std::size_t>(i) * s.num_columns, list[r], &l, -1, 0);
          out[static_cast<std::size_t>(r) * rows + i] = static_cast<uint16_t>(l);
        }
      }
      return out;
    };
    const std::vector<uint16_t> leaf = leaves_of(codes, n), leaf_star = leaves_of(codes_star, n_star);
    std::vector<int32_t> first(num);
    std::vector<double> of_leaf;
    for (int r = 0; r < num; r++) {
      std::vector<double> size(1 << 16);
      const uint16_t* l = leaf.data() + static_cast<std::size_t>(r) * n;
      for (int i = 0; i < n; i++) {
        size[l[i]]++;
      }
      first[r] = static_cast<int32_t>(of_leaf.size());
      for (int k = 0; k <= *std::max_element(l, l + n); k++) {
        of_leaf.push_back(counts[r] / size[k]);
      }
      of_leaf.resize(of_leaf.size() + 256);  // leaves that only new rows reach
    }
    for (int i = 0; i < n; i++) {
      for (int j = 0; j < n_star; j++) {
        weights[static_cast<std::size_t>(i) * n_star + j] = bart_gpu::pair_weight(0, leaf.data() + i, n, leaf_star.data() + j, n_star, num, first.data(), of_leaf.data());
      }
    }
  });
}

int32_t order_statistics(void* at, const int32_t* codes, int32_t n, const int32_t* places, double* out) {
  Session& s = *static_cast<Session*>(at);
  if (n > s.max_rows || fails()) {
    return 1;
  }
  with_trees(s, [&](const auto& trees, auto* scratch) {
    for (int i = 0; i < n; i++) {
      for (int g = 0; g < s.num_samples; g++) {
        scratch[g] = tree_sum(trees, codes + static_cast<std::size_t>(i) * s.num_columns, g, s.leaves.data(), 1);
      }
      auto* four = scratch;  // for its type
      std::vector<std::remove_pointer_t<decltype(four)>> values(4);
      bart_gpu::values_at(scratch, s.num_samples, places, values.data());
      std::copy(values.begin(), values.end(), out + static_cast<std::size_t>(i) * 4);
    }
  });
  return 0;
}

const char* last_error() { return error.c_str(); }

const bart_gpu_api API{BART_GPU_API_VERSION, num_devices, device, open, close, tree_sums, mean_probabilities, order_statistics, last_error, set_normals,
                       class_probabilities, prediction_intervals, effects, leaf_weights};

}  // namespace

FAKE_EXPORT const bart_gpu_api* bart_gpu_get_api(void) { return &API; }

// how often a GPU was asked for results: for tests through other languages, which cannot see gpu_status()
FAKE_EXPORT int32_t fake_gpu_calls(void) { return all_calls; }
