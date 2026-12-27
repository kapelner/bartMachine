// Prediction on a GPU against the CPU's, and the ways back to the CPU, with the fake library fake_gpu.cpp. The hidden
// test [real] does the comparisons on the GPUs of this machine, and [speed] times them: BARTMACHINE_GPU_LIBRARY=<that of gpu/build.sh> test_gpu "[real]"
#include "bart_core.h"

#include "bart_forest.h"
#include "bart_gpu.h"
#include "bart_math.h"
#include "bart_multiclass.h"
#include "bart_multinomial.h"
#include "bart_rng.h"
#include "bart_summaries.h"
#include "bart_wrappers.h"

#include "../gpu/trees.h"
#include "catch_amalgamated.hpp"

#include <algorithm>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <functional>

namespace {

void set_variable(const char* name, const std::string& value) {
#ifdef _WIN32
  _putenv_s(name, value.c_str());
#else
  value.empty() ? unsetenv(name) : setenv(name, value.c_str(), 1);
#endif
}

struct Forest {
  bart::ForestArrays a;
  int num_trees, num_samples, p;
  bart::ForestView view() const {
    return {num_samples, num_trees, p, a.tree_start.data(), a.split_attribute.data(), a.value.data(), a.left_child.data(), a.missing_right.data()};
  }
};

// Random trees in breadth-first order; the split values are few, so that records fall on them. chain: only the last daughter is split, so trees are deep
Forest random_forest(bart::Rng& rng, int num_samples, int num_trees, int p, double split_prob, int max_nodes, bool chain = false) {
  Forest f;
  f.num_trees = num_trees;
  f.num_samples = num_samples;
  f.p = p;
  for (int k = 0; k < num_trees * num_samples; k++) {
    int size = 1;
    for (int i = 0; i < size; i++) {
      const bool split = size + 2 <= max_nodes && (chain ? i == size - 1 : rng.uniform() < split_prob);
      f.a.split_attribute.push_back(split ? static_cast<int>(rng.uniform() * p) : -1);
      f.a.value.push_back(split ? (chain ? -3.0 : std::round(8 * rng.gaussian()) / 8) : rng.gaussian() / std::sqrt(num_trees));
      f.a.left_child.push_back(split ? size : -1);
      f.a.missing_right.push_back(split && (chain || rng.uniform() < 0.5));
      size += split ? 2 : 0;
    }
    f.a.tree_start.push_back(static_cast<int>(f.a.value.size()));
  }
  f.view().validate(f.a.value.size(), f.a.tree_start.size());
  return f;
}

// as in fitted models: most trees keep their splits from one sample to the next, and change their leaf values
Forest fitted_like(bart::Rng& rng, int num_samples, int num_trees, int p) {
  const int versions = num_samples / 10;
  const Forest f = random_forest(rng, versions, num_trees, p, 0.45, 15);
  Forest out;
  out.num_samples = num_samples, out.num_trees = num_trees, out.p = p;
  for (int g = 0; g < num_samples; g++) {
    for (int m = 0; m < num_trees; m++) {
      const int k = std::min(versions - 1, (g + m) / 10) * num_trees + m;
      for (int i = f.a.tree_start[k]; i < f.a.tree_start[k + 1]; i++) {
        out.a.split_attribute.push_back(f.a.split_attribute[i]);
        out.a.value.push_back(f.a.split_attribute[i] < 0 ? rng.gaussian() / 7 : f.a.value[i]);
        out.a.left_child.push_back(f.a.left_child[i]);
        out.a.missing_right.push_back(f.a.missing_right[i]);
      }
      out.a.tree_start.push_back(static_cast<int>(out.a.value.size()));
    }
  }
  return out;
}

std::vector<double> random_rows(bart::Rng& rng, int n, int p) {
  std::vector<double> x(static_cast<std::size_t>(n) * p);
  for (double& v : x) {
    v = rng.uniform() < 0.05 ? bart::NaN : rng.uniform() < 0.3 ? std::round(8 * rng.gaussian()) / 8 : rng.gaussian();
  }
  return x;
}

struct Results {
  std::vector<double> draws, mean, intervals;
  std::string status;  // after each of the three
};
Results results(const Forest& f, const bart::ResponseScale& scale, const std::vector<double>& x, int n, double coverage = 0.95) {
  Results r;
  r.draws.resize(static_cast<std::size_t>(n) * f.num_samples);
  r.mean.resize(n);
  r.intervals.resize(2 * static_cast<std::size_t>(n));
  bart::predict(f.view(), scale, x.data(), n, 2, r.draws.data(), nullptr);
  r.status = bart::gpu_status();
  bart::predict(f.view(), scale, x.data(), n, 2, nullptr, r.mean.data());
  r.status += "|" + bart::gpu_status();
  bart::forest_credible_intervals(f.view(), scale, x.data(), n, coverage, 2, r.intervals.data());
  r.status += "|" + bart::gpu_status();
  return r;
}

double max_difference(const std::vector<double>& a, const std::vector<double>& b) {
  double most = 0;
  for (std::size_t i = 0; i < a.size(); i++) {
    const double d = std::fabs(a[i] - b[i]);
    most = d <= most ? most : d;  // keeps NaN
  }
  return most;
}
bool same_bits(const std::vector<double>& a, const std::vector<double>& b) { return a.size() == b.size() && std::memcmp(a.data(), b.data(), a.size() * sizeof(double)) == 0; }

const bart::ResponseScale REGRESSION{false, -3, 12}, CLASSIFICATION{true, 0, 1};

struct Fake {
  explicit Fake(const std::string& devices, const std::string& fails = "") {
    set_variable("BARTMACHINE_GPU_LIBRARY", FAKE_GPU_LIBRARY);
    set_variable("FAKE_GPUS", devices);
    set_variable("FAKE_FAILS", fails);
  }
  ~Fake() {
    set_variable("FAKE_FAILS", "");
    set_variable("BARTMACHINE_GPU", "");
    bart::use_gpu("off");
  }
};

// Every comparison of a device that is in use with the CPU
void compare_with_cpu(const std::string& choice, const std::string& name, bool has_double, int n, const std::vector<double>& coverages = {0.95}) {
  bart::set_gpu_least_work(0);
  bart::Rng rng(7);
  const std::vector<double> x = random_rows(rng, n, 6);
  for (const Forest& f : {random_forest(rng, 101, 20, 6, 0.6, 31), random_forest(rng, 12, 4, 6, 0, 181, true), random_forest(rng, 1, 1000, 6, 0.4, 9), fitted_like(rng, 150, 20, 6)}) {
    for (const bart::ResponseScale& scale : {REGRESSION, CLASSIFICATION}) {
      for (double coverage : coverages) {
        CAPTURE(name, f.num_samples, scale.classification, coverage);
        REQUIRE(bart::use_gpu("off"));
        const Results cpu = results(f, scale, x, n, coverage);
        REQUIRE(cpu.status.find(name) == std::string::npos);
        REQUIRE(bart::use_gpu(choice));
        const Results gpu = results(f, scale, x, n, coverage);
        // the mean of regression is that of the merged trees, which may be too few for the GPU
        INFO(gpu.status);
        REQUIRE(gpu.status.find(name) == 0);
        REQUIRE(gpu.status.rfind(name) > gpu.status.rfind('|'));
        if (has_double) {
          CHECK(same_bits(cpu.draws, gpu.draws));
          if (!scale.classification) {
            CHECK(same_bits(cpu.mean, gpu.mean));
            CHECK(same_bits(cpu.intervals, gpu.intervals));
          }
          CHECK(max_difference(cpu.mean, gpu.mean) < 1e-15);
          CHECK(max_difference(cpu.intervals, gpu.intervals) < 1e-15);
        } else {
          const double tolerance = scale.classification ? 5e-6 : 15 * 5e-6;
          CHECK(max_difference(cpu.draws, gpu.draws) < tolerance);
          CHECK(max_difference(cpu.mean, gpu.mean) < tolerance);
          CHECK(max_difference(cpu.intervals, gpu.intervals) < tolerance);
        }
      }
    }
  }
  bart::set_gpu_least_work(-1);
}

// ---- What needs double precision beyond the sums of the trees. A feature gives its numbers with whatever use_gpu() has chosen

struct Feature {
  std::string name;
  double tolerance;  // 0: the same bits
  std::function<std::vector<double>()> run;
};

// Models of these sizes and the features on them; keeps what the features refer to
struct Features {
  Forest f, projection;
  std::vector<Forest> classes;
  std::vector<bart::ForestView> class_views;
  std::vector<double> x, x_1, x_projection, sigsqs, covariances;
  std::vector<int> class_of_forest;
  std::vector<Feature> all;

  Features(int G, int T, int n_classes, int n_intervals, int n_projection, int n_effects, int threads) {
    bart::Rng rng(12);
    const int p = 6, K = 4;
    f = fitted_like(rng, G, T, p);
    projection = fitted_like(rng, G, T, p);
    for (int k = 0; k < K; k++) {
      classes.push_back(fitted_like(rng, G, T, p));
      class_of_forest.push_back((k + 1) % K);
    }
    for (const Forest& c : classes) {
      class_views.push_back(c.view());
    }
    const int n = std::max({n_classes, n_intervals, n_effects});
    x = random_rows(rng, n, p);
    x_projection = random_rows(rng, n_projection, p);
    for (int g = 0; g < G; g++) {
      sigsqs.push_back(1 + rng.uniform());
      for (double v : {1.0, 0.3, 0.1, 0.3, 1.2, 0.2, 0.1, 0.2, 0.9}) {
        covariances.push_back(v);
      }
    }
    const auto first_rows = [this, n, p](int m) {
      std::vector<double> out;
      for (int j = 0; j < p; j++) {
        out.insert(out.end(), x.begin() + static_cast<std::ptrdiff_t>(j) * n, x.begin() + static_cast<std::ptrdiff_t>(j) * n + m);
      }
      return out;
    };
    const auto probabilities = [=](bool full, bool keep_draws) {
      const std::vector<bart::ForestView> views(class_views.begin(), class_views.end() - (full ? 1 : 0));
      std::vector<double> mean(static_cast<std::size_t>(n_classes) * K), draws(keep_draws ? mean.size() * G : 0);
      const int to[] = {1, 2, 0, 3};
      bart::multinomial_probabilities(views, full ? covariances.data() : nullptr, K, first_rows(n_classes).data(), n_classes, 500, threads, keep_draws ? draws.data() : nullptr, mean.data(), to);
      mean.insert(mean.end(), draws.begin(), draws.end());
      return mean;
    };
    const auto class_dependence = [=](bool full) {
      bart::MulticlassView view{full ? bart::MulticlassMethod::probit : bart::MulticlassMethod::probit_independent, K, class_views, class_of_forest.data(), 0, full ? covariances.data() : nullptr};
      if (full) {
        view.forests.pop_back();
      }
      return bart::multiclass_partial_dependence(view, first_rows(n_classes).data(), n_classes, 1, {-1, 0, 0.5, 1}, 500, threads);
    };
    all = {{"class probabilities", 1e-12, [=] { return probabilities(false, false); }},
           {"their draws", 1e-12, [=] { return probabilities(false, true); }},
           {"class probabilities, correlated", 1e-12, [=] { return probabilities(true, false); }},
           {"class partial dependence", 1e-12, [=] { return class_dependence(false); }},
           {"the same, correlated", 1e-12, [=] { return class_dependence(true); }},
           {"effects and their summaries", 1e-12,
            [=] {
              const std::vector<double> x_0 = first_rows(n_effects);
              std::vector<double> x_1 = x_0;
              std::fill(x_1.begin() + 2 * static_cast<std::ptrdiff_t>(n_effects), x_1.begin() + 3 * static_cast<std::ptrdiff_t>(n_effects), 1.0);
              std::vector<double> draws(static_cast<std::size_t>(n_effects) * G), numbers(8 * static_cast<std::size_t>(n_effects));
              const auto at = [&](int k) { return numbers.data() + static_cast<std::size_t>(k) * n_effects; };
              if (!bart::gpu_effects(f.view(), REGRESSION, x_0.data(), x_1.data(), n_effects, 0.95, threads, {draws.data(), at(0), at(1), at(2), at(3), at(4), at(5), at(6), at(7)})) {
                std::vector<double> f_0(draws.size()), f_1(draws.size());
                bart::predict(f.view(), REGRESSION, x_0.data(), n_effects, threads, f_0.data(), nullptr);
                bart::predict(f.view(), REGRESSION, x_1.data(), n_effects, threads, f_1.data(), nullptr);
                const bart::CausalEffects e = bart::effects_from_draws(f_0, f_1, n_effects, G, 0.95, threads);
                draws = e.cate_draws;
                numbers.clear();
                for (const auto* v : {&e.cate.mean, &e.cate.sd, &e.cate.lower, &e.cate.upper, &e.mu_0, &e.sd_0, &e.mu_1, &e.sd_1}) {
                  numbers.insert(numbers.end(), v->begin(), v->end());
                }
              }
              numbers.push_back(draws[7]);
              numbers.push_back(draws.back());
              return numbers;
            }},
           {"prediction intervals", 1e-7,
            [=] {
              std::vector<double> out(2 * static_cast<std::size_t>(n_intervals));
              bart::forest_prediction_intervals(f.view(), REGRESSION, first_rows(n_intervals).data(), n_intervals, sigsqs.data(), 0.95, 0, 1, threads, out.data());
              return out;
            }},
           {"projection weights", 0,
            [=] { return bart::projection_weights(projection.view(), x_projection.data(), n_projection, x_projection.data(), n_projection, threads); }}};
  }
  Features(const Features&) = delete;
};

void compare_features(const std::string& choice, const std::string& name, const Features& features) {
  bart::set_gpu_least_work(0);
  for (const Feature& feature : features.all) {
    CAPTURE(name, feature.name);
    REQUIRE(bart::use_gpu("off"));
    const std::vector<double> cpu = feature.run();
    REQUIRE(bart::use_gpu(choice));
    const std::vector<double> gpu = feature.run();
    INFO(bart::gpu_status());
    CHECK(bart::gpu_status().find(name + " (") == 0);
    REQUIRE(cpu.size() == gpu.size());
    if (feature.tolerance == 0) {
      CHECK(same_bits(cpu, gpu));
    }
    CHECK(max_difference(cpu, gpu) <= feature.tolerance);
  }
  bart::set_gpu_least_work(-1);
}

}  // namespace

// First, as the library stays loaded once it was found
TEST_CASE("without a choice or without the library the CPU predicts") {
  bart::Rng rng(1);
  const Forest f = random_forest(rng, 100, 50, 4, 0.6, 15);
  const std::vector<double> x = random_rows(rng, 5000, 4);
  set_variable("BARTMACHINE_GPU", "");
  const Results cpu = results(f, REGRESSION, x, 5000);
  CHECK(cpu.status.find("CPU (no GPU was asked for)") == 0);
  set_variable("BARTMACHINE_GPU_LIBRARY", "/no/such/library.so");
  set_variable("BARTMACHINE_GPU", "auto");
  const Results without = results(f, REGRESSION, x, 5000);
  CHECK(without.status.find("CPU (the GPU library could not be loaded") == 0);
  CHECK(bart::gpu_devices().empty());
  CHECK(same_bits(cpu.draws, without.draws));
  CHECK(same_bits(cpu.mean, without.mean));
  CHECK(same_bits(cpu.intervals, without.intervals));
  set_variable("BARTMACHINE_GPU", "cuda");
  results(f, REGRESSION, x, 5000);
  CHECK(bart::gpu_status().find("must be off, auto, nvidia, amd, apple or intel") != std::string::npos);
  CHECK_FALSE(bart::use_gpu("cuda"));
  set_variable("BARTMACHINE_GPU", "");
}

TEST_CASE("the GPUs of all four vendors are found and predict as the CPU does") {
  // the library is asked for its devices once, so all of them are there in all of the tests that follow
  const Fake fake("other:vulkan:1,intel:opencl:0,nvidia:opencl:1,apple:metal:0,amd:hip:1,nvidia:cuda:1");
  REQUIRE(bart::use_gpu("auto"));
  std::vector<std::string> names;
  for (const bart::GpuDevice& d : bart::gpu_devices()) {
    names.push_back(d.name);
  }
  CHECK(names == std::vector<std::string>{"fake nvidia cuda", "fake nvidia opencl", "fake amd hip", "fake apple metal", "fake intel opencl", "fake other vulkan"});
  compare_with_cpu("auto", "fake nvidia cuda", true, 1100, {0.95, 0.0, 1.0});
  compare_with_cpu("nvidia", "fake nvidia cuda", true, 1100);
  compare_with_cpu("amd", "fake amd hip", true, 1100);
  compare_with_cpu("apple", "fake apple metal", false, 1100);
  compare_with_cpu("intel", "fake intel opencl", false, 1100);
}

TEST_CASE("the class probabilities, effects, intervals and weights of a GPU are the CPU's") {
  const Fake fake("");
  compare_features("amd", "fake amd hip", Features(60, 10, 1100, 1100, 1000, 1100, 2));
  // without double precision, the CPU does them
  REQUIRE(bart::use_gpu("apple"));
  const Features features(60, 10, 1100, 1100, 1000, 1100, 2);
  bart::set_gpu_least_work(0);
  features.all.back().run();
  CHECK(bart::gpu_status().find("CPU (fake apple metal has no double precision") == 0);
  bart::set_gpu_least_work(-1);
}

TEST_CASE("a GPU that fails is replaced by the CPU, and not tried again") {
  bart::set_gpu_least_work(0);
  bart::Rng rng(2);
  const Forest f = fitted_like(rng, 1000, 50, 4);
  const int n = 2500;  // two calls: the first has 2,000 rows
  const std::vector<double> x = random_rows(rng, n, 4);
  const Results cpu = results(f, REGRESSION, x, n);
  for (const char* call : {"1", "2"}) {
    const Fake fake("", call);
    REQUIRE(bart::use_gpu("amd"));
    const Results r = results(f, REGRESSION, x, n);
    CHECK(r.status.find("CPU (fake amd hip failed: it was told to fail)") == 0);
    CHECK(same_bits(cpu.draws, r.draws));
    CHECK(same_bits(cpu.mean, r.mean));
    CHECK(same_bits(cpu.intervals, r.intervals));
    set_variable("FAKE_FAILS", "");
    results(f, REGRESSION, x, n);
    CHECK(bart::gpu_status().find("failed") != std::string::npos);
    REQUIRE(bart::use_gpu("amd"));
    results(f, REGRESSION, x, n);
    CHECK(bart::gpu_status().find("fake amd hip (amd, hip, double precision)") == 0);
  }
  bart::set_gpu_least_work(-1);
}

TEST_CASE("few rows, and what a seeded fit depends on, stay on the CPU") {
  bart::Rng rng(3);
  const Forest f = random_forest(rng, 100, 100, 4, 0.6, 15);
  const std::vector<double> x = random_rows(rng, 5000, 4);
  const Fake fake("");
  REQUIRE(bart::use_gpu("auto"));
  std::vector<double> draws(5000 * 100);
  bart::predict(f.view(), REGRESSION, x.data(), 100, 1, draws.data(), nullptr);
  CHECK(bart::gpu_status().find("CPU (too few rows") == 0);
  CHECK_FALSE([&] {
    const bart::CpuOnly only;
    return bart::gpu_predict(f.view(), REGRESSION, x.data(), 5000, 1, draws.data(), nullptr);
  }());
  CHECK(bart::gpu_predict(f.view(), REGRESSION, x.data(), 5000, 1, draws.data(), nullptr));
}

TEST_CASE("the kernels' selection is that of sorting") {
  bart::Rng rng(4);
  for (int kind = 0; kind < 6; kind++) {
    for (int n : {1, 2, 3, 10, 101, 1000, 5000}) {
      std::vector<double> v(n);
      for (int i = 0; i < n; i++) {
        v[i] = kind == 0 ? rng.gaussian() : kind == 1 ? std::round(rng.gaussian()) : kind == 2 ? i : kind == 3 ? -i : kind == 4 ? 1 : std::min(i, n - i);
      }
      if (kind == 5 && n > 8) {  // McIlroy-like: the middle and the ends are the smallest again and again
        for (int i = 0; i < n; i++) {
          v[i] = i % 2 == 0 ? i : n - i;
        }
      }
      std::vector<double> sorted = v;
      std::sort(sorted.begin(), sorted.end());
      const std::int32_t places[3][4] = {{0, n / 40, n - 1 - n / 40, n - 1}, {n / 2, n / 2, n / 2, n / 2}, {n / 2, n - 1, n / 2, n - 1}};
      for (const auto& at : places) {
        std::vector<double> work = v, out(4);
        bart_gpu::values_at(work.data(), n, at, out.data());
        for (int i = 0; i < 4; i++) {
          CHECK(out[i] == sorted[at[i]]);
        }
        std::sort(work.begin(), work.end());
        CHECK(work == sorted);
      }
      std::vector<double> heap = v;
      bart_gpu::heap_sort(heap.data(), n);
      CHECK(heap == sorted);
    }
  }
}

TEST_CASE("the GPUs of this machine predict as its CPU does", "[.][real]") {
  REQUIRE(bart::use_gpu("auto"));
  const std::vector<bart::GpuDevice> devices = bart::gpu_devices();
  REQUIRE_FALSE(devices.empty());
  std::string done;
  for (const bart::GpuDevice& d : devices) {
    std::printf("%s: %s through %s, %s precision, %.1f GB\n", d.vendor.c_str(), d.name.c_str(), d.backend.c_str(), d.has_double ? "double" : "single", d.memory / 1e9);
    if (d.vendor != "other" && done.find(d.vendor) == std::string::npos) {  // the first of a vendor is the one that is used
      done += d.vendor;
      compare_with_cpu(d.vendor, d.name, d.has_double, 3000, {0.95, 0.0, 1.0});
      if (d.has_double) {
        compare_features(d.vendor, d.name, Features(200, 20, 1500, 1500, 1000, 1500, 4));
      }
    }
  }
}

TEST_CASE("the time on the GPUs of this machine and on its CPU", "[.][speed]") {
  const char* threads = std::getenv("BARTMACHINE_THREADS");
  const int cores = threads == nullptr ? 4 : std::atoi(threads);
  bart::Rng rng(5);
  const int G = 1000, T = 50, p = 10;
  const Forest all = fitted_like(rng, G, T, p);
  REQUIRE(bart::use_gpu("auto"));
  std::vector<std::string> choices{"off"};
  for (const bart::GpuDevice& d : bart::gpu_devices()) {
    if (d.vendor != "other" && std::find(choices.begin(), choices.end(), d.vendor) == choices.end()) {
      choices.push_back(d.vendor);
    }
  }
  bart::set_gpu_least_work(0);
  std::printf("%d samples of %d trees, %d threads of the CPU; milliseconds, the median of 3\n%8s %8s %10s %10s %10s %10s\n", G, T, cores, "rows", "on", "draws", "mean",
              "P(1) mean", "intervals");
  for (int n : {1000, 5000, 30000, 100000}) {
    const std::vector<double> x = random_rows(rng, n, p);
    std::vector<double> draws(static_cast<std::size_t>(n) * G), mean(n), intervals(2 * static_cast<std::size_t>(n));
    for (const std::string& choice : choices) {
      REQUIRE(bart::use_gpu(choice));
      std::printf("%8d %8s", n, choice == "off" ? "cpu" : choice.c_str());
      for (int what = 0; what < 4; what++) {
        std::vector<double> times;
        for (int rep = 0; rep < 4; rep++) {  // the first, which compiles the kernels, does not count
          const auto start = std::chrono::steady_clock::now();
          if (what < 3) {
            bart::predict(all.view(), what == 2 ? CLASSIFICATION : REGRESSION, x.data(), n, cores, what == 0 ? draws.data() : nullptr, what == 0 ? nullptr : mean.data());
          } else {
            bart::forest_credible_intervals(all.view(), REGRESSION, x.data(), n, 0.95, cores, intervals.data());
          }
          if (rep > 0) {
            times.push_back(1000 * std::chrono::duration<double>(std::chrono::steady_clock::now() - start).count());
          }
        }
        std::sort(times.begin(), times.end());
        std::printf(" %10.1f", times[1]);
      }
      std::printf("   %s\n", bart::gpu_status().c_str());
      std::fflush(stdout);
    }
  }
  bart::set_gpu_least_work(-1);
}

TEST_CASE("auto leaves out a GPU that is part of the processor", "[.][integrated]") {  // in a process of its own, as the library lists its devices once
  bart::Rng rng(6);
  const Forest f = fitted_like(rng, 1000, 50, 4);
  const std::vector<double> x = random_rows(rng, 1100, 4);
  const Fake fake("intel:opencl:1:1");
  for (const char* choice : {"auto", "intel"}) {
    REQUIRE(bart::use_gpu(choice));
    std::vector<double> draws(1100 * 1000);
    bart::predict(f.view(), REGRESSION, x.data(), 1100, 1, draws.data(), nullptr);
    CHECK((bart::gpu_status().find("fake intel opencl (intel") == 0) == (std::string(choice) == "intel"));
  }
}

TEST_CASE("the time of the other features on the first GPU and on the CPU", "[.][features]") {
  const char* threads = std::getenv("BARTMACHINE_THREADS");
  const int cores = threads == nullptr ? 4 : std::atoi(threads);
  REQUIRE(bart::use_gpu("auto"));
  std::printf("1000 samples of 50 trees, %d threads of the CPU; seconds, the median of 3\n%-34s %8s %8s %8s\n", cores, "", "CPU", "GPU", "gain");
  for (int size : {1, 5}) {
    const int n = 2000 * size;
    std::printf("4 classes: %d rows; effects, intervals: %d; weights: %d x %d\n", n, 10 * n, 2000 * std::min(size, 2), 2000 * std::min(size, 2));
    const Features features(1000, 50, n, 10 * n, 2000 * std::min(size, 2), 10 * n, cores);
    for (const Feature& feature : features.all) {
      if (feature.name == "their draws" || (size > 1 && feature.name.find("class") == 0) || (size > 1 && feature.name.find("correlated") != std::string::npos)) {
        continue;
      }
      double seconds[2];
      for (int gpu = 0; gpu < 2; gpu++) {
        REQUIRE(bart::use_gpu(gpu == 0 ? "off" : "auto"));
        std::vector<double> times;
        for (int rep = 0; rep < 3 + gpu; rep++) {
          const auto start = std::chrono::steady_clock::now();
          feature.run();
          const double time = std::chrono::duration<double>(std::chrono::steady_clock::now() - start).count();
          if (rep >= gpu || time > 15) {  // the first on the GPU compiles the kernels
            times.push_back(time);
          }
          if (time > 15) {
            break;
          }
        }
        std::sort(times.begin(), times.end());
        seconds[gpu] = times.empty() ? 0 : times[times.size() / 2];
      }
      std::printf("%-34s %8.3f %8.3f %7.1fx   %s\n", feature.name.c_str(), seconds[0], seconds[1], seconds[0] / seconds[1], bart::gpu_status().c_str());
      std::fflush(stdout);
    }
  }
}
