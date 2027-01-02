// Times one fit of the engine without R, for profiling: bench <n> <p> <trees> <iterations> [class] [ties] [default]
// default: the sparse prior and, for classes, k drawn, as bartMachine() has them by default
#include "bart_core.h"

#include "bart_model.h"

#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>

int main(int argc, char** argv) {
  const int n = std::atoi(argv[1]), p = std::atoi(argv[2]), trees = std::atoi(argv[3]), iterations = std::atoi(argv[4]);
  bool classes = false, ties = false, defaults = false;
  for (int i = 5; i < argc; i++) {
    classes = classes || !std::strcmp(argv[i], "class");
    ties = ties || !std::strcmp(argv[i], "ties");
    defaults = defaults || !std::strcmp(argv[i], "default");
  }
  bart::Rng rng(1);
  std::vector<double> x(static_cast<std::size_t>(n) * p), y(n);
  for (double& v : x) {
    v = ties ? std::floor(rng.uniform() * 10) / 10 : rng.uniform();
  }
  for (int i = 0; i < n; i++) {
    const auto at = [&](int j) { return x[static_cast<std::size_t>(j) * n + i]; };
    y[i] = 10 * std::sin(3.14159 * at(0) * at(1)) + 20 * (at(2) - 0.5) * (at(2) - 0.5) + 10 * at(3) + 5 * at(4) + rng.gaussian();
    if (classes) {
      y[i] = y[i] > 14;
    }
  }
  bart::ModelSpec spec;
  spec.settings.classification = classes;
  spec.settings.sparse = defaults;
  spec.settings.sample_k = defaults && classes;
  spec.settings.num_trees = trees;
  spec.settings.num_burn_in = iterations / 5;
  spec.num_samples = iterations - iterations / 5;
  spec.has_seed = true;
  spec.seed = 1;
  auto predictors = std::make_shared<const bart::Predictors>(x, n, p);
  using Clock = std::chrono::steady_clock;
  const auto seconds = [](Clock::time_point from) { return std::chrono::duration<double>(Clock::now() - from).count(); };
  Clock::time_point start = Clock::now();
  const bart::ModelResult r = bart::build_model(spec, predictors, y, true, 1, nullptr);
  const double fit_secs = seconds(start);
  std::vector<double> mean(n);
  start = Clock::now();
  bart::predict(r.view(spec, p), r.scale, x.data(), n, 1, nullptr, mean.data());
  double check = 0;
  for (double v : r.kept_sigsqs) {
    check += v;
  }
  std::printf("n %d p %d trees %d: fit %.3f s, predict %.3f s, nodes %zu, check %.15g %.15g\n", n, p, trees, fit_secs, seconds(start),
              r.forest.value.size(), check, mean[0]);
}
