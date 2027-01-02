// Does a layer cost time? The same fits and predictions by calling the engine (as R does), through the C++ interface and through the C
// interface, taking turns. Usage: bench_interfaces [rounds, 15]
#include "bart_core.h"

#include "bart.h"
#include "bart.hpp"
#include "bart_model.h"
#include "bart_rng.h"

#include <algorithm>
#include <chrono>
#include <cstdio>
#include <cstdlib>

int main(int argc, char** argv) {
  const int rounds = argc > 1 ? std::atoi(argv[1]) : 15, n = 1000, p = 10;
  bart::Rng rng(1);
  std::vector<double> x(n * p), y(n), result[3];
  for (double& v : x) {
    v = rng.uniform();
  }
  for (int i = 0; i < n; i++) {
    y[i] = 10 * x[i] * x[n + i] + 5 * x[2 * n + i] + rng.gaussian();
  }
  std::vector<std::string> names;
  bart::Table table;
  table.num_rows = n;
  bart_table* c_table = bart_table_new(n);
  for (int j = 0; j < p; j++) {
    names.push_back("x" + std::to_string(j));
    table.columns.push_back({names[j], x.data() + j * n, nullptr, {}});
    bart_table_add_numbers(c_table, names[j].c_str(), x.data() + j * n);
  }
  bart::FitOptions options;
  options.num_chains = 1;
  options.has_seed = true;
  options.seed = 1;
  bart_options c_options;
  bart_options_default(&c_options, sizeof c_options);
  c_options.num_chains = 1;
  c_options.has_seed = 1;
  c_options.seed = 1;

  std::vector<double> fit[3], predict[3];
  const auto seconds = [](const auto& f) {
    const auto start = std::chrono::steady_clock::now();
    f();
    return std::chrono::duration<double>(std::chrono::steady_clock::now() - start).count();
  };
  for (std::vector<double>& r : result) {
    r.resize(n);
  }
  for (int round = 0; round < rounds; round++) {
    for (int step = 0; step < 3; step++) {
      const int way = round % 2 == 0 ? step : 2 - step;
      if (way == 0) {
        bart::ModelSpec spec;
        spec.has_seed = true;
        spec.seed = 1;
        bart::ModelResult model;
        fit[0].push_back(seconds([&] {
          const auto predictors = std::make_shared<const bart::Predictors>(x, n, p);
          spec.settings.chisq_quantile = 0.584374374155184;
          spec.settings.sample_var_y = bart::PriorVariance().estimate(*predictors, y);
          model = bart::build_model(spec, predictors, y, false, 1, nullptr);
        }));
        predict[0].push_back(seconds([&] {
          for (int k = 0; k < 10; k++) {
            bart::predict(model.view(spec, p), model.scale, x.data(), n, 1, nullptr, result[0].data());
          }
        }));
      } else if (way == 1) {
        std::unique_ptr<bart::BartModel> model;
        fit[1].push_back(seconds([&] { model = std::make_unique<bart::BartModel>(bart::BartModel::fit(table, y.data(), options, 1)); }));
        predict[1].push_back(seconds([&] {
          for (int k = 0; k < 10; k++) {
            model->predict(table, 1, result[1].data());
          }
        }));
      } else {
        bart_model* model = nullptr;
        fit[2].push_back(seconds([&] { bart_fit(c_table, y.data(), &c_options, 1, nullptr, nullptr, &model); }));
        predict[2].push_back(seconds([&] {
          for (int k = 0; k < 10; k++) {
            bart_predict(model, c_table, 1, result[2].data());
          }
        }));
        bart_free(model);
      }
    }
  }
  const char* const ways[] = {"engine", "C++ interface", "C interface"};
  for (int way = 0; way < 3; way++) {
    const auto median = [](std::vector<double> t) {
      std::sort(t.begin(), t.end());
      return t[t.size() / 2];
    };
    double difference = 0;
    for (int i = 0; i < n; i++) {
      difference = std::max(difference, std::fabs(result[way][i] - result[0][i]));
    }
    std::printf("%-14s fit %.1f ms (%.3f)   predict %.2f ms (%.3f)   largest difference of the predictions %g\n", ways[way], 1e3 * median(fit[way]),
                median(fit[way]) / median(fit[0]), 1e2 * median(predict[way]), median(predict[way]) / median(predict[0]), difference);
  }
  bart_table_free(c_table);
  return 0;
}
