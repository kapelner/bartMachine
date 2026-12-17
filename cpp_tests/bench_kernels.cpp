// Nanoseconds per number of every kernel in every version, compiled as the portable package is (the flags of CMakeLists.txt; do not
// add -march=native, with which the "vector" version is compiled for the same instructions as "avx2").
// Usage: bench_kernels [n ...]   (default 100 1000 10000)
#include "bart_core.h"

#include "bart_kernels.h"
#include "bart_rng.h"

#include <algorithm>
#include <chrono>
#include <cstdio>
#include <functional>

int main(int argc, char** argv) {
  std::vector<int> sizes;
  for (int i = 1; i < argc; i++) {
    sizes.push_back(std::atoi(argv[i]));
  }
  if (sizes.empty()) {
    sizes = {100, 1000, 10000};
  }
  bart::Rng rng(1);
  volatile double sink = 0;
  for (int n : sizes) {
    std::vector<double> y(n), total(n), r(n), in_value(9), out_value(9);
    std::vector<std::uint16_t> in_leaf(n), out_leaf(n), in_few(n), out_few(n);
    std::vector<int> at(n);
    for (int i = 0; i < n; i++) {
      y[i] = rng.gaussian();
      at[i] = static_cast<int>(rng.uniform() * n);
      in_leaf[i] = static_cast<std::uint16_t>(rng.uniform() * 9);
      out_leaf[i] = static_cast<std::uint16_t>(rng.uniform() * 9);
      in_few[i] = in_leaf[i] % 3;
      out_few[i] = out_leaf[i] % 3;
    }
    std::sort(at.begin(), at.end());
    const std::vector<double> block(y.begin(), y.begin() + std::min(n, bart::BLOCK));
    std::vector<double> x(bart::BLOCK), sums(bart::BLOCK);
    std::vector<std::int64_t> mask(bart::BLOCK, -1), left(bart::BLOCK), right(bart::BLOCK);
    for (double& v : x) {
      v = rng.gaussian();
    }
    const bart::LeafFit in{in_leaf.data(), in_value.data(), 9}, out{out_leaf.data(), out_value.data(), 9};
    const bart::LeafFit in4{in_few.data(), in_value.data(), 3}, out4{out_few.data(), out_value.data(), 3};
    std::vector<std::int16_t> codes(2 * bart::BLOCK);
    for (std::int16_t& c : codes) {
      c = static_cast<std::int16_t>(100 * rng.gaussian());
    }
    const bart::RankedSplit splits[] = {{0, 0, 3, 0, 4}, {1, 10, 4, 1, 2}};
    using Run = std::function<void(const bart::Kernels&)>;
    const std::vector<std::pair<const char*, Run>> cases = {
        {"sum", [&](const bart::Kernels& k) { sink = sink + k.sum(y.data(), n); }},
        {"sum_at", [&](const bart::Kernels& k) { sink = sink + k.sum_at(y.data(), at.data(), n); }},
        {"sum_of_squares", [&](const bart::Kernels& k) { sink = sink + k.sum_of_squares(y.data(), n); }},
        {"next_residuals, 9 leaves", [&](const bart::Kernels& k) { k.next_residuals(n, y.data(), total.data(), r.data(), in, out); }},
        {"next_residuals, 3 leaves", [&](const bart::Kernels& k) { k.next_residuals(n, y.data(), total.data(), r.data(), in4, out4); }},
        {"add_fit, 3 leaves", [&](const bart::Kernels& k) { k.add_fit(n, total.data(), out4); }},
        {"add_fit, 9 leaves", [&](const bart::Kernels& k) { k.add_fit(n, total.data(), out); }},
        {"split_block", [&](const bart::Kernels& k) { for (int b = 0; b < n; b += bart::BLOCK) { x[b % 64] += 1e-9; k.split_block(x.data(), 0.1, false, mask.data(), left.data(), right.data()); } }},
        {"add_block", [&](const bart::Kernels& k) { for (int b = 0; b < n; b += bart::BLOCK) k.add_block(sums.data(), 1e-9, mask.data()); }},
        {"add_ranked_tree, 3 leaves", [&](const bart::Kernels& k) { for (int b = 0; b < n; b += bart::BLOCK) k.add_ranked_tree(splits, 2, out_value.data(), 3, codes.data(), sums.data()); }}};
    for (const auto& c : cases) {
      std::printf("n %6d  %-26s", n, c.first);
      double scalar = 0;
      for (const std::string& name : bart::kernel_names()) {
        bart::use_kernels(name);
        const bart::Kernels& k = bart::kernels();
        double best = 1e300;
        for (int round = 0; round < 30; round++) {
          const int times = std::max(1, 400000 / n);
          const auto start = std::chrono::steady_clock::now();
          for (int t = 0; t < times; t++) {
            c.second(k);
          }
          best = std::min(best, std::chrono::duration<double, std::nano>(std::chrono::steady_clock::now() - start).count() / times / n);
        }
        scalar = name == "scalar" ? best : scalar;
        std::printf("  %s %.3f ns (%.2f)", name.c_str(), best, best / scalar);
      }
      std::printf("\n");
    }
  }
}
