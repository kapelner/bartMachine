// Prints, layer by layer, what the engine computes from fixed inputs, every double as its 64 bits in hexadecimal, so that the outputs of two builds
// (MSVC and MinGW's GCC in .github/workflows/languages.yml, job msvc-diagnostic) can be compared line by line: the first line that differs names
// the first computation that a compiler changes. Layers, in the order in which a fit uses them:
//   rng       raw xoshiro256++ words, uniforms, Boost's ziggurat normals and exponentials, gammas, truncated normals, a shuffle
//   elem      portable_exp / log / log1p / pow (bart_elementary.h)
//   math      normal_cdf, normal_quantile, log_gamma, chisq_quantile (bart_math.h)
//   data      the ranks of a column with ties (Predictors)
//   chain     a short chain, after every iteration: sigma^2, the number of leaves, a hash of the bits of the sum of trees at every record,
//             and at the end the accept / reject record of every tree step; for regression, classification, the sparse prior and sampled k
#include "bart_core.h"
#include "bart_chain.h"
#include "bart_data.h"
#include "bart_elementary.h"
#include "bart_math.h"
#include "bart_rng.h"

#include <cinttypes>
#include <cstdio>
#include <cstring>
#include <memory>
#include <vector>

namespace {

std::uint64_t bits(double x) {
  std::uint64_t b;
  std::memcpy(&b, &x, sizeof b);
  return b;
}
void line(const char* layer, const char* what, int i, double x) {
  std::printf("%s %s %d %016" PRIx64 " %.17g\n", layer, what, i, bits(x), x);
}
// FNV-1a over the bits of the values
std::uint64_t hash(const std::vector<double>& v) {
  std::uint64_t h = 1469598103934665603ULL;
  for (double x : v) {
    const std::uint64_t b = bits(x);
    for (int k = 0; k < 8; k++) {
      h = (h ^ ((b >> (8 * k)) & 0xFF)) * 1099511628211ULL;
    }
  }
  return h;
}

void rng_layer() {
  bart::Rng a(12345);
  for (int i = 0; i < 20; i++) line("rng", "uniform", i, a.uniform());
  for (int i = 0; i < 40; i++) line("rng", "gaussian", i, a.gaussian());
  for (int i = 0; i < 20; i++) line("rng", "exponential", i, a.exponential());
  for (int i = 0; i < 10; i++) line("rng", "gamma_0.5", i, a.std_gamma(0.5));
  for (int i = 0; i < 10; i++) line("rng", "gamma_2.5", i, a.std_gamma(2.5));
  for (int i = 0; i < 10; i++) line("rng", "gamma_40", i, a.std_gamma(40));
  for (int i = 0; i < 10; i++) line("rng", "ln_gamma_0.01", i, a.ln_gamma(0.01));
  for (int i = 0; i < 10; i++) line("rng", "truncated_1.5", i, a.lower_truncated_gaussian(1.5));
  for (int i = 0; i < 10; i++) line("rng", "truncated_-0.5", i, a.lower_truncated_gaussian(-0.5));
  std::vector<double> v(12);
  for (int i = 0; i < 12; i++) v[i] = i;
  a.shuffle(v);
  for (int i = 0; i < 12; i++) line("rng", "shuffle", i, v[i]);
  bart::Rng b(7, 3);  // a jumped stream
  for (int i = 0; i < 5; i++) line("rng", "stream3_uniform", i, b.uniform());
}

void elementary_layer() {
  for (int i = 0; i < 60; i++) {
    const double x = -30 + i * 1.0137;
    line("elem", "exp", i, bart::portable_exp(x));
  }
  for (int i = 0; i < 60; i++) {
    const double x = 1e-6 * bart::portable_exp(i * 0.47);
    line("elem", "log", i, bart::portable_log(x));
    line("elem", "log1p", i, bart::portable_log1p(x - 0.5));
    line("elem", "pow", i, bart::portable_pow(x, 0.37));
  }
}

void math_layer() {
  for (int i = 0; i < 40; i++) {
    const double x = -6 + i * 0.3;
    line("math", "normal_cdf", i, bart::normal_cdf(x));
  }
  for (int i = 1; i < 40; i++) line("math", "normal_quantile", i, bart::normal_quantile(i / 40.0));
  for (int i = 1; i < 30; i++) line("math", "log_gamma", i, bart::log_gamma(i * 0.37));
  for (int i = 1; i < 10; i++) line("math", "chisq_quantile", i, bart::chisq_quantile(i / 10.0, 3));
}

void data_layer() {
  bart::Rng r(99);
  const int n = 50;
  std::vector<double> x(n);
  for (double& v : x) v = static_cast<double>(static_cast<int>(r.uniform() * 7));  // ties
  bart::Predictors p(x, n, 1);
  p.with_codes(0, [&](const auto* codes) {
    for (int i = 0; i < n; i++) line("data", "rank", i, static_cast<double>(codes[i]));
    return 0;
  });
}

void chain_layer(const char* name, bool classification, bool sparse, bool sample_k) {
  bart::Rng r(2024);
  const int n = 120, p = 4;
  std::vector<double> x(static_cast<std::size_t>(n) * p), y(n);
  for (double& v : x) v = r.uniform();
  for (int i = 0; i < n; i++) {
    const double f = 3 * x[i] + 2 * x[n + i] * x[i] + x[2 * n + i];
    y[i] = classification ? (r.uniform() < 0.2 + 0.5 * x[i] ? 1 : 0) : f + 0.3 * r.gaussian();
  }
  bart::Settings s;
  s.classification = classification;
  s.num_trees = 10;
  s.num_burn_in = 10;
  s.sparse = sparse;
  s.sample_k = sample_k;
  const int iterations = 30;
  bart::Chain chain(std::make_shared<const bart::Predictors>(x, n, p), std::make_shared<const bart::Response>(y, s), s, iterations, 20,
                    bart::Rng(31));
  std::vector<double> fits;
  int t = 0;
  while (chain.iterate()) {
    chain.tree_fits(fits);
    line("chain", name, t, chain.sigsq());
    std::printf("chain %s_fits %d %016" PRIx64 "\n", name, t, hash(fits));
    t++;
  }
  const auto& leaves = chain.num_leaves();
  for (std::size_t i = 0; i < leaves.size(); i++) std::printf("chain %s_leaves %d %d\n", name, static_cast<int>(i), leaves[i]);
  const auto& mh = chain.mh_record();
  for (std::size_t i = 0; i < mh.size(); i++) std::printf("chain %s_mh %d %d\n", name, static_cast<int>(i), static_cast<int>(mh[i]));
}

}  // namespace

int main() {
  rng_layer();
  elementary_layer();
  math_layer();
  data_layer();
  chain_layer("regression", false, false, false);
  chain_layer("classification", true, false, false);
  chain_layer("sparse", false, true, false);
  chain_layer("sample_k", true, false, true);
  return 0;
}
