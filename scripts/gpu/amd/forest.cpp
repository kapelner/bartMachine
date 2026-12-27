// The kernels of GpuForestPredictor.java (commit 5173f8a) in plain CUDA, compared with a CPU loop that is the same code.
// Builds with acpp (PCUDA) and with nvcc: cudaMalloc / cudaMemcpy, and one launch macro.
#include <cmath>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <limits>
#include <random>
#include <vector>
#include <algorithm>
#include <cuda_runtime.h>

#ifdef __NVCC__
#define LAUNCH(kernel, grid, block, ...) kernel<<<grid, block>>>(__VA_ARGS__)
#else
#include <pcuda.hpp>
#define LAUNCH(kernel, grid, block, ...) pcudaLaunchKernelGGL(kernel, grid, block, 0, 0, __VA_ARGS__)
#endif
#define CHECK(call) do { auto e = (call); if (e != cudaSuccess) { \
  std::fprintf(stderr, "%s: %s\n", #call, cudaGetErrorString(e)); std::exit(2); } } while (0)

struct Forest { const int *offset, *attr, *left, *right, *miss_right; const double *split, *pred; };

__host__ __device__ inline double tree_value(const Forest& f, const double* x, int node) {
  for (int depth = 0; depth < 64; depth++) {
    int a = f.attr[node];
    if (a == -1) break;
    double v = x[a];
    if (v != v) node = f.miss_right[node] == 1 ? f.right[node] : f.left[node];
    else node = v <= f.split[node] ? f.left[node] : f.right[node];
  }
  return f.pred[node];
}
// The normal cdf by formula 26.2.17 of Abramowitz and Stegun (1964), with an error of up to 7.5e-8. The engine's GPU kernels (gpu/) use an accurate one
__host__ __device__ inline double phi(double x) {
  double t = 1.0 / (1.0 + 0.2316419 * fabs(x)), d = 0.3989422804014327 * exp(-x * x / 2.0);
  double p = d * t * (0.319381530 + t * (-0.356563782 + t * (1.781477937 + t * (-1.821255978 + t * 1.330274429))));
  double r = x > 0 ? 1.0 - p : p;
  return r <= 1e-14 ? 1e-14 : (r >= 1.0 - 1e-14 ? 1.0 - 1e-14 : r);
}
__host__ __device__ inline double sample_sum(const Forest& f, const double* x, int g, int T) {
  double s = 0;
  for (int t = 0; t < T; t++) s += tree_value(f, x, f.offset[g * T + t]);
  return s;
}
__host__ __device__ inline double row_mean(const Forest& f, const double* x, int G, int T) {
  double s = 0;
  for (int g = 0; g < G; g++) for (int t = 0; t < T; t++) s += tree_value(f, x, f.offset[g * T + t]);
  return s / G;
}
#ifndef NO_DOUBLE
__global__ void predict_means(Forest f, const double* x, int n, int p, int G, int T, double* out) {
  int i = threadIdx.x + blockIdx.x * blockDim.x;
  if (i >= n) return;
  out[i] = row_mean(f, x + (size_t)i * p, G, T);
}
// type 0: regression draws, 1: classification probabilities
__global__ void predict_samples(Forest f, const double* x, int n, int p, int G, int T, int type, double* out) {
  int i = threadIdx.x + blockIdx.x * blockDim.x;
  if (i >= n) return;
  for (int g = 0; g < G; g++) {
    double s = sample_sum(f, x + (size_t)i * p, g, T);
    out[(size_t)i * G + g] = type ? phi(s) : s;
  }
}

#endif
// No double anywhere, for Metal: each predictor value is replaced by its rank among the cut points of that predictor
// (x <= cut k exactly when rank(x) <= k), so every row reaches the same leaf as in double; only the sums are in float.
struct Forest32 { const int *offset, *attr, *left, *right, *miss_right, *cut; const float* pred; };
__global__ void predict_samples32(Forest32 f, const int* x, int n, int p, int G, int T, float* out, int* leaf_hash) {
  int i = threadIdx.x + blockIdx.x * blockDim.x;
  if (i >= n) return;
  unsigned hash = 0;
  for (int g = 0; g < G; g++) {
    float s = 0;
    for (int t = 0; t < T; t++) {
      int node = f.offset[g * T + t];
      for (int depth = 0; depth < 64; depth++) {
        int a = f.attr[node];
        if (a == -1) break;
        int v = x[(size_t)i * p + a];
        if (v < 0) node = f.miss_right[node] == 1 ? f.right[node] : f.left[node];
        else node = v <= f.cut[node] ? f.left[node] : f.right[node];
      }
      s += f.pred[node];
      hash = hash * 31u + (unsigned)node;
    }
    out[(size_t)i * G + g] = s;
  }
  leaf_hash[i] = (int)hash;
}

template <class T> T* to_device(const std::vector<T>& v) {
  T* d; CHECK(cudaMalloc((void**)&d, v.size() * sizeof(T)));
  CHECK(cudaMemcpy(d, v.data(), v.size() * sizeof(T), cudaMemcpyHostToDevice));
  return d;
}
static double now() { return std::chrono::duration<double>(std::chrono::steady_clock::now().time_since_epoch()).count(); }
static double max_diff(const std::vector<double>& a, const std::vector<double>& b) {
  double m = 0;
  for (size_t i = 0; i < a.size(); i++) { double d = std::fabs(a[i] - b[i]); if (!(d <= m)) m = d; }  // NaN is kept
  return m;
}

int main(int argc, char** argv) {
  int n = argc > 1 ? atoi(argv[1]) : 20000, p = 10, G = argc > 2 ? atoi(argv[2]) : 200, T = 50;
  std::mt19937_64 rng(1);
  std::uniform_real_distribution<double> U(0, 1);
  std::normal_distribution<double> N(0, 0.07);
  std::vector<int> offset, attr, left, right, miss; std::vector<double> split, pred;
  for (int k = 0; k < G * T; k++) {  // random trees from the BART prior: P(split at depth d) = 0.95 (1 + d)^-2
    offset.push_back((int)attr.size());
    auto add = [&](auto&& self, int d) -> int {
      int me = (int)attr.size();
      attr.push_back(-1); left.push_back(-1); right.push_back(-1); miss.push_back(U(rng) < .5); split.push_back(0); pred.push_back(N(rng));
      if (U(rng) < 0.95 / ((1. + d) * (1. + d))) {
        attr[me] = (int)(U(rng) * p); split[me] = U(rng);
        int l = self(self, d + 1), r = self(self, d + 1); left[me] = l; right[me] = r;
      }
      return me;
    };
    add(add, 0);
  }
  std::vector<double> x((size_t)n * p);
  for (auto& v : x) v = U(rng) < 0.05 ? std::numeric_limits<double>::quiet_NaN() : U(rng);  // 5% missing

  int count = 0;
#ifndef __NVCC__
  // list every device; use backend BACKEND, else the last one with a device, and never take the CPU (backend 0) for a GPU
  int nb = 0, use = -1; CHECK(pcudaGetBackendCount(&nb));
  const char* want = std::getenv("BACKEND");
  for (int b = 0; b < nb; b++) {
    int c = 0; cudaDeviceProp q;
    if (pcudaSetBackend(b) != cudaSuccess || cudaGetDeviceCount(&c) != cudaSuccess || c < 1) { std::printf("backend %d: no device\n", b); continue; }
    CHECK(cudaGetDeviceProperties(&q, 0)); std::printf("backend %d: %s\n", b, q.name); use = b;
  }
  if (want) use = atoi(want);
  if (use < 0 || (use == 0 && !want)) { std::puts("NO GPU"); return 3; }
  CHECK(pcudaSetBackend(use)); std::printf("using backend %d\n", use);
#endif
  CHECK(cudaGetDeviceCount(&count));
  cudaDeviceProp prop; CHECK(cudaGetDeviceProperties(&prop, 0));
  std::printf("device: %s (of %d); n=%d G=%d T=%d nodes=%zu\n", prop.name, count, n, G, T, attr.size());

  // the double-free version first: it is the only one Metal can run
  bool ok32;
  {
    std::vector<std::vector<double>> cuts(p);
    for (size_t k = 0; k < attr.size(); k++) if (attr[k] >= 0) cuts[attr[k]].push_back(split[k]);
    for (auto& c : cuts) { std::sort(c.begin(), c.end()); c.erase(std::unique(c.begin(), c.end()), c.end()); }
    auto rank = [&](int a, double v) { return (int)(std::lower_bound(cuts[a].begin(), cuts[a].end(), v) - cuts[a].begin()); };
    std::vector<int> cut(attr.size(), 0), xr(x.size()), hash(n), want(n);
    for (size_t k = 0; k < attr.size(); k++) if (attr[k] >= 0) cut[k] = rank(attr[k], split[k]);
    for (size_t k = 0; k < x.size(); k++) xr[k] = std::isnan(x[k]) ? -1 : rank((int)(k % p), x[k]);
    std::vector<float> pf(pred.begin(), pred.end()), out((size_t)n * G);
    std::vector<double> ref((size_t)n * G), got;
    for (int i = 0; i < n; i++) {
      unsigned q = 0;
      for (int g = 0; g < G; g++) { double s = 0;
        for (int t = 0; t < T; t++) { int k = offset[g * T + t];
          while (attr[k] >= 0) { double v = x[(size_t)i * p + attr[k]];
            k = std::isnan(v) ? (miss[k] ? right[k] : left[k]) : (v <= split[k] ? left[k] : right[k]); }
          s += pred[k]; q = q * 31u + (unsigned)k; }
        ref[(size_t)i * G + g] = s; }
      want[i] = (int)q;
    }
    Forest32 d{to_device(offset), to_device(attr), to_device(left), to_device(right), to_device(miss), to_device(cut), to_device(pf)};
    int* dx = to_device(xr); float* dout; int* dh;
    CHECK(cudaMalloc((void**)&dout, out.size() * sizeof(float))); CHECK(cudaMalloc((void**)&dh, n * sizeof(int)));
    LAUNCH(predict_samples32, (n + 127) / 128, 128, d, dx, n, p, G, T, dout, dh); CHECK(cudaGetLastError());
    CHECK(cudaMemcpy(out.data(), dout, out.size() * sizeof(float), cudaMemcpyDeviceToHost));
    CHECK(cudaMemcpy(hash.data(), dh, n * sizeof(int), cudaMemcpyDeviceToHost));
    got.assign(out.begin(), out.end());
    double e = max_diff(ref, got); bool same = hash == want;
    ok32 = same && e < 1e-5;
    std::printf("no-double kernel: same leaves %s, draws max diff %.3g: %s\n", same ? "yes" : "NO", e, ok32 ? "MATCH" : "MISMATCH");
  }
#ifdef NO_DOUBLE
  return !ok32;
#else
  Forest h{offset.data(), attr.data(), left.data(), right.data(), miss.data(), split.data(), pred.data()};
  Forest d{to_device(offset), to_device(attr), to_device(left), to_device(right), to_device(miss), to_device(split), to_device(pred)};
  double* dx = to_device(x);
  size_t m = (size_t)n * G;
  double *dmean, *dsamp; CHECK(cudaMalloc((void**)&dmean, n * sizeof(double))); CHECK(cudaMalloc((void**)&dsamp, m * sizeof(double)));

  std::vector<double> cm(n), cs(m), cp(m), gm(n), gs(m), gp(m);
  double t0 = now();
#pragma omp parallel for
  for (int i = 0; i < n; i++) cm[i] = row_mean(h, &x[(size_t)i * p], G, T);
  double tcpu = now() - t0;
#pragma omp parallel for
  for (int i = 0; i < n; i++) for (int g = 0; g < G; g++) {
    double s = sample_sum(h, &x[(size_t)i * p], g, T); cs[(size_t)i * G + g] = s; cp[(size_t)i * G + g] = phi(s);
  }
  int block = 128, grid = (n + block - 1) / block;
  double first = 0; std::vector<double> times;
  for (int rep = 0; rep < 6; rep++) {
    t0 = now();
    LAUNCH(predict_means, grid, block, d, dx, n, p, G, T, dmean);
    CHECK(cudaGetLastError());
    CHECK(cudaMemcpy(gm.data(), dmean, n * sizeof(double), cudaMemcpyDeviceToHost));
    double t = now() - t0; if (rep == 0) first = t; else times.push_back(t);
  }
  std::sort(times.begin(), times.end());
  LAUNCH(predict_samples, grid, block, d, dx, n, p, G, T, 0, dsamp); CHECK(cudaGetLastError());
  CHECK(cudaMemcpy(gs.data(), dsamp, m * sizeof(double), cudaMemcpyDeviceToHost));
  LAUNCH(predict_samples, grid, block, d, dx, n, p, G, T, 1, dsamp); CHECK(cudaGetLastError());
  CHECK(cudaMemcpy(gp.data(), dsamp, m * sizeof(double), cudaMemcpyDeviceToHost));
  double e1 = max_diff(cm, gm), e2 = max_diff(cs, gs), e3 = max_diff(cp, gp);
  std::printf("max |device - cpu|: means %.3g, draws %.3g, probabilities %.3g\n", e1, e2, e3);
  std::printf("means: cpu %.4fs, device first %.4fs, median of 5 later %.4fs\n", tcpu, first, times[2]);
  bool ok = e1 < 1e-12 && e2 < 1e-12 && e3 < 1e-12;
  std::puts(ok ? "MATCH" : "MISMATCH");
  return !(ok && ok32);
#endif
}
