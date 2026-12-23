// Is a sampler that offloads its work per row worth writing (ROADMAP.md, "Training on the GPU")? The time of what one tree update needs of a GPU at the least: the
// residuals change by the values of the tree's leaves, and the sums of the residuals come back for both sides of a split in each of 8 leaves, in one round trip.
// The proposals, the draws and the new leaf numbers are left out, so a real sampler is slower. Compare with cpp_tests/bench.
//   acpp --acpp-targets=generic --acpp-pcuda -O3 sampler_feasibility.cpp -o sampler_feasibility && ./sampler_feasibility
#include <pcuda.hpp>

#include <algorithm>
#include <chrono>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <vector>

constexpr int LEAVES = 8, SUMS = 2 * LEAVES, GROUP = 64;

__global__ void nothing_kernel(int* x) {
  if (threadIdx.x + blockIdx.x * blockDim.x < 0) x[0] = 1;
}

// Every thread does the rows t, t + num_threads, ...
template <class Real>
__global__ void update_kernel(Real* r, const uint8_t* leaf, const uint8_t* code, const Real* change, int cut, int n, int num_threads, Real* partial) {
  const int t = threadIdx.x + blockIdx.x * blockDim.x;
  if (t >= num_threads) return;
  Real sums[SUMS];
  for (int s = 0; s < SUMS; s++) sums[s] = 0;
  for (int i = t; i < n; i += num_threads) {
    const int l = leaf[i];
    const Real v = r[i] + change[l];
    r[i] = v;
    sums[2 * l + (code[i] > cut ? 1 : 0)] += v;
  }
  for (int s = 0; s < SUMS; s++) partial[t + num_threads * s] = sums[s];
}
template <class Real>
__global__ void add_kernel(const Real* partial, int num_threads, Real* out) {
  const int s = threadIdx.x + blockIdx.x * blockDim.x;
  if (s >= SUMS) return;
  Real sum = 0;
  for (int t = 0; t < num_threads; t++) sum += partial[t + num_threads * s];
  out[s] = sum;
}

void check(const char* what) {
  const pcudaError_t e = pcudaGetLastError();
  if (e != pcudaSuccess) {
    std::fprintf(stderr, "%s: %s\n", what, pcudaGetErrorString(e));
    std::exit(1);
  }
}

template <class F>
double microseconds(F f) {  // the median over the calls after the first, which compiles the kernel
  std::vector<double> times;
  for (int i = 0; i < 400; i++) {
    const auto start = std::chrono::steady_clock::now();
    f();
    if (i > 0) times.push_back(1e6 * std::chrono::duration<double>(std::chrono::steady_clock::now() - start).count());
  }
  std::sort(times.begin(), times.end());
  return times[times.size() / 2];
}

template <class Real>
double update_time(int n) {
  std::vector<Real> r(n), change(LEAVES, Real(0.001)), sums(SUMS);
  std::vector<uint8_t> leaf(n), code(n);
  for (int i = 0; i < n; i++) {
    r[i] = Real(i % 100) / 100;
    leaf[i] = static_cast<uint8_t>((i * 7) % LEAVES);
    code[i] = static_cast<uint8_t>((i * 31) % 256);
  }
  const int threads = std::max(GROUP, std::min(16384, n / 16));
  Real *dr, *dchange, *dpartial, *dsums;
  uint8_t *dleaf, *dcode;
  pcudaMalloc(&dr, n * sizeof(Real)), pcudaMalloc(&dchange, LEAVES * sizeof(Real)), pcudaMalloc(&dpartial, std::size_t(threads) * SUMS * sizeof(Real));
  pcudaMalloc(&dsums, SUMS * sizeof(Real)), pcudaMalloc(&dleaf, n), pcudaMalloc(&dcode, n);
  pcudaMemcpy(dr, r.data(), n * sizeof(Real), pcudaMemcpyHostToDevice);
  pcudaMemcpy(dleaf, leaf.data(), n, pcudaMemcpyHostToDevice), pcudaMemcpy(dcode, code.data(), n, pcudaMemcpyHostToDevice);
  check("preparing");
  const double time = microseconds([&] {
    pcudaMemcpy(dchange, change.data(), LEAVES * sizeof(Real), pcudaMemcpyHostToDevice);
    pcudaLaunchKernelGGL(update_kernel<Real>, (threads + GROUP - 1) / GROUP, GROUP, 0, 0, dr, dleaf, dcode, dchange, 127, n, threads, dpartial);
    pcudaLaunchKernelGGL(add_kernel<Real>, 1, SUMS, 0, 0, dpartial, threads, dsums);
    pcudaMemcpy(sums.data(), dsums, SUMS * sizeof(Real), pcudaMemcpyDeviceToHost);
  });
  check("updating");
  pcudaFree(dr), pcudaFree(dchange), pcudaFree(dpartial), pcudaFree(dsums), pcudaFree(dleaf), pcudaFree(dcode);
  return time;
}

int main() {
  int backends = 0;
  pcudaGetBackendCount(&backends);
  if (backends < 2 || pcudaSetBackend(backends - 1) != pcudaSuccess) {
    std::puts("no GPU");
    return 1;
  }
  pcudaDeviceProp d;
  pcudaGetDeviceProperties(&d, 0);
  int* x;
  pcudaMalloc(&x, sizeof(int));
  std::printf("%s\nempty kernel, there and back: %.1f us\n", d.name, microseconds([&] {
                pcudaLaunchKernelGGL(nothing_kernel, 1, 1, 0, 0, x);
                pcudaDeviceSynchronize();
              }));
  std::printf("%10s %14s %14s\n", "rows", "double, us", "float, us");
  for (int n : {10000, 100000, 1000000}) std::printf("%10d %14.1f %14.1f\n", n, update_time<double>(n), update_time<float>(n));
}
