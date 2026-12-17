#include "bart_core.h"
#include "bart_kernels.h"

#include <atomic>

#if defined(__x86_64__) && defined(__GNUC__) && !defined(BARTMACHINE_NO_SIMD)
#include <immintrin.h>
#endif

namespace bart {

namespace {

// ---------------------------------------------------------------------------------------------------------------------
// The definition: plain loops

namespace scalar {

double combine(const double* s) { return ((s[0] + s[1]) + s[2]) + s[3]; }

double sum(const double* x, int n) {
  double s[4] = {0, 0, 0, 0};
  const int end = n - n % 4;
  for (int i = 0; i < end; i++) {
    s[i % 4] += x[i];
  }
  double total = combine(s);
  for (int i = end; i < n; i++) {
    total += x[i];
  }
  return total;
}

double sum_at(const double* x, const int* at, int n) {
  double s[4] = {0, 0, 0, 0};
  const int end = n - n % 4;
  for (int i = 0; i < end; i++) {
    s[i % 4] += x[at[i]];
  }
  double total = combine(s);
  for (int i = end; i < n; i++) {
    total += x[at[i]];
  }
  return total;
}

double sum_of_squares(const double* x, int n) {
  double s[4] = {0, 0, 0, 0};
  const int end = n - n % 4;
  for (int i = 0; i < end; i++) {
    s[i % 4] = std::fma(x[i], x[i], s[i % 4]);
  }
  double total = combine(s);
  for (int i = end; i < n; i++) {
    total = std::fma(x[i], x[i], total);
  }
  return total;
}

void next_residuals(int n, const double* y, double* total, double* r, const LeafFit& in, const LeafFit& out) {
  for (int i = 0; i < n; i++) {
    const double t = in.leaf ? total[i] + in.value[in.leaf[i]] : total[i];
    const double f = out.value[out.leaf[i]];
    r[i] = (y[i] - t) + f;
    total[i] = t - f;
  }
}

void add_fit(int n, double* total, const LeafFit& fit) {
  for (int i = 0; i < n; i++) {
    total[i] += fit.value[fit.leaf[i]];
  }
}

void split_block(const double* x, double split_value, bool missing_right, const std::int64_t* mask, std::int64_t* left,
                 std::int64_t* right) {
  for (int i = 0; i < BLOCK; i++) {
    const bool goes_left = missing_right ? x[i] <= split_value : !(x[i] > split_value);  // NaN fails every comparison
    left[i] = goes_left ? mask[i] : 0;
    right[i] = goes_left ? 0 : mask[i];
  }
}

void add_block(double* sums, double value, const std::int64_t* mask) {
  for (int i = 0; i < BLOCK; i++) {
    sums[i] += mask[i] ? value : 0.0;
  }
}

const Kernels KERNELS = {"scalar", sum, sum_at, sum_of_squares, next_residuals, add_fit, split_block, add_block};

}  // namespace scalar

#if defined(__GNUC__) && !defined(BARTMACHINE_NO_SIMD)
#define BARTMACHINE_VECTOR_KERNELS

// ---------------------------------------------------------------------------------------------------------------------
// The same with vectors

namespace vector {  // for the instructions every processor of the platform has: SSE2 on x86-64, NEON on arm64

typedef double Double2 __attribute__((vector_size(16)));
typedef double Double2Memory __attribute__((vector_size(16), aligned(8), may_alias));  // loads and stores at any address
typedef std::int64_t Int2 __attribute__((vector_size(16)));
typedef std::int64_t Int2Memory __attribute__((vector_size(16), aligned(8), may_alias));

struct Bits4 {
  Int2 a, b;
  static Bits4 load(const std::int64_t* p) {
    return {*reinterpret_cast<const Int2Memory*>(p), *reinterpret_cast<const Int2Memory*>(p + 2)};
  }
  void store(std::int64_t* p) const {
    *reinterpret_cast<Int2Memory*>(p) = a;
    *reinterpret_cast<Int2Memory*>(p + 2) = b;
  }
  Bits4 both(const Bits4& o) const { return {a & o.a, b & o.b}; }
  Bits4 without(const Bits4& o) const { return {a & ~o.a, b & ~o.b}; }
};

struct Numbers4 {
  Double2 a, b;
  static Numbers4 of(double x0, double x1, double x2, double x3) { return {Double2{x0, x1}, Double2{x2, x3}}; }
  static Numbers4 load(const double* p) {
    return {*reinterpret_cast<const Double2Memory*>(p), *reinterpret_cast<const Double2Memory*>(p + 2)};
  }
  void store(double* p) const {
    *reinterpret_cast<Double2Memory*>(p) = a;
    *reinterpret_cast<Double2Memory*>(p + 2) = b;
  }
  Numbers4 operator+(const Numbers4& o) const { return {a + o.a, b + o.b}; }
  Numbers4 operator-(const Numbers4& o) const { return {a - o.a, b - o.b}; }
  double total() const { return ((a[0] + a[1]) + b[0]) + b[1]; }
  Bits4 at_most(const Numbers4& o) const { return {reinterpret_cast<Int2>(a <= o.a), reinterpret_cast<Int2>(b <= o.b)}; }
  Bits4 above(const Numbers4& o) const { return {reinterpret_cast<Int2>(a > o.a), reinterpret_cast<Int2>(b > o.b)}; }
  // zero where the mask is zero
  Numbers4 where(const Bits4& m) const {
    return {reinterpret_cast<Double2>(reinterpret_cast<Int2>(a) & m.a), reinterpret_cast<Double2>(reinterpret_cast<Int2>(b) & m.b)};
  }
};

#include "bart_kernels_vector.h"

void next_residuals(int n, const double* y, double* total, double* r, const LeafFit& in, const LeafFit& out) {
  next_residuals_with(n, y, total, r, in, out, LookupInMemory(in), LookupInMemory(out));
}

void add_fit(int n, double* total, const LeafFit& fit) { add_fit_with(n, total, fit, LookupInMemory(fit)); }

const Kernels KERNELS = {"vector", sum, sum_at, scalar::sum_of_squares, next_residuals, add_fit, split_block, add_block};

}  // namespace vector

#if defined(__x86_64__)
#define BARTMACHINE_AVX2_KERNELS
#if defined(__clang__)
#pragma clang attribute push(__attribute__((target("avx2,fma"))), apply_to = function)
#else
#pragma GCC push_options
#pragma GCC target("avx2,fma")
#endif

namespace avx2 {

struct Bits4 {
  __m256i v;
  static Bits4 load(const std::int64_t* p) { return {_mm256_loadu_si256(reinterpret_cast<const __m256i*>(p))}; }
  void store(std::int64_t* p) const { _mm256_storeu_si256(reinterpret_cast<__m256i*>(p), v); }
  Bits4 both(const Bits4& o) const { return {_mm256_and_si256(v, o.v)}; }
  Bits4 without(const Bits4& o) const { return {_mm256_andnot_si256(o.v, v)}; }
};

struct Numbers4 {
  __m256d v;
  static Numbers4 of(double x0, double x1, double x2, double x3) { return {_mm256_set_pd(x3, x2, x1, x0)}; }
  static Numbers4 load(const double* p) { return {_mm256_loadu_pd(p)}; }
  void store(double* p) const { _mm256_storeu_pd(p, v); }
  Numbers4 operator+(const Numbers4& o) const { return {_mm256_add_pd(v, o.v)}; }
  Numbers4 operator-(const Numbers4& o) const { return {_mm256_sub_pd(v, o.v)}; }
  double total() const {
    double s[4];
    store(s);
    return ((s[0] + s[1]) + s[2]) + s[3];
  }
  Bits4 at_most(const Numbers4& o) const { return {_mm256_castpd_si256(_mm256_cmp_pd(v, o.v, _CMP_LE_OQ))}; }
  Bits4 above(const Numbers4& o) const { return {_mm256_castpd_si256(_mm256_cmp_pd(v, o.v, _CMP_GT_OQ))}; }
  Numbers4 where(const Bits4& m) const { return {_mm256_and_pd(v, _mm256_castsi256_pd(m.v))}; }
};

#include "bart_kernels_vector.h"

// std::fma is a function call without the fma instruction
double sum_of_squares(const double* x, int n) {
  __m256d s = _mm256_setzero_pd();
  const int end = n - n % 4;
  for (int i = 0; i < end; i += 4) {
    const __m256d v = _mm256_loadu_pd(x + i);
    s = _mm256_fmadd_pd(v, v, s);
  }
  double lanes[4];
  _mm256_storeu_pd(lanes, s);
  double total = ((lanes[0] + lanes[1]) + lanes[2]) + lanes[3];
  for (int i = end; i < n; i++) {
    const __m128d v = _mm_set_sd(x[i]);
    total = _mm_cvtsd_f64(_mm_fmadd_sd(v, v, _mm_set_sd(total)));
  }
  return total;
}

// Most trees have at most 4 leaves: their values fit in one register, from which a permutation takes those of 4 records
struct LookupInRegister {
  __m256i value;
  explicit LookupInRegister(const LeafFit& fit) : value(_mm256_castpd_si256(_mm256_loadu_pd(fit.value))) {}
  Numbers4 get(const std::uint16_t* leaf) const {
    const __m256i l = _mm256_cvtepu16_epi64(_mm_loadl_epi64(reinterpret_cast<const __m128i*>(leaf)));
    // number l of the doubles is numbers 2 l and 2 l + 1 of the 32-bit halves
    const __m256i halves = _mm256_add_epi64(_mm256_or_si256(_mm256_slli_epi64(l, 1), _mm256_slli_epi64(l, 33)),
                                            _mm256_set1_epi64x(std::int64_t{1} << 32));
    return {_mm256_castsi256_pd(_mm256_permutevar8x32_epi32(value, halves))};
  }
};

void next_residuals(int n, const double* y, double* total, double* r, const LeafFit& in, const LeafFit& out) {
  const bool in_small = !in.leaf || in.num_values <= 4, out_small = out.num_values <= 4;
  if (in_small && out_small) {
    next_residuals_with(n, y, total, r, in, out, LookupInRegister(in.leaf ? in : out), LookupInRegister(out));
  } else if (in_small) {
    next_residuals_with(n, y, total, r, in, out, LookupInRegister(in.leaf ? in : out), LookupInMemory(out));
  } else if (out_small) {
    next_residuals_with(n, y, total, r, in, out, LookupInMemory(in), LookupInRegister(out));
  } else {
    next_residuals_with(n, y, total, r, in, out, LookupInMemory(in), LookupInMemory(out));
  }
}

void add_fit(int n, double* total, const LeafFit& fit) {
  if (fit.num_values <= 4) {
    add_fit_with(n, total, fit, LookupInRegister(fit));
  } else {
    add_fit_with(n, total, fit, LookupInMemory(fit));
  }
}

const Kernels KERNELS = {"avx2", sum, sum_at, sum_of_squares, next_residuals, add_fit, split_block, add_block};

}  // namespace avx2

#if defined(__clang__)
#pragma clang attribute pop
#else
#pragma GCC pop_options
#endif
#endif

#endif

std::vector<const Kernels*> available() {
  std::vector<const Kernels*> out{&scalar::KERNELS};
#ifdef BARTMACHINE_VECTOR_KERNELS
  out.push_back(&vector::KERNELS);
#endif
#ifdef BARTMACHINE_AVX2_KERNELS
  // every processor with AVX2 but a few has the fma instructions
  __builtin_cpu_init();
  if (__builtin_cpu_supports("avx2") && __builtin_cpu_supports("fma")) {
    out.push_back(&avx2::KERNELS);
  }
#endif
  return out;
}

std::atomic<const Kernels*>& current() {
  static std::atomic<const Kernels*> k{available().back()};
  return k;
}

}  // namespace

const Kernels& kernels() { return *current().load(std::memory_order_relaxed); }

std::vector<std::string> kernel_names() {
  std::vector<std::string> names;
  for (const Kernels* k : available()) {
    names.push_back(k->name);
  }
  return names;
}

bool use_kernels(const std::string& name) {
  for (const Kernels* k : available()) {
    if (name == k->name) {
      current().store(k);
      return true;
    }
  }
  return false;
}

}  // namespace bart
