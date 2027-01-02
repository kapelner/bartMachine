#include "bart_core.h"
#include "bart_kernels.h"

#include "bart_elementary.h"
#include "bart_math.h"

#include <algorithm>
#include <atomic>
#include <type_traits>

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
    s[i % 4] = exact_fma(x[i], x[i], s[i % 4]);
  }
  double total = combine(s);
  for (int i = end; i < n; i++) {
    total = exact_fma(x[i], x[i], total);
  }
  return total;
}

double dot(const double* x, const double* y, int n) {
  double s[4] = {0, 0, 0, 0};
  const int end = n - n % 4;
  for (int i = 0; i < end; i++) {
    s[i % 4] += x[i] * y[i];
  }
  double total = combine(s);
  for (int i = end; i < n; i++) {
    total += x[i] * y[i];
  }
  return total;
}

void subtract_multiple(double* y, double factor, const double* x, int n) {
  for (int i = 0; i < n; i++) {
    y[i] -= factor * x[i];
  }
}

void dot_4(const double* x, std::ptrdiff_t stride, const double* y, int n, double* out) {
  for (int k = 0; k < 4; k++) {
    out[k] = dot(x + k * stride, y, n);
  }
}

void subtract_multiples_4(double* y, const double* factors, const double* x, std::ptrdiff_t stride, int n) {
  for (int k = 0; k < 4; k++) {
    subtract_multiple(y, factors[k], x + k * stride, n);
  }
}

void next_residuals(int n, double* r, const LeafFit& in, const LeafFit& out) {
  for (int i = 0; i < n; i++) {
    const double rest = in.leaf ? r[i] - in.value[in.leaf[i]] : r[i];
    r[i] = rest + out.value[out.leaf[i]];
  }
}

int split_sums(int n, const double* r, const std::uint16_t* codes, std::uint16_t shift, std::uint16_t last_left, double sums[2]) {
  double left[4] = {0, 0, 0, 0}, right[4] = {0, 0, 0, 0};
  int num_left = 0;
  for (int i = 0; i < n; i++) {
    const bool goes_left = static_cast<std::uint16_t>(codes[i] + shift) <= last_left;
    num_left += goes_left ? 1 : 0;
    left[i % 4] += goes_left ? r[i] : 0.0;
    right[i % 4] += goes_left ? 0.0 : r[i];
  }
  sums[0] = combine(left);
  sums[1] = combine(right);
  return num_left;
}

// without a branch, which the processor could not predict: every record is written to both sides, and only the right one moves on
template <class T, class Of>
int split_to_sides(int n, const int* __restrict records, const std::uint16_t* __restrict codes, std::uint16_t shift, std::uint16_t last_left, T* __restrict left,
                   T* __restrict right, const Of& of) {
  int l = 0, k = 0;
  for (int at = 0; at < n; at++) {
    const int i = records[at], goes_left = static_cast<std::uint16_t>(codes[i] + shift) <= last_left ? 1 : 0;
    left[l] = right[k] = of(i);
    l += goes_left;
    k += 1 - goes_left;
  }
  return l;
}

int split_rows(int n, const int* records, const std::uint16_t* codes, std::uint16_t shift, std::uint16_t last_left, int* left, int* right) {
  return split_to_sides(n, records, codes, shift, last_left, left, right, [](int i) { return i; });
}

int split_values(int n, const int* records, const double* r, const std::uint16_t* codes, std::uint16_t shift, std::uint16_t last_left, double* left, double* right) {
  return split_to_sides(n, records, codes, shift, last_left, left, right, [r](int i) { return r[i]; });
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

void label_records(const RankedSplit* splits, int num_splits, const std::int16_t* codes, std::uint16_t* label) {
  for (int i = 0; i < BLOCK; i++) {
    label[i] = splits[0].at;
  }
  for (const RankedSplit* s = splits; s < splits + num_splits; s++) {
    const std::int16_t* code = codes + static_cast<std::ptrdiff_t>(s->column) * BLOCK;
    for (int i = 0; i < BLOCK; i++) {
      const std::uint16_t next = code[i] > s->rank ? s->right : s->left;
      label[i] = label[i] == s->at ? next : label[i];
    }
  }
}

std::uint64_t at_most(const std::int16_t* codes, std::int16_t rank) {
  std::uint64_t bits = 0;
  for (int i = 0; i < BLOCK; i++) {
    bits |= static_cast<std::uint64_t>(codes[i] <= rank ? 1 : 0) << i;
  }
  return bits;
}

void normal_cdfs(const double* x, double* out, int n) {
  for (int i = 0; i < n; i++) {
    out[i] = normal_cdf(x[i]);
  }
}

void normal_cdfs_unclamped(const double* x, double* out, int n) {
  for (int i = 0; i < n; i++) {
    out[i] = normal_cdf_unclamped(x[i]);
  }
}

void exps(const double* x, double* out, int n) {
  for (int i = 0; i < n; i++) {
    out[i] = portable_exp(x[i]);
  }
}

void logs(const double* x, double* out, int n) {
  for (int i = 0; i < n; i++) {
    out[i] = portable_log(x[i]);
  }
}

void count_highest(const double* g, const double* e, int d, int n, int* counts) {
  std::fill(counts, counts + d + 1, 0);
  for (int i = 0; i < n; i++) {
    int best = d;
    double highest = 0;
    for (int k = 0; k < d; k++) {
      const double w = g[k] + e[static_cast<std::ptrdiff_t>(k) * n + i];
      if (w > highest) {
        highest = w;
        best = k;
      }
    }
    counts[best]++;
  }
}

void add_vectors(double* total, const double* const* x, int num, int n) {
  for (int k = 0; k < num; k++) {
    for (int i = 0; i < n; i++) {
      total[i] += x[k][i];
    }
  }
}

int keep_between(const double* x, int n, double low, double high, double* kept, int* below) {
  int less = 0, in = 0, nans = 0;
  for (int i = 0; i < n; i++) {  // without branches: every number is stored, and the next one overwrites it if it is not kept
    const double v = x[i];
    less += v < low;
    nans += v != v;
    kept[in] = v;
    in += (v >= low) & (v <= high);
  }
  *below = less;
  return nans == 0 ? in : -1;
}

const Kernels KERNELS = {"scalar", sum, sum_at, sum_of_squares, dot, subtract_multiple, dot_4, subtract_multiples_4, next_residuals, split_sums, split_rows, split_values, add_fit, split_block, add_block, label_records, normal_cdfs, normal_cdfs_unclamped, exps, logs, count_highest, add_vectors, at_most, keep_between};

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

typedef std::int16_t Short8 __attribute__((vector_size(16)));
typedef std::int16_t Short8Memory __attribute__((vector_size(16), aligned(2), may_alias));

struct Shorts16 {
  Short8 a, b;
  static Shorts16 of(std::int16_t v) { return {Short8{v, v, v, v, v, v, v, v}, Short8{v, v, v, v, v, v, v, v}}; }
  static Shorts16 load(const std::int16_t* p) {
    return {*reinterpret_cast<const Short8Memory*>(p), *reinterpret_cast<const Short8Memory*>(p + 8)};
  }
  void store(std::uint16_t* p) const {
    *reinterpret_cast<Short8Memory*>(p) = a;
    *reinterpret_cast<Short8Memory*>(p + 8) = b;
  }
  Shorts16 equal(const Shorts16& o) const { return {a == o.a, b == o.b}; }
  Shorts16 above(const Shorts16& o) const { return {a > o.a, b > o.b}; }
  Shorts16 operator+(const Shorts16& o) const { return {a + o.a, b + o.b}; }
  // yes where the mask is set, this elsewhere
  Shorts16 replace(const Shorts16& mask, const Shorts16& yes) const {
    return {(a & ~mask.a) | (yes.a & mask.a), (b & ~mask.b) | (yes.b & mask.b)};
  }
};

struct Bits4 {
  Int2 a, b;
  static Bits4 load(const std::int64_t* p) {
    return {*reinterpret_cast<const Int2Memory*>(p), *reinterpret_cast<const Int2Memory*>(p + 2)};
  }
  void store(std::int64_t* p) const {
    *reinterpret_cast<Int2Memory*>(p) = a;
    *reinterpret_cast<Int2Memory*>(p + 2) = b;
  }
  bool all() const { return (a[0] & a[1] & b[0] & b[1]) == -1; }
  Bits4 both(const Bits4& o) const { return {a & o.a, b & o.b}; }
  Bits4 minus(const Bits4& o) const { return {a - o.a, b - o.b}; }
  Bits4 without(const Bits4& o) const { return {a & ~o.a, b & ~o.b}; }
};

// Masks of 16 numbers of 16 bits as masks of 64 bits, 4 at a time
struct Masks16 {
  Short8 a, b;
  explicit Masks16(const Shorts16& m) : a(m.a), b(m.b) {}
  Bits4 of4(int quarter) const {
    const Short8& half = quarter < 2 ? a : b;
    const int at = 4 * (quarter % 2);
    return {Int2{half[at], half[at + 1]}, Int2{half[at + 2], half[at + 3]}};
  }
};

struct Numbers4 {
  Double2 a, b;
  static constexpr int SIZE = 4;
  static Numbers4 of(double x0, double x1, double x2, double x3) { return {Double2{x0, x1}, Double2{x2, x3}}; }
  static Numbers4 same(double v) { return {Double2{v, v}, Double2{v, v}}; }
  static Numbers4 load(const double* p) {
    return {*reinterpret_cast<const Double2Memory*>(p), *reinterpret_cast<const Double2Memory*>(p + 2)};
  }
  void store(double* p) const {
    *reinterpret_cast<Double2Memory*>(p) = a;
    *reinterpret_cast<Double2Memory*>(p + 2) = b;
  }
  Numbers4 operator+(const Numbers4& o) const { return {a + o.a, b + o.b}; }
  Numbers4 operator-(const Numbers4& o) const { return {a - o.a, b - o.b}; }
  Numbers4 operator*(const Numbers4& o) const { return {a * o.a, b * o.b}; }
  Numbers4 operator/(const Numbers4& o) const { return {a / o.a, b / o.b}; }
  // adds the lowest bits of o to the exponents
  Numbers4 add_to_exponent(const Numbers4& o) const {
    return {reinterpret_cast<Double2>(reinterpret_cast<Int2>(a) + (reinterpret_cast<Int2>(o.a) << 52)),
            reinterpret_cast<Double2>(reinterpret_cast<Int2>(b) + (reinterpret_cast<Int2>(o.b) << 52))};
  }
  // of positive normal numbers 2^k m, m in [1, 2): m, and k + 1023 in the lowest bits of 2^52
  Numbers4 mantissas() const {
    const auto of = [](const Double2& v) {
      return reinterpret_cast<Double2>((reinterpret_cast<Int2>(v) & 0xFFFFFFFFFFFFFLL) | 0x3FF0000000000000LL);
    };
    return {of(a), of(b)};
  }
  Numbers4 biased_exponents() const {
    const auto of = [](const Double2& v) { return reinterpret_cast<Double2>((reinterpret_cast<Int2>(v) >> 52) | 0x4330000000000000LL); };
    return {of(a), of(b)};
  }
  static Numbers4 choose(const Bits4& m, const Numbers4& yes, const Numbers4& no) {
    return {reinterpret_cast<Double2>((reinterpret_cast<Int2>(yes.a) & m.a) | (reinterpret_cast<Int2>(no.a) & ~m.a)),
            reinterpret_cast<Double2>((reinterpret_cast<Int2>(yes.b) & m.b) | (reinterpret_cast<Int2>(no.b) & ~m.b))};
  }
  double total() const { return ((a[0] + a[1]) + b[0]) + b[1]; }
  Bits4 at_most(const Numbers4& o) const { return {reinterpret_cast<Int2>(a <= o.a), reinterpret_cast<Int2>(b <= o.b)}; }
  Bits4 above(const Numbers4& o) const { return {reinterpret_cast<Int2>(a > o.a), reinterpret_cast<Int2>(b > o.b)}; }
  // zero where the mask is zero
  Numbers4 where(const Bits4& m) const {
    return {reinterpret_cast<Double2>(reinterpret_cast<Int2>(a) & m.a), reinterpret_cast<Double2>(reinterpret_cast<Int2>(b) & m.b)};
  }
  Numbers4 where_not(const Bits4& m) const {
    return {reinterpret_cast<Double2>(reinterpret_cast<Int2>(a) & ~m.a), reinterpret_cast<Double2>(reinterpret_cast<Int2>(b) & ~m.b)};
  }
};

#include "bart_kernels_vector.h"

void next_residuals(int n, double* r, const LeafFit& in, const LeafFit& out) {
  next_residuals_with(n, r, in, out, LookupInMemory(in), LookupInMemory(out));
}

void add_fit(int n, double* total, const LeafFit& fit) { add_fit_with(n, total, fit, LookupInMemory(fit)); }

#if defined(__SSE2__)
std::uint64_t at_most(const std::int16_t* codes, std::int16_t rank) {
  const __m128i ranks = _mm_set1_epi16(rank);
  std::uint64_t above = 0;
  for (int i = 0; i < BLOCK; i += 16) {
    const __m128i a = _mm_cmpgt_epi16(_mm_loadu_si128(reinterpret_cast<const __m128i*>(codes + i)), ranks);
    const __m128i b = _mm_cmpgt_epi16(_mm_loadu_si128(reinterpret_cast<const __m128i*>(codes + i + 8)), ranks);
    above |= static_cast<std::uint64_t>(static_cast<unsigned>(_mm_movemask_epi8(_mm_packs_epi16(a, b)))) << i;
  }
  return ~above;
}
#else
using scalar::at_most;
#endif

using scalar::keep_between;

const Kernels KERNELS = {"vector", sum, sum_at, scalar::sum_of_squares, dot, subtract_multiple, dot_4, subtract_multiples_4, next_residuals, split_sums, scalar::split_rows, scalar::split_values, add_fit, split_block, add_block, label_records, normal_cdfs, normal_cdfs_unclamped, exps, logs, count_highest, add_vectors, at_most, keep_between};

}  // namespace vector

// Not with GCC on 64-bit Windows (MinGW, R's Rtools): it cannot keep the stack 32-byte aligned there (GCC bug 54412), so a spilled AVX
// register can be stored with an aligned move to a misaligned address, and the process crashes. That is what ended R on Windows at its
// first model with threads (R-CMD-check of 2.2.0 and 2.3.0; the "windows kernels" job of R-CMD-check: 20 fits ran with the scalar and
// vector kernels and crashed with avx2). The vector kernels give the same bits. MSVC does not define __x86_64__, so it never built them.
#if defined(__x86_64__) && !(defined(_WIN32) && defined(__GNUC__) && !defined(__clang__))
#define BARTMACHINE_AVX2_KERNELS
#if defined(__clang__)
#pragma clang attribute push(__attribute__((target("avx2,fma"))), apply_to = function)
#else
#pragma GCC push_options
#pragma GCC target("avx2,fma")
#endif

namespace avx2 {

struct Shorts16 {
  __m256i v;
  static Shorts16 of(std::int16_t x) { return {_mm256_set1_epi16(x)}; }
  static Shorts16 load(const std::int16_t* p) { return {_mm256_loadu_si256(reinterpret_cast<const __m256i*>(p))}; }
  void store(std::uint16_t* p) const { _mm256_storeu_si256(reinterpret_cast<__m256i*>(p), v); }
  Shorts16 equal(const Shorts16& o) const { return {_mm256_cmpeq_epi16(v, o.v)}; }
  Shorts16 above(const Shorts16& o) const { return {_mm256_cmpgt_epi16(v, o.v)}; }
  Shorts16 operator+(const Shorts16& o) const { return {_mm256_add_epi16(v, o.v)}; }
  Shorts16 replace(const Shorts16& mask, const Shorts16& yes) const { return {_mm256_blendv_epi8(v, yes.v, mask.v)}; }
};

struct Bits4 {
  __m256i v;
  static Bits4 load(const std::int64_t* p) { return {_mm256_loadu_si256(reinterpret_cast<const __m256i*>(p))}; }
  void store(std::int64_t* p) const { _mm256_storeu_si256(reinterpret_cast<__m256i*>(p), v); }
  Bits4 both(const Bits4& o) const { return {_mm256_and_si256(v, o.v)}; }
  bool all() const { return _mm256_movemask_epi8(v) == -1; }
  Bits4 minus(const Bits4& o) const { return {_mm256_sub_epi64(v, o.v)}; }
  Bits4 without(const Bits4& o) const { return {_mm256_andnot_si256(o.v, v)}; }
};

struct Masks16 {
  __m128i low, high;
  explicit Masks16(const Shorts16& m) : low(_mm256_castsi256_si128(m.v)), high(_mm256_extracti128_si256(m.v, 1)) {}
  Bits4 of4(int quarter) const {
    const __m128i half = quarter < 2 ? low : high;
    return {_mm256_cvtepi16_epi64(quarter % 2 == 0 ? half : _mm_unpackhi_epi64(half, half))};
  }
};

struct Numbers4 {
  __m256d v;
  static constexpr int SIZE = 4;
  static Numbers4 of(double x0, double x1, double x2, double x3) { return {_mm256_set_pd(x3, x2, x1, x0)}; }
  static Numbers4 same(double v) { return {_mm256_set1_pd(v)}; }
  static Numbers4 load(const double* p) { return {_mm256_loadu_pd(p)}; }
  void store(double* p) const { _mm256_storeu_pd(p, v); }
  Numbers4 operator+(const Numbers4& o) const { return {_mm256_add_pd(v, o.v)}; }
  Numbers4 operator-(const Numbers4& o) const { return {_mm256_sub_pd(v, o.v)}; }
  Numbers4 operator*(const Numbers4& o) const { return {_mm256_mul_pd(v, o.v)}; }
  Numbers4 operator/(const Numbers4& o) const { return {_mm256_div_pd(v, o.v)}; }
  // adds the lowest bits of o to the exponents
  Numbers4 add_to_exponent(const Numbers4& o) const {
    return {_mm256_castsi256_pd(_mm256_add_epi64(_mm256_castpd_si256(v), _mm256_slli_epi64(_mm256_castpd_si256(o.v), 52)))};
  }
  // of positive normal numbers 2^k m, m in [1, 2): m, and k + 1023 in the lowest bits of 2^52
  Numbers4 mantissas() const {
    return {_mm256_castsi256_pd(_mm256_or_si256(_mm256_and_si256(_mm256_castpd_si256(v), _mm256_set1_epi64x(0xFFFFFFFFFFFFFLL)),
                                                _mm256_set1_epi64x(0x3FF0000000000000LL)))};
  }
  Numbers4 biased_exponents() const {
    return {_mm256_castsi256_pd(_mm256_or_si256(_mm256_srli_epi64(_mm256_castpd_si256(v), 52), _mm256_set1_epi64x(0x4330000000000000LL)))};
  }
  static Numbers4 choose(const Bits4& m, const Numbers4& yes, const Numbers4& no) { return {_mm256_blendv_pd(no.v, yes.v, _mm256_castsi256_pd(m.v))}; }
  double total() const {
    double s[4];
    store(s);
    return ((s[0] + s[1]) + s[2]) + s[3];
  }
  Bits4 at_most(const Numbers4& o) const { return {_mm256_castpd_si256(_mm256_cmp_pd(v, o.v, _CMP_LE_OQ))}; }
  Bits4 above(const Numbers4& o) const { return {_mm256_castpd_si256(_mm256_cmp_pd(v, o.v, _CMP_GT_OQ))}; }
  Numbers4 where(const Bits4& m) const { return {_mm256_and_pd(v, _mm256_castsi256_pd(m.v))}; }
  Numbers4 where_not(const Bits4& m) const { return {_mm256_andnot_pd(_mm256_castsi256_pd(m.v), v)}; }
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

// Most trees have at most 4 leaves and nearly all at most 8: their values fit in one or two registers, from which permutations take those of 4
// records. The permutation counts in 32-bit halves: number l of the doubles is halves 2 l and 2 l + 1, which are computed for 16 records at once.
struct HalvesOf16 {
  alignas(32) std::uint8_t halves[32];
  explicit HalvesOf16(const std::uint16_t* leaf) {
    const __m256i twice = _mm256_slli_epi16(_mm256_loadu_si256(reinterpret_cast<const __m256i*>(leaf)), 1);
    _mm256_store_si256(reinterpret_cast<__m256i*>(halves),
                       _mm256_or_si256(_mm256_or_si256(twice, _mm256_slli_epi16(twice, 8)), _mm256_set1_epi16(1 << 8)));
  }
  __m256i of4(int quarter) const { return _mm256_cvtepu8_epi32(_mm_loadl_epi64(reinterpret_cast<const __m128i*>(halves + 8 * quarter))); }
};

struct LookupIn4 {
  typedef HalvesOf16 Labels;
  __m256i value;
  explicit LookupIn4(const LeafFit& fit) : value(_mm256_castpd_si256(_mm256_loadu_pd(fit.value))) {}
  Numbers4 get(const Labels& labels, int quarter) const {
    return {_mm256_castsi256_pd(_mm256_permutevar8x32_epi32(value, labels.of4(quarter)))};
  }
};

struct LookupIn8 {
  typedef HalvesOf16 Labels;
  __m256i low, high;
  explicit LookupIn8(const LeafFit& fit) {
    double v[8] = {0, 0, 0, 0, 0, 0, 0, 0};
    for (int i = 0; i < fit.num_values; i++) {
      v[i] = fit.value[i];
    }
    low = _mm256_loadu_si256(reinterpret_cast<const __m256i*>(v));
    high = _mm256_loadu_si256(reinterpret_cast<const __m256i*>(v + 4));
  }
  Numbers4 get(const Labels& labels, int quarter) const {
    const __m256i at = labels.of4(quarter);  // the permutations read the last 3 bits; the next one tells the register
    return {_mm256_blendv_pd(_mm256_castsi256_pd(_mm256_permutevar8x32_epi32(low, at)), _mm256_castsi256_pd(_mm256_permutevar8x32_epi32(high, at)),
                             _mm256_castsi256_pd(_mm256_slli_epi32(at, 28)))};
  }
};

struct LookupInAny {
  struct Labels {
    const std::uint16_t* leaf;
    explicit Labels(const std::uint16_t* l) : leaf(l) {}
  };
  LookupInMemory values;
  explicit LookupInAny(const LeafFit& fit) : values(fit) {}
  Numbers4 get(const Labels& labels, int quarter) const { return values.get(labels.leaf + 4 * quarter); }
};

struct NoLookup {
  struct Labels {
    explicit Labels(const std::uint16_t*) {}
  };
};
Numbers4 minus(const Numbers4& t, const NoLookup&, const NoLookup::Labels&, int) { return t; }
template <class Lookup>
Numbers4 minus(const Numbers4& t, const Lookup& lookup, const typename Lookup::Labels& labels, int quarter) {
  return t - lookup.get(labels, quarter);
}

template <class F>
void with_lookup(const LeafFit& fit, F f) {
  if (fit.num_values <= 4) {
    f(LookupIn4(fit));
  } else if (fit.num_values <= 8) {
    f(LookupIn8(fit));
  } else {
    f(LookupInAny(fit));
  }
}

template <class In, class Out>
void next_residuals_by_16(int n, double* __restrict r, const LeafFit& in, const LeafFit& out,
                          const In& in_lookup, const Out& out_lookup) {
  const int end = n - n % 16;
  for (int i = 0; i < end; i += 16) {
    const typename In::Labels in_labels(in.leaf + (in.leaf ? i : 0));
    const typename Out::Labels out_labels(out.leaf + i);
    for (int q = 0; q < 4; q++) {
      const int at = i + 4 * q;
      (minus(Numbers4::load(r + at), in_lookup, in_labels, q) + out_lookup.get(out_labels, q)).store(r + at);
    }
  }
  if (end < n) {
    next_residuals_with(n - end, r + end, {in.leaf ? in.leaf + end : nullptr, in.value, in.num_values},
                        {out.leaf + end, out.value, out.num_values}, LookupInMemory(in), LookupInMemory(out));
  }
}

void next_residuals(int n, double* r, const LeafFit& in, const LeafFit& out) {
  with_lookup(out, [&](const auto& out_lookup) {
    if (in.leaf) {
      with_lookup(in, [&](const auto& in_lookup) { next_residuals_by_16(n, r, in, out, in_lookup, out_lookup); });
    } else {
      next_residuals_by_16(n, r, in, out, NoLookup(), out_lookup);
    }
  });
}

void add_fit(int n, double* __restrict total, const LeafFit& fit) {
  const int end = n - n % 16;
  with_lookup(fit, [&](const auto& lookup) {
    typedef typename std::decay<decltype(lookup)>::type Lookup;
    for (int i = 0; i < end; i += 16) {
      const typename Lookup::Labels labels(fit.leaf + i);
      for (int q = 0; q < 4; q++) {
        (Numbers4::load(total + i + 4 * q) + lookup.get(labels, q)).store(total + i + 4 * q);
      }
    }
  });
  add_fit_with(n - end, total + end, {fit.leaf + end, fit.value, fit.num_values}, LookupInMemory(fit));
}

std::uint64_t at_most(const std::int16_t* codes, std::int16_t rank) {
  const __m256i ranks = _mm256_set1_epi16(rank);
  std::uint64_t above = 0;
  for (int i = 0; i < BLOCK; i += 32) {
    const __m256i a = _mm256_cmpgt_epi16(_mm256_loadu_si256(reinterpret_cast<const __m256i*>(codes + i)), ranks);
    const __m256i b = _mm256_cmpgt_epi16(_mm256_loadu_si256(reinterpret_cast<const __m256i*>(codes + i + 16)), ranks);
    const __m256i both = _mm256_permute4x64_epi64(_mm256_packs_epi16(a, b), 0xD8);
    above |= static_cast<std::uint64_t>(static_cast<std::uint32_t>(_mm256_movemask_epi8(both))) << i;
  }
  return ~above;
}

int keep_between(const double* x, int n, double low, double high, double* kept, int* below) {
  // for each set of the 4 numbers to keep: the halves of these numbers, moved to the front
  static constexpr std::uint8_t TO_FRONT[16][8] = {
      {0, 0, 0, 0, 0, 0, 0, 0}, {0, 1, 0, 0, 0, 0, 0, 0}, {2, 3, 0, 0, 0, 0, 0, 0}, {0, 1, 2, 3, 0, 0, 0, 0},
      {4, 5, 0, 0, 0, 0, 0, 0}, {0, 1, 4, 5, 0, 0, 0, 0}, {2, 3, 4, 5, 0, 0, 0, 0}, {0, 1, 2, 3, 4, 5, 0, 0},
      {6, 7, 0, 0, 0, 0, 0, 0}, {0, 1, 6, 7, 0, 0, 0, 0}, {2, 3, 6, 7, 0, 0, 0, 0}, {0, 1, 2, 3, 6, 7, 0, 0},
      {4, 5, 6, 7, 0, 0, 0, 0}, {0, 1, 4, 5, 6, 7, 0, 0}, {2, 3, 4, 5, 6, 7, 0, 0}, {0, 1, 2, 3, 4, 5, 6, 7}};
  static constexpr int SIZE[16] = {0, 1, 1, 2, 1, 2, 2, 3, 1, 2, 2, 3, 2, 3, 3, 4};
  const __m256d lows = _mm256_set1_pd(low), highs = _mm256_set1_pd(high);
  __m256i less = _mm256_setzero_si256();
  __m256d nans = _mm256_setzero_pd();
  int in = 0;
  const int end = n - n % 4;
  for (int i = 0; i < end; i += 4) {
    const __m256d v = _mm256_loadu_pd(x + i);
    less = _mm256_sub_epi64(less, _mm256_castpd_si256(_mm256_cmp_pd(v, lows, _CMP_LT_OQ)));
    nans = _mm256_or_pd(nans, _mm256_cmp_pd(v, v, _CMP_UNORD_Q));
    const int keep = _mm256_movemask_pd(_mm256_and_pd(_mm256_cmp_pd(v, lows, _CMP_GE_OQ), _mm256_cmp_pd(v, highs, _CMP_LE_OQ)));
    const __m256i order = _mm256_cvtepu8_epi32(_mm_loadl_epi64(reinterpret_cast<const __m128i*>(TO_FRONT[keep])));
    _mm256_storeu_ps(reinterpret_cast<float*>(kept + in), _mm256_permutevar8x32_ps(_mm256_castpd_ps(v), order));  // in <= i, so there is room for 4
    in += SIZE[keep];
  }
  int rest = 0;
  const int kept_of_rest = scalar::keep_between(x + end, n - end, low, high, kept + in, &rest);
  if (kept_of_rest < 0 || _mm256_movemask_pd(nans) != 0) {
    return -1;
  }
  std::int64_t counts[4];
  _mm256_storeu_si256(reinterpret_cast<__m256i*>(counts), less);
  *below = static_cast<int>(counts[0] + counts[1] + counts[2] + counts[3]) + rest;
  return in + kept_of_rest;
}

// For each set of 8 numbers, the places of those in it, and then zeros: a permutation that moves them to the front
struct PlacesOfSets {
  std::uint8_t of[256][8];
  constexpr PlacesOfSets() : of() {
    for (int set = 0; set < 256; set++) {
      int num = 0;
      for (int i = 0; i < 8; i++) {
        if (set >> i & 1) {
          of[set][num++] = static_cast<std::uint8_t>(i);
        }
      }
    }
  }
};
constexpr PlacesOfSets PLACES;

// Which of the 8 records go left, as bits. One load for each code: a gather would read 2 bytes beyond the last one.
inline unsigned left_of_8(const int* records, const std::uint16_t* codes, __m128i shifts, __m128i limit) {
  const auto code = [&](int i) { return static_cast<short>(codes[records[i]]); };
  const __m128i shifted = _mm_add_epi16(_mm_setr_epi16(code(0), code(1), code(2), code(3), code(4), code(5), code(6), code(7)), shifts);
  const __m128i goes_left = _mm_cmpeq_epi16(_mm_min_epu16(shifted, limit), shifted);
  return static_cast<unsigned>(_mm_movemask_epi8(_mm_packs_epi16(goes_left, _mm_setzero_si128())));
}

int split_rows(int n, const int* records, const std::uint16_t* codes, std::uint16_t shift, std::uint16_t last_left, int* left, int* right) {
  const __m128i shifts = _mm_set1_epi16(static_cast<short>(shift)), limit = _mm_set1_epi16(static_cast<short>(last_left));
  int l = 0;
  const int end = n - n % 8;
  for (int at = 0; at < end; at += 8) {
    const unsigned set = left_of_8(records + at, codes, shifts, limit);
    const __m256i v = _mm256_loadu_si256(reinterpret_cast<const __m256i*>(records + at));
    const auto to_front = [&](unsigned which) {
      return _mm256_permutevar8x32_epi32(v, _mm256_cvtepu8_epi32(_mm_loadl_epi64(reinterpret_cast<const __m128i*>(PLACES.of[which]))));
    };
    _mm256_storeu_si256(reinterpret_cast<__m256i*>(left + l), to_front(set));
    _mm256_storeu_si256(reinterpret_cast<__m256i*>(right + (at - l)), to_front(set ^ 0xFF));
    l += __builtin_popcount(set);
  }
  return l + scalar::split_rows(n - end, records + end, codes, shift, last_left, left + l, right + (end - l));
}

const Kernels KERNELS = {"avx2", sum, sum_at, sum_of_squares, dot, subtract_multiple, dot_4, subtract_multiples_4, next_residuals, split_sums, split_rows, scalar::split_values, add_fit, split_block, add_block, label_records, normal_cdfs, normal_cdfs_unclamped, exps, logs, count_highest, add_vectors, at_most, keep_between};

}  // namespace avx2

#if defined(__clang__)
#pragma clang attribute pop
#else
#pragma GCC pop_options
#endif

// GCC 7 does not know "avx512vbmi2", which available() asks for
#if defined(__clang__) || __GNUC__ >= 8
#define BARTMACHINE_AVX512_KERNELS

// The few loops that registers of 8 numbers make faster (cpp_tests/bench_candidates.cpp, metadata/compiled_code/DECISIONS.md); the others are those of AVX2. No
// number is added to its neighbours here, so the width does not change the results.
#if defined(__clang__)
#pragma clang attribute push(__attribute__((target("avx2,fma,popcnt,avx512f,avx512vl,avx512bw,avx512dq"))), apply_to = function)
#else
#pragma GCC push_options
#pragma GCC target("avx2,fma,popcnt,avx512f,avx512vl,avx512bw,avx512dq")
#endif

namespace avx512 {

constexpr int MOST_LEAVES = 16;

// The values of up to 8 or 16 leaves in registers, from which a permutation takes those of 8 records
struct LookupIn8 {
  __m512d value;
  explicit LookupIn8(const LeafFit& fit) : value(_mm512_maskz_loadu_pd(static_cast<__mmask8>((1U << fit.num_values) - 1), fit.value)) {}
  __m512d get(__m512i leaf) const { return _mm512_permutexvar_pd(leaf, value); }
};
struct LookupIn16 {
  __m512d low, high;
  explicit LookupIn16(const LeafFit& fit)
      : low(_mm512_loadu_pd(fit.value)), high(_mm512_maskz_loadu_pd(static_cast<__mmask8>((1U << (fit.num_values - 8)) - 1), fit.value + 8)) {}
  __m512d get(__m512i leaf) const { return _mm512_permutex2var_pd(low, leaf, high); }
};

template <class F>
void with_lookup(const LeafFit& fit, F f) {
  if (fit.num_values <= 8) {
    f(LookupIn8(fit));
  } else {
    f(LookupIn16(fit));
  }
}

// y[i] = f(y[i], i, records) for 8 records at a time, the last ones with a mask
template <class F>
void by_8(int n, double* y, const F& f) {
  int i = 0;
  for (; i + 8 <= n; i += 8) {
    _mm512_storeu_pd(y + i, f(_mm512_loadu_pd(y + i), i, static_cast<__mmask8>(0xFF)));
  }
  if (i < n) {
    const __mmask8 rest = static_cast<__mmask8>((1U << (n - i)) - 1);
    _mm512_mask_storeu_pd(y + i, rest, f(_mm512_maskz_loadu_pd(rest, y + i), i, rest));
  }
}

inline __m512i leaves_of(const std::uint16_t* leaf, __mmask8 records) { return _mm512_cvtepu16_epi64(_mm_maskz_loadu_epi16(records, leaf)); }

void next_residuals(int n, double* r, const LeafFit& in, const LeafFit& out) {
  if (out.num_values > MOST_LEAVES || (in.leaf && in.num_values > MOST_LEAVES)) {
    avx2::next_residuals(n, r, in, out);
    return;
  }
  with_lookup(out, [&](const auto& added) {
    if (in.leaf) {
      with_lookup(in, [&](const auto& taken) {
        by_8(n, r, [&](__m512d v, int i, __mmask8 m) {
          return _mm512_add_pd(_mm512_sub_pd(v, taken.get(leaves_of(in.leaf + i, m))), added.get(leaves_of(out.leaf + i, m)));
        });
      });
    } else {
      by_8(n, r, [&](__m512d v, int i, __mmask8 m) { return _mm512_add_pd(v, added.get(leaves_of(out.leaf + i, m))); });
    }
  });
}

void add_fit(int n, double* total, const LeafFit& fit) {
  if (fit.num_values > MOST_LEAVES) {
    avx2::add_fit(n, total, fit);
    return;
  }
  with_lookup(fit, [&](const auto& added) {
    by_8(n, total, [&](__m512d v, int i, __mmask8 m) { return _mm512_add_pd(v, added.get(leaves_of(fit.leaf + i, m))); });
  });
}

// Compressed in a register and stored whole, as compressing into memory is slow on Zen 4
int split_values(int n, const int* records, const double* r, const std::uint16_t* codes, std::uint16_t shift, std::uint16_t last_left, double* left, double* right) {
  const __m128i shifts = _mm_set1_epi16(static_cast<short>(shift)), limit = _mm_set1_epi16(static_cast<short>(last_left));
  int l = 0;
  const int end = n - n % 8;
  for (int at = 0; at < end; at += 8) {
    const int* i = records + at;
    const unsigned set = avx2::left_of_8(i, codes, shifts, limit);
    const __m512d v = _mm512_insertf64x4(_mm512_castpd256_pd512(_mm256_setr_pd(r[i[0]], r[i[1]], r[i[2]], r[i[3]])), _mm256_setr_pd(r[i[4]], r[i[5]], r[i[6]], r[i[7]]), 1);
    _mm512_storeu_pd(left + l, _mm512_maskz_compress_pd(static_cast<__mmask8>(set), v));
    _mm512_storeu_pd(right + (at - l), _mm512_maskz_compress_pd(static_cast<__mmask8>(set ^ 0xFF), v));
    l += __builtin_popcount(set);
  }
  return l + scalar::split_values(n - end, records + end, r, codes, shift, last_left, left + l, right + (end - l));
}

// A constant, like the others: code that filled it in when the library is loaded would be compiled for AVX-512 too, and end the process on other processors
constexpr Kernels KERNELS = {"avx512", avx2::sum, avx2::sum_at, avx2::sum_of_squares, avx2::dot, avx2::subtract_multiple, avx2::dot_4, avx2::subtract_multiples_4, next_residuals, avx2::split_sums, avx2::split_rows, split_values, add_fit, avx2::split_block, avx2::add_block, avx2::label_records, avx2::normal_cdfs, avx2::normal_cdfs_unclamped, avx2::exps, avx2::logs, avx2::count_highest, avx2::add_vectors, avx2::at_most, avx2::keep_between};

}  // namespace avx512

#if defined(__clang__)
#pragma clang attribute pop
#else
#pragma GCC pop_options
#endif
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
#ifdef BARTMACHINE_AVX512_KERNELS
    // VBMI2 is not used: it tells the processors (Ice Lake, Zen 4 and later) that do not run much slower for a while after wide registers were used
    if (__builtin_cpu_supports("avx512f") && __builtin_cpu_supports("avx512vl") && __builtin_cpu_supports("avx512bw") && __builtin_cpu_supports("avx512dq") &&
        __builtin_cpu_supports("avx512vbmi2")) {
      out.push_back(&avx512::KERNELS);
    }
#endif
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
