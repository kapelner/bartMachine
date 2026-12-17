#include "bart_core.h"
#include "bart_kernels.h"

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

void add_ranked_tree(const RankedSplit* splits, int num_splits, const double* leaf_values, int, const std::int16_t* codes, double* sums) {
  std::uint16_t label[BLOCK];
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
  for (int i = 0; i < BLOCK; i++) {
    sums[i] += leaf_values[label[i]];
  }
}

const Kernels KERNELS = {"scalar", sum, sum_at, sum_of_squares, next_residuals, add_fit, split_block, add_block, add_ranked_tree};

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

void add_ranked_tree(const RankedSplit* splits, int num_splits, const double* leaf_values, int num_leaves, const std::int16_t* codes,
                     double* sums) {
  std::uint16_t label[BLOCK];
  label_records(splits, num_splits, codes, label);
  add_fit(BLOCK, sums, {label, leaf_values, num_leaves});
}

const Kernels KERNELS = {"vector", sum, sum_at, scalar::sum_of_squares, next_residuals, add_fit, split_block, add_block, add_ranked_tree};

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

struct Shorts16 {
  __m256i v;
  static Shorts16 of(std::int16_t x) { return {_mm256_set1_epi16(x)}; }
  static Shorts16 load(const std::int16_t* p) { return {_mm256_loadu_si256(reinterpret_cast<const __m256i*>(p))}; }
  void store(std::uint16_t* p) const { _mm256_storeu_si256(reinterpret_cast<__m256i*>(p), v); }
  Shorts16 equal(const Shorts16& o) const { return {_mm256_cmpeq_epi16(v, o.v)}; }
  Shorts16 above(const Shorts16& o) const { return {_mm256_cmpgt_epi16(v, o.v)}; }
  Shorts16 replace(const Shorts16& mask, const Shorts16& yes) const { return {_mm256_blendv_epi8(v, yes.v, mask.v)}; }
};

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
Numbers4 plus(const Numbers4& t, const NoLookup&, const NoLookup::Labels&, int) { return t; }
template <class Lookup>
Numbers4 plus(const Numbers4& t, const Lookup& lookup, const typename Lookup::Labels& labels, int quarter) {
  return t + lookup.get(labels, quarter);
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
void next_residuals_by_16(int n, const double* __restrict y, double* __restrict total, double* __restrict r, const LeafFit& in, const LeafFit& out,
                          const In& in_lookup, const Out& out_lookup) {
  const int end = n - n % 16;
  for (int i = 0; i < end; i += 16) {
    const typename In::Labels in_labels(in.leaf + (in.leaf ? i : 0));
    const typename Out::Labels out_labels(out.leaf + i);
    for (int q = 0; q < 4; q++) {
      const int at = i + 4 * q;
      const Numbers4 t = plus(Numbers4::load(total + at), in_lookup, in_labels, q);
      const Numbers4 f = out_lookup.get(out_labels, q);
      ((Numbers4::load(y + at) - t) + f).store(r + at);
      (t - f).store(total + at);
    }
  }
  if (end < n) {
    next_residuals_with(n - end, y + end, total + end, r + end, {in.leaf ? in.leaf + end : nullptr, in.value, in.num_values},
                        {out.leaf + end, out.value, out.num_values}, LookupInMemory(in), LookupInMemory(out));
  }
}

void next_residuals(int n, const double* y, double* total, double* r, const LeafFit& in, const LeafFit& out) {
  with_lookup(out, [&](const auto& out_lookup) {
    if (in.leaf) {
      with_lookup(in, [&](const auto& in_lookup) { next_residuals_by_16(n, y, total, r, in, out, in_lookup, out_lookup); });
    } else {
      next_residuals_by_16(n, y, total, r, in, out, NoLookup(), out_lookup);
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

void add_ranked_tree(const RankedSplit* splits, int num_splits, const double* leaf_values, int num_leaves, const std::int16_t* codes,
                     double* sums) {
  std::uint16_t label[BLOCK];
  label_records(splits, num_splits, codes, label);
  add_fit(BLOCK, sums, {label, leaf_values, num_leaves});
}

const Kernels KERNELS = {"avx2", sum, sum_at, sum_of_squares, next_residuals, add_fit, split_block, add_block, add_ranked_tree};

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
