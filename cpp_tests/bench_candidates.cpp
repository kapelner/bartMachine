// Loops that the engine might get, timed against what it has now, on whatever processor this runs on: wider registers (AVX-512), instructions that
// AVX2 or NEON have and the engine does not use, and the loops of bart_chain.cpp that have no kernel. Run by compiled-code-audit.yml on GitHub's
// machines, as no machine at hand has AVX-512 or is an arm64. Free of the engine but for its kernels. Every candidate must give the bits of the loop
// that it would replace: the program fails otherwise. What was decided is in metadata/compiled_code/DECISIONS.md.
// Usage: bench_candidates [n ...]   (default 200 2000 20000 200000)
#include "bart_core.h"

#include "bart_kernels.h"
#include "bart_rng.h"

#include <algorithm>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <functional>
#include <vector>

#if defined(__x86_64__)
#include <immintrin.h>
#define AVX2 __attribute__((target("avx2,fma,bmi,popcnt")))
#define AVX512 __attribute__((target("avx2,fma,bmi,popcnt,avx512f,avx512vl,avx512bw,avx512dq")))
#elif defined(__aarch64__)
#include <arm_neon.h>
#endif

namespace {

// The input of all loops, and their output
struct Work {
  int n;
  std::vector<double> r, out, left, right;
  std::vector<int> records, rows_left, rows_right;  // records: every third one or so of 3 n
  std::vector<std::uint16_t> codes, in_leaf, out_leaf;
  double in_value[16], out_value[16];
  std::uint16_t last_left = 30000;
  int num_left = 0;
  double sums[2] = {0, 0};
};

// --- Chain::partition below the root: the responses of a node's records, to the left and the right ---

[[maybe_unused]] void partition_now(Work& w) {
  double* __restrict a = w.left.data();
  double* __restrict b = w.right.data();
  const double* __restrict r = w.r.data();
  const std::uint16_t* __restrict codes = w.codes.data();
  const int* __restrict records = w.records.data();
  int l = 0, k = 0;
  for (int at = 0; at < w.n; at++) {
    const int i = records[at], goes_left = static_cast<std::uint16_t>(codes[i] + 1) <= w.last_left ? 1 : 0;
    a[l] = b[k] = r[i];
    l += goes_left;
    k += 1 - goes_left;
  }
  w.num_left = l;
}

// --- Chain::fill_daughter_records ---

[[maybe_unused]] void fill_now(Work& w) {
  int* __restrict a = w.rows_left.data();
  int* __restrict b = w.rows_right.data();
  const std::uint16_t* __restrict codes = w.codes.data();
  const int* __restrict records = w.records.data();
  int l = 0, k = 0;
  for (int at = 0; at < w.n; at++) {
    const int i = records[at], goes_left = static_cast<std::uint16_t>(codes[i] + 1) <= w.last_left ? 1 : 0;
    a[l] = b[k] = i;
    l += goes_left;
    k += 1 - goes_left;
  }
  w.num_left = l;
}

void residuals_now(Work& w, int leaves) {
  bart::kernels().next_residuals(w.n, w.out.data(), {w.in_leaf.data(), w.in_value, leaves}, {w.out_leaf.data(), w.out_value, leaves});
}

[[maybe_unused]] void split_sums_now(Work& w) { w.num_left = bart::kernels().split_sums(w.n, w.r.data(), w.codes.data(), 1, w.last_left, w.sums); }

[[maybe_unused]] void sum_at_now(Work& w) { w.sums[0] = bart::kernels().sum_at(w.r.data(), w.records.data(), w.n); }

#if defined(__x86_64__)
// The permutation of 8 halves that moves those of a set to the front, for each of the 256 sets
struct ToFront {
  alignas(64) std::uint8_t of[256][8];
  ToFront() {
    for (int set = 0; set < 256; set++) {
      int at = 0;
      for (int i = 0; i < 8; i++) {
        if (set >> i & 1) {
          of[set][at++] = static_cast<std::uint8_t>(i);
        }
      }
      while (at < 8) {
        of[set][at++] = 0;
      }
    }
  }
};
const ToFront TO_FRONT;

AVX2 inline __m256i order(const std::uint8_t* halves) { return _mm256_cvtepu8_epi32(_mm_loadl_epi64(reinterpret_cast<const __m128i*>(halves))); }

// Which of 8 records go left: one load per code (a gather would read 2 bytes past the last code)
AVX2 inline unsigned left_of_8(const std::uint16_t* codes, const int* at, __m128i limit) {
  const __m128i c = _mm_setr_epi16(static_cast<short>(codes[at[0]]), static_cast<short>(codes[at[1]]), static_cast<short>(codes[at[2]]), static_cast<short>(codes[at[3]]),
                                   static_cast<short>(codes[at[4]]), static_cast<short>(codes[at[5]]), static_cast<short>(codes[at[6]]), static_cast<short>(codes[at[7]]));
  const __m128i shifted = _mm_add_epi16(c, _mm_set1_epi16(1));
  const __m128i left = _mm_cmpeq_epi16(_mm_min_epu16(shifted, limit), shifted);
  return static_cast<unsigned>(_mm_movemask_epi8(_mm_packs_epi16(left, left))) & 0xFF;
}

// the tail of both, from record `at` on
void rest_of_partition(Work& w, int at, int l, int k) {
  for (; at < w.n; at++) {
    const int i = w.records[at], goes_left = static_cast<std::uint16_t>(w.codes[i] + 1) <= w.last_left ? 1 : 0;
    w.left[l] = w.right[k] = w.r[i];
    l += goes_left;
    k += 1 - goes_left;
  }
  w.num_left = l;
}
void rest_of_fill(Work& w, int at, int l, int k) {
  for (; at < w.n; at++) {
    const int i = w.records[at], goes_left = static_cast<std::uint16_t>(w.codes[i] + 1) <= w.last_left ? 1 : 0;
    w.rows_left[l] = w.rows_right[k] = i;
    l += goes_left;
    k += 1 - goes_left;
  }
  w.num_left = l;
}

AVX2 void fill_avx2(Work& w) {
  const __m128i limit = _mm_set1_epi16(static_cast<short>(w.last_left));
  int l = 0, k = 0, at = 0;
  for (; at + 8 <= w.n; at += 8) {
    const int* records = w.records.data() + at;
    const unsigned left = left_of_8(w.codes.data(), records, limit), right = left ^ 0xFF;
    const __m256i v = _mm256_loadu_si256(reinterpret_cast<const __m256i*>(records));
    _mm256_storeu_si256(reinterpret_cast<__m256i*>(w.rows_left.data() + l), _mm256_permutevar8x32_epi32(v, order(TO_FRONT.of[left])));
    _mm256_storeu_si256(reinterpret_cast<__m256i*>(w.rows_right.data() + k), _mm256_permutevar8x32_epi32(v, order(TO_FRONT.of[right])));
    const int num = __builtin_popcount(left);
    l += num;
    k += 8 - num;
  }
  rest_of_fill(w, at, l, k);
}

AVX2 void partition_avx2(Work& w) {
  alignas(16) static const std::uint8_t HALVES[16][8] = {
      {0, 1, 0, 1, 0, 1, 0, 1}, {0, 1, 0, 1, 0, 1, 0, 1}, {2, 3, 0, 1, 0, 1, 0, 1}, {0, 1, 2, 3, 0, 1, 0, 1}, {4, 5, 0, 1, 0, 1, 0, 1}, {0, 1, 4, 5, 0, 1, 0, 1},
      {2, 3, 4, 5, 0, 1, 0, 1}, {0, 1, 2, 3, 4, 5, 0, 1}, {6, 7, 0, 1, 0, 1, 0, 1}, {0, 1, 6, 7, 0, 1, 0, 1}, {2, 3, 6, 7, 0, 1, 0, 1}, {0, 1, 2, 3, 6, 7, 0, 1},
      {4, 5, 6, 7, 0, 1, 0, 1}, {0, 1, 4, 5, 6, 7, 0, 1}, {2, 3, 4, 5, 6, 7, 0, 1}, {0, 1, 2, 3, 4, 5, 6, 7}};
  const __m128i limit = _mm_set1_epi16(static_cast<short>(w.last_left));
  const double* r = w.r.data();
  int l = 0, k = 0, at = 0;
  for (; at + 8 <= w.n; at += 8) {
    const int* records = w.records.data() + at;
    const unsigned left = left_of_8(w.codes.data(), records, limit);
    for (int half = 0; half < 2; half++) {
      const int* i = records + 4 * half;
      const unsigned set = left >> (4 * half) & 15;
      const __m256i v = _mm256_castpd_si256(_mm256_setr_pd(r[i[0]], r[i[1]], r[i[2]], r[i[3]]));
      _mm256_storeu_pd(w.left.data() + l, _mm256_castsi256_pd(_mm256_permutevar8x32_epi32(v, order(HALVES[set]))));
      _mm256_storeu_pd(w.right.data() + k, _mm256_castsi256_pd(_mm256_permutevar8x32_epi32(v, order(HALVES[set ^ 15]))));
      const int num = __builtin_popcount(set);
      l += num;
      k += 4 - num;
    }
  }
  rest_of_partition(w, at, l, k);
}

AVX2 void sum_at_gather(Work& w) {
  __m256d s = _mm256_setzero_pd();
  const int end = w.n - w.n % 4;
  for (int i = 0; i < end; i += 4) {
    s = _mm256_add_pd(s, _mm256_i32gather_pd(w.r.data(), _mm_loadu_si128(reinterpret_cast<const __m128i*>(w.records.data() + i)), 8));
  }
  double lanes[4];
  _mm256_storeu_pd(lanes, s);
  double total = ((lanes[0] + lanes[1]) + lanes[2]) + lanes[3];
  for (int i = end; i < w.n; i++) {
    total += w.r[w.records[i]];
  }
  w.sums[0] = total;
}

// Compressed into a register and stored whole: compressing to memory is very slow on Zen 4
AVX512 void fill_avx512(Work& w) {
  const __m128i limit = _mm_set1_epi16(static_cast<short>(w.last_left));
  int l = 0, k = 0, at = 0;
  for (; at + 8 <= w.n; at += 8) {
    const int* records = w.records.data() + at;
    const __mmask8 left = static_cast<__mmask8>(left_of_8(w.codes.data(), records, limit));
    const __m256i v = _mm256_loadu_si256(reinterpret_cast<const __m256i*>(records));
    _mm256_storeu_si256(reinterpret_cast<__m256i*>(w.rows_left.data() + l), _mm256_maskz_compress_epi32(left, v));
    _mm256_storeu_si256(reinterpret_cast<__m256i*>(w.rows_right.data() + k), _mm256_maskz_compress_epi32(static_cast<__mmask8>(~left), v));
    const int num = __builtin_popcount(left);
    l += num;
    k += 8 - num;
  }
  rest_of_fill(w, at, l, k);
}

AVX512 void partition_avx512(Work& w) {
  const __m128i limit = _mm_set1_epi16(static_cast<short>(w.last_left));
  const double* r = w.r.data();
  int l = 0, k = 0, at = 0;
  for (; at + 8 <= w.n; at += 8) {
    const int* i = w.records.data() + at;
    const __mmask8 left = static_cast<__mmask8>(left_of_8(w.codes.data(), i, limit));
    const __m512d v = _mm512_insertf64x4(_mm512_castpd256_pd512(_mm256_setr_pd(r[i[0]], r[i[1]], r[i[2]], r[i[3]])), _mm256_setr_pd(r[i[4]], r[i[5]], r[i[6]], r[i[7]]), 1);
    _mm512_storeu_pd(w.left.data() + l, _mm512_maskz_compress_pd(left, v));
    _mm512_storeu_pd(w.right.data() + k, _mm512_maskz_compress_pd(static_cast<__mmask8>(~left), v));
    const int num = __builtin_popcount(left);
    l += num;
    k += 8 - num;
  }
  rest_of_partition(w, at, l, k);
}

// The values of up to 8 or 16 leaves in one or two registers; no number is added to another's, so 8 at once give the same bits
AVX512 void residuals_avx512(Work& w, int leaves) {
  const __m512d in_low = _mm512_loadu_pd(w.in_value), in_high = _mm512_loadu_pd(w.in_value + 8);
  const __m512d out_low = _mm512_loadu_pd(w.out_value), out_high = _mm512_loadu_pd(w.out_value + 8);
  double* r = w.out.data();
  int i = 0;
  if (leaves <= 8) {
    for (; i + 8 <= w.n; i += 8) {
      const __m512i a = _mm512_cvtepu16_epi64(_mm_loadu_si128(reinterpret_cast<const __m128i*>(w.in_leaf.data() + i)));
      const __m512i b = _mm512_cvtepu16_epi64(_mm_loadu_si128(reinterpret_cast<const __m128i*>(w.out_leaf.data() + i)));
      _mm512_storeu_pd(r + i, _mm512_add_pd(_mm512_sub_pd(_mm512_loadu_pd(r + i), _mm512_permutexvar_pd(a, in_low)), _mm512_permutexvar_pd(b, out_low)));
    }
  } else {
    for (; i + 8 <= w.n; i += 8) {
      const __m512i a = _mm512_cvtepu16_epi64(_mm_loadu_si128(reinterpret_cast<const __m128i*>(w.in_leaf.data() + i)));
      const __m512i b = _mm512_cvtepu16_epi64(_mm_loadu_si128(reinterpret_cast<const __m128i*>(w.out_leaf.data() + i)));
      _mm512_storeu_pd(r + i, _mm512_add_pd(_mm512_sub_pd(_mm512_loadu_pd(r + i), _mm512_permutex2var_pd(in_low, a, in_high)), _mm512_permutex2var_pd(out_low, b, out_high)));
    }
  }
  for (; i < w.n; i++) {
    r[i] = (r[i] - w.in_value[w.in_leaf[i]]) + w.out_value[w.out_leaf[i]];
  }
}

// Registers of 4 numbers, as the results are defined by 4 running totals, but with masks
AVX512 void split_sums_avx512(Work& w) {
  const __m256i one = _mm256_set1_epi16(1), limit = _mm256_set1_epi16(static_cast<short>(w.last_left));
  __m256d left = _mm256_setzero_pd(), right = left;
  const double* r = w.r.data();
  int num = 0;
  const int end = w.n - w.n % 16;
  for (int i = 0; i < end; i += 16) {
    const __mmask16 m = _mm256_cmple_epu16_mask(_mm256_add_epi16(_mm256_loadu_si256(reinterpret_cast<const __m256i*>(w.codes.data() + i)), one), limit);
    num += __builtin_popcount(m);
    for (int q = 0; q < 4; q++) {
      const __mmask8 here = static_cast<__mmask8>(m >> (4 * q) & 15);
      const __m256d v = _mm256_loadu_pd(r + i + 4 * q);
      left = _mm256_mask_add_pd(left, here, left, v);
      right = _mm256_mask_add_pd(right, static_cast<__mmask8>(here ^ 15), right, v);
    }
  }
  double l[4], k[4];
  _mm256_storeu_pd(l, left);
  _mm256_storeu_pd(k, right);
  for (int i = end; i < w.n; i++) {
    const bool goes_left = static_cast<std::uint16_t>(w.codes[i] + 1) <= w.last_left;
    num += goes_left ? 1 : 0;
    l[i % 4] += goes_left ? r[i] : 0.0;
    k[i % 4] += goes_left ? 0.0 : r[i];
  }
  w.sums[0] = ((l[0] + l[1]) + l[2]) + l[3];
  w.sums[1] = ((k[0] + k[1]) + k[2]) + k[3];
  w.num_left = num;
}
#elif defined(__aarch64__)
// The values of up to 8 leaves in 4 registers, from which a table lookup takes the bytes of 2 numbers
inline uint8x16_t bytes_of(uint16x4_t leaf, int half) {
  const uint32x4_t first = vmulq_n_u32(vmovl_u16(leaf), 0x08080808U);  // 8 times the leaf in every byte
  const uint32x4_t twice = half == 0 ? vzip1q_u32(first, first) : vzip2q_u32(first, first);
  return vaddq_u8(vreinterpretq_u8_u32(twice), vreinterpretq_u8_u64(vdupq_n_u64(0x0706050403020100ULL)));
}

void residuals_tbl(Work& w, int) {
  const auto table = [](const double* v) {
    uint8x16x4_t t;
    for (int i = 0; i < 4; i++) {
      t.val[i] = vreinterpretq_u8_f64(vld1q_f64(v + 2 * i));
    }
    return t;
  };
  const uint8x16x4_t in = table(w.in_value), out = table(w.out_value);
  double* r = w.out.data();
  int i = 0;
  for (; i + 4 <= w.n; i += 4) {
    const uint16x4_t a = vld1_u16(w.in_leaf.data() + i), b = vld1_u16(w.out_leaf.data() + i);
    for (int half = 0; half < 2; half++) {
      const float64x2_t before = vreinterpretq_f64_u8(vqtbl4q_u8(in, bytes_of(a, half))), after = vreinterpretq_f64_u8(vqtbl4q_u8(out, bytes_of(b, half)));
      vst1q_f64(r + i + 2 * half, vaddq_f64(vsubq_f64(vld1q_f64(r + i + 2 * half), before), after));
    }
  }
  for (; i < w.n; i++) {
    r[i] = (r[i] - w.in_value[w.in_leaf[i]]) + w.out_value[w.out_leaf[i]];
  }
}
#endif

using Loop = std::function<void(Work&)>;
struct Candidate {
  const char* name;
  bool runs;
  Loop loop;
};
struct Group {
  const char* what;
  Loop now;
  std::vector<Candidate> candidates;
  std::function<bool(const Work&, const Work&)> same;
};

template <class T>
bool equal(const std::vector<T>& a, const std::vector<T>& b, int n) {
  return std::memcmp(a.data(), b.data(), static_cast<std::size_t>(n) * sizeof(T)) == 0;
}

double nanoseconds(const Loop& f, Work& w, int times) {
  const auto start = std::chrono::steady_clock::now();
  for (int t = 0; t < times; t++) {
    f(w);
  }
  return std::chrono::duration<double, std::nano>(std::chrono::steady_clock::now() - start).count() / times / w.n;
}

}  // namespace

int main(int argc, char** argv) {
  std::vector<int> sizes;
  for (int i = 1; i < argc; i++) {
    sizes.push_back(std::atoi(argv[i]));
  }
  if (sizes.empty()) {
    sizes = {200, 2000, 20000, 200000};
  }
  [[maybe_unused]] const auto same_sides = [](const Work& a, const Work& b) { return a.num_left == b.num_left && equal(a.left, b.left, a.num_left) && equal(a.right, b.right, a.n - a.num_left); };
  [[maybe_unused]] const auto same_rows = [](const Work& a, const Work& b) {
    return a.num_left == b.num_left && equal(a.rows_left, b.rows_left, a.num_left) && equal(a.rows_right, b.rows_right, a.n - a.num_left);
  };
  const auto same_out = [](const Work& a, const Work& b) { return equal(a.out, b.out, a.n); };
  [[maybe_unused]] const auto same_sums = [](const Work& a, const Work& b) { return a.num_left == b.num_left && std::memcmp(a.sums, b.sums, sizeof a.sums) == 0; };
  std::vector<Group> groups;
#if defined(__x86_64__)
  __builtin_cpu_init();
  const bool two = __builtin_cpu_supports("avx2") && __builtin_cpu_supports("fma");
  const bool five = two && __builtin_cpu_supports("avx512f") && __builtin_cpu_supports("avx512vl") && __builtin_cpu_supports("avx512bw") && __builtin_cpu_supports("avx512dq");
  std::printf("avx2 %d, avx512 %d; kernels %s\n", two, five, bart::kernels().name);
  const auto few = [](void (*f)(Work&, int), int leaves) { return [f, leaves](Work& w) { f(w, leaves); }; };
  groups = {{"partition", partition_now, {{"avx2", two, partition_avx2}, {"avx512", five, partition_avx512}}, same_sides},
            {"fill_daughter_records", fill_now, {{"avx2", two, fill_avx2}, {"avx512", five, fill_avx512}}, same_rows},
            {"next_residuals, 3 leaves", few(residuals_now, 3), {{"avx512", five, few(residuals_avx512, 3)}}, same_out},
            {"next_residuals, 7 leaves", few(residuals_now, 7), {{"avx512", five, few(residuals_avx512, 7)}}, same_out},
            {"next_residuals, 14 leaves", few(residuals_now, 14), {{"avx512", five, few(residuals_avx512, 14)}}, same_out},
            {"split_sums", split_sums_now, {{"avx512", five, split_sums_avx512}}, same_sums},
            {"sum_at", sum_at_now, {{"avx2 gather", two, sum_at_gather}}, same_sums}};
#elif defined(__aarch64__)
  std::printf("arm64; kernels %s\n", bart::kernels().name);
  const auto few = [](void (*f)(Work&, int), int leaves) { return [f, leaves](Work& w) { f(w, leaves); }; };
  groups = {{"next_residuals, 3 leaves", few(residuals_now, 3), {{"tbl", true, few(residuals_tbl, 3)}}, same_out},
            {"next_residuals, 7 leaves", few(residuals_now, 7), {{"tbl", true, few(residuals_tbl, 7)}}, same_out}};
#endif
  bool good = true;
  for (int n : sizes) {
    bart::Rng rng(1);
    Work start;
    start.n = n;
    start.r.resize(3 * static_cast<std::size_t>(n) + 3);
    start.codes.resize(start.r.size());
    for (std::size_t i = 0; i < start.r.size(); i++) {
      start.r[i] = rng.gaussian();
      start.codes[i] = static_cast<std::uint16_t>(rng.uniform() * 65535);
    }
    for (int i = 0; i < n; i++) {
      start.records.push_back(3 * i + static_cast<int>(rng.uniform() * 3));
    }
    for (int i = 0; i < 16; i++) {
      start.in_value[i] = rng.gaussian();
      start.out_value[i] = rng.gaussian();
    }
    start.in_leaf.resize(n), start.out_leaf.resize(n);
    // room for the vectors that are stored whole at the end of each side
    start.left.assign(n + 8, 0), start.right.assign(n + 8, 0), start.rows_left.assign(n + 8, 0), start.rows_right.assign(n + 8, 0);
    start.out.assign(start.r.begin(), start.r.begin() + n);
    for (const Group& g : groups) {
      int leaves = 3;
      if (const char* comma = std::strchr(g.what, ',')) {
        leaves = std::atoi(comma + 1);
      }
      for (int i = 0; i < n; i++) {
        start.in_leaf[i] = static_cast<std::uint16_t>(rng.uniform() * leaves);
        start.out_leaf[i] = static_cast<std::uint16_t>(rng.uniform() * leaves);
      }
      Work now = start;
      g.now(now);
      std::vector<const Candidate*> run;
      for (const Candidate& c : g.candidates) {
        if (c.runs) {
          Work w = start;
          c.loop(w);
          if (!g.same(now, w)) {
            std::printf("DIFFERENT RESULTS: %s %s n %d\n", g.what, c.name, n);
            good = false;
          }
          run.push_back(&c);
        }
      }
      // in turns, so that a slow moment of the machine hits all alike; the median of the ratios of a round
      Work w = start;
      const int times = std::max(1, 200000 / n);
      std::vector<double> base;
      std::vector<std::vector<double>> ratios(run.size());
      for (int round = 0; round < 41; round++) {
        const double before = nanoseconds(g.now, w, times);
        std::vector<double> t;
        for (const Candidate* c : run) {
          t.push_back(nanoseconds(c->loop, w, times));
        }
        const double b = (before + nanoseconds(g.now, w, times)) / 2;
        base.push_back(b);
        for (std::size_t c = 0; c < run.size(); c++) {
          ratios[c].push_back(t[c] / b);
        }
      }
      const auto at = [](std::vector<double> v, double q) {
        std::sort(v.begin(), v.end());
        return v[static_cast<std::size_t>(q * (v.size() - 1))];
      };
      std::printf("n %7d  %-26s now %.3f ns", n, g.what, at(base, 0.5));
      for (std::size_t c = 0; c < run.size(); c++) {
        std::printf("  %s %.2f (%.2f-%.2f)", run[c]->name, at(ratios[c], 0.5), at(ratios[c], 0.25), at(ratios[c], 0.75));
      }
      std::printf("\n");
    }
  }
  return good ? 0 : 1;
}
