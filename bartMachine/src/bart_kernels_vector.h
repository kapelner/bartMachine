// No include guard: bart_kernels.cpp includes this once for every instruction set, each time in a namespace of its own and
// with the compiler told which instructions it may use. The namespace defines Numbers4, 4 numbers side by side, and Bits4, 4
// masks of 64 bits (and Shorts16, 16 numbers of 16 bits), for its instructions: one register with AVX2, a pair of registers with SSE2 and NEON. (GCC vectors of
// 4 numbers would work everywhere, but without AVX it moves them through memory, which is slower than no vectors at all.)

double sum(const double* x, int n) {
  Numbers4 s = Numbers4::of(0, 0, 0, 0);
  const int end = n - n % 4;
  for (int i = 0; i < end; i += 4) {
    s = s + Numbers4::load(x + i);
  }
  double total = s.total();
  for (int i = end; i < n; i++) {
    total += x[i];
  }
  return total;
}

double sum_at(const double* x, const int* at, int n) {
  Numbers4 s = Numbers4::of(0, 0, 0, 0);
  const int end = n - n % 4;
  for (int i = 0; i < end; i += 4) {
    s = s + Numbers4::of(x[at[i]], x[at[i + 1]], x[at[i + 2]], x[at[i + 3]]);
  }
  double total = s.total();
  for (int i = end; i < n; i++) {
    total += x[at[i]];
  }
  return total;
}

double dot(const double* x, const double* y, int n) {
  Numbers4 s = Numbers4::of(0, 0, 0, 0);
  const int end = n - n % 4;
  for (int i = 0; i < end; i += 4) {
    s = s + Numbers4::load(x + i) * Numbers4::load(y + i);
  }
  double total = s.total();
  for (int i = end; i < n; i++) {
    total += x[i] * y[i];
  }
  return total;
}

void subtract_multiple(double* __restrict y, double factor, const double* __restrict x, int n) {
  const Numbers4 factors = Numbers4::of(factor, factor, factor, factor);
  const int end = n - n % 4;
  for (int i = 0; i < end; i += 4) {
    (Numbers4::load(y + i) - factors * Numbers4::load(x + i)).store(y + i);
  }
  for (int i = end; i < n; i++) {
    y[i] -= factor * x[i];
  }
}

void dot_4(const double* x, std::ptrdiff_t stride, const double* y, int n, double* out) {
  const double *x0 = x, *x1 = x + stride, *x2 = x + 2 * stride, *x3 = x + 3 * stride;
  Numbers4 s0 = Numbers4::of(0, 0, 0, 0), s1 = s0, s2 = s0, s3 = s0;
  const int end = n - n % 4;
  for (int i = 0; i < end; i += 4) {
    const Numbers4 at = Numbers4::load(y + i);
    s0 = s0 + Numbers4::load(x0 + i) * at;
    s1 = s1 + Numbers4::load(x1 + i) * at;
    s2 = s2 + Numbers4::load(x2 + i) * at;
    s3 = s3 + Numbers4::load(x3 + i) * at;
  }
  out[0] = s0.total(), out[1] = s1.total(), out[2] = s2.total(), out[3] = s3.total();
  for (int i = end; i < n; i++) {
    out[0] += x0[i] * y[i], out[1] += x1[i] * y[i], out[2] += x2[i] * y[i], out[3] += x3[i] * y[i];
  }
}

void subtract_multiples_4(double* __restrict y, const double* factors, const double* __restrict x, std::ptrdiff_t stride, int n) {
  const double *__restrict x0 = x, *__restrict x1 = x + stride, *__restrict x2 = x + 2 * stride, *__restrict x3 = x + 3 * stride;
  const double g0 = factors[0], g1 = factors[1], g2 = factors[2], g3 = factors[3];
  const Numbers4 f0 = Numbers4::of(g0, g0, g0, g0), f1 = Numbers4::of(g1, g1, g1, g1), f2 = Numbers4::of(g2, g2, g2, g2),
                 f3 = Numbers4::of(g3, g3, g3, g3);
  const int end = n - n % 4;
  for (int i = 0; i < end; i += 4) {
    (Numbers4::load(y + i) - f0 * Numbers4::load(x0 + i) - f1 * Numbers4::load(x1 + i) - f2 * Numbers4::load(x2 + i) - f3 * Numbers4::load(x3 + i))
        .store(y + i);
  }
  for (int i = end; i < n; i++) {
    y[i] = y[i] - g0 * x0[i] - g1 * x1[i] - g2 * x2[i] - g3 * x3[i];
  }
}

// Two of N side by side, worked on in turns: the long chains of operations below (polynomials) wait for each other's results, and the processor
// cannot look far enough ahead to begin the next numbers meanwhile. With more numbers at once it has something to do.
template <class B>
struct PairOfBits {
  B a, b;
  bool all() const { return a.all() && b.all(); }
};
template <class N, class B>
struct PairOfNumbers {
  typedef PairOfNumbers P;
  typedef PairOfBits<B> Mask;
  static constexpr int SIZE = 2 * N::SIZE;
  N a, b;
  static P same(double v) { return {N::same(v), N::same(v)}; }
  static P load(const double* p) { return {N::load(p), N::load(p + N::SIZE)}; }
  void store(double* p) const {
    a.store(p);
    b.store(p + N::SIZE);
  }
  P operator+(const P& o) const { return {a + o.a, b + o.b}; }
  P operator-(const P& o) const { return {a - o.a, b - o.b}; }
  P operator*(const P& o) const { return {a * o.a, b * o.b}; }
  P operator/(const P& o) const { return {a / o.a, b / o.b}; }
  P add_to_exponent(const P& o) const { return {a.add_to_exponent(o.a), b.add_to_exponent(o.b)}; }
  P mantissas() const { return {a.mantissas(), b.mantissas()}; }
  P biased_exponents() const { return {a.biased_exponents(), b.biased_exponents()}; }
  static P choose(const Mask& m, const P& yes, const P& no) { return {N::choose(m.a, yes.a, no.a), N::choose(m.b, yes.b, no.b)}; }
  Mask at_most(const P& o) const { return {a.at_most(o.a), b.at_most(o.b)}; }
  Mask above(const P& o) const { return {a.above(o.a), b.above(o.b)}; }
  P where(const Mask& m) const { return {a.where(m.a), b.where(m.b)}; }
};
typedef PairOfNumbers<Numbers4, Bits4> Numbers8;

// exp_in_range of bart_elementary.h
template <class N>
inline __attribute__((always_inline)) N exp_of(const N& x) {
  const N shifted = x * N::same(ONE_OVER_LN2) + N::same(EXP_ROUND);
  const N k = shifted - N::same(EXP_ROUND);
  const N hi = x - k * N::same(LN2_HI), lo = k * N::same(LN2_LO);
  const N r = hi - lo;
  N p = N::same(EXP_TAYLOR[0]);
  for (int i = 1; i < 12; i++) {
    p = p * r + N::same(EXP_TAYLOR[i]);
  }
  const N e = N::same(1) + (r + (r * r * p + ((hi - r) - lo)));
  return e.add_to_exponent(shifted);
}

// The polynomial of bart_elementary.h for the numbers of N. Not one template for both: here it is compiled for the instructions of this namespace
// only. It is always inlined, which GCC does not do by itself at -O2.
template <class N, std::size_t... I>
inline __attribute__((always_inline)) N horner_of(const double* coefficients, const N& x, std::index_sequence<I...>) {
  N p = N::same(coefficients[0]);
  ((p = p * x + N::same(coefficients[I + 1])), ...);
  return p;
}
template <class N, std::size_t K>
inline __attribute__((always_inline)) N horner_of(const double (&coefficients)[K], const N& x) {
  return horner_of(coefficients, x, std::make_index_sequence<K - 1>());
}

// The operations of normal_lower_tail (bart_math.cpp) with vectors: the rational approximations of Cody 1969 (bart_elementary.h), without
// clamping. y is |v|, at most CDF_IN_RANGE, where no exponential leaves the range of exp_of.
constexpr double CDF_IN_RANGE = 37;
template <class N>
inline __attribute__((always_inline)) N cdf_of(const N& v, const N& y) {
  // the centre and the middle share the division
  const auto central = y.at_most(N::same(NORMAL_UPPER_QUARTILE));
  const N square = v * v;
  N ratio = N::choose(central, v * horner_of(CODY_A, square), horner_of(CODY_C, y)) /
            N::choose(central, horner_of(CODY_B, square), horner_of(CODY_D, y));
  const N centre = N::same(0.5) + ratio;
  const auto near = y.at_most(N::same(SQRT_32));
  if (!near.all()) {  // seldom: the far part of a tail
    const N z = N::same(1) / square;
    const N far = (N::same(ONE_OVER_SQRT_2PI) - (z * horner_of(CODY_P, z)) / horner_of(CODY_Q, z)) / y;
    ratio = N::choose(near, ratio, far);
  }
  // y cut down to a multiple of 1/16, exactly: next to 2^48 doubles are 1/16 apart, so adding it rounds y to the nearest multiple, and
  // subtracting it is exact; where that went up, one step back
  const N nearest = (y + N::same(SIXTEENTHS_ROUND)) - N::same(SIXTEENTHS_ROUND);
  const N h = nearest - N::same(0.0625).where(nearest.above(y));
  const N area = exp_of(N::same(-0.5) * (h * h)) * exp_of(N::same(-0.5) * ((y - h) * (y + h))) * ratio;
  return N::choose(central, centre, N::choose(v.above(N::same(0)), N::same(1) - area, area));
}

// out[i] = f(x[i]) for those of the n numbers that come in groups of N::SIZE in the range of f, else one(x[i])
template <class N, class F, class One>
inline __attribute__((always_inline)) int in_groups(const double* x, double* out, int from, int n, const F& f, const One& one) {
  int i = from;
  for (; i + N::SIZE <= n; i += N::SIZE) {
    if (!f(N::load(x + i), out + i)) {
      for (int l = i; l < i + N::SIZE; l++) {
        out[l] = one(x[l]);
      }
    }
  }
  return i;
}

struct ClampedCdf {
  template <class N>
  inline __attribute__((always_inline)) bool operator()(const N& v, double* out) const {
    const N zero = N::same(0), low = N::same(1e-14), high = N::same(1 - 1e-14);
    const N y = N::choose(v.above(zero), v, zero - v);
    if (!y.at_most(N::same(CDF_IN_RANGE)).all()) {
      return false;
    }
    const N p = cdf_of(v, y), above_low = N::choose(low.above(p), low, p);
    N::choose(above_low.above(high), high, above_low).store(out);
    return true;
  }
};

struct UnclampedCdf {
  template <class N>
  inline __attribute__((always_inline)) bool operator()(const N& v, double* out) const {
    const N zero = N::same(0), y = N::choose(v.above(zero), v, zero - v);
    if (!y.at_most(N::same(CDF_IN_RANGE)).all()) {
      return false;
    }
    cdf_of(v, y).store(out);
    return true;
  }
};

struct Exp {
  template <class N>
  inline __attribute__((always_inline)) bool operator()(const N& v, double* out) const {
    if (!(N::same(EXP_LOWEST).at_most(v).all() && v.at_most(N::same(EXP_HIGHEST)).all())) {
      return false;
    }
    exp_of(v).store(out);
    return true;
  }
};

// The operations of portable_log for positive normal numbers (from fdlibm: see its notice at portable_log in bart_elementary.h)
struct Log {
  template <class N>
  inline __attribute__((always_inline)) bool operator()(const N& v, double* out) const {
    if (!(N::same(std::numeric_limits<double>::min()).at_most(v).all() && v.at_most(N::same(std::numeric_limits<double>::max())).all())) {
      return false;
    }
    const N one = N::same(1), m = v.mantissas();
    const auto up = N::same(1.4142135623730951).at_most(m);  // the bits 0x3FF6A09E667F3BCD
    const N k = (v.biased_exponents() - N::same(4503599627370496.0 + 1023)) + one.where(up);
    const N f = N::choose(up, m * N::same(0.5), m) - one;
    const N s = f / (N::same(2) + f), z = s * s;
    N p = N::same(2.0 / 23);
    for (int j = 21; j >= 3; j -= 2) {
      p = p * z + N::same(2.0 / j);
    }
    const N half_square = N::same(0.5) * f * f;
    (k * N::same(LN2_HI) - ((half_square - (s * (half_square + z * p) + k * N::same(LN2_LO))) - f)).store(out);
    return true;
  }
};

template <class F>
void all_of(const double* x, double* out, int n, const F& f, double (*one)(double)) {
  int i = in_groups<Numbers8>(x, out, 0, n, f, one);
  i = in_groups<Numbers4>(x, out, i, n, f, one);
  for (; i < n; i++) {
    out[i] = one(x[i]);
  }
}

void normal_cdfs(const double* x, double* out, int n) { all_of(x, out, n, ClampedCdf(), normal_cdf); }
void normal_cdfs_unclamped(const double* x, double* out, int n) { all_of(x, out, n, UnclampedCdf(), normal_cdf_unclamped); }
void exps(const double* x, double* out, int n) { all_of(x, out, n, Exp(), portable_exp); }
void logs(const double* x, double* out, int n) { all_of(x, out, n, Log(), portable_log); }

void count_highest(const double* g, const double* e, int d, int n, int* counts) {
  const int MOST = 16;
  if (d > MOST) {
    scalar::count_highest(g, e, d, n, counts);
    return;
  }
  const auto all = [](double v) { return Numbers4::of(v, v, v, v); };
  const std::int64_t zeros[4] = {0, 0, 0, 0};
  Bits4 up_to[MOST];  // minus the number of vectors whose class is at most k
  Numbers4 levels[MOST], classes[MOST];
  for (int k = 0; k < d; k++) {
    up_to[k] = Bits4::load(zeros);
    levels[k] = all(g[k]);
    classes[k] = all(k);
  }
  const Numbers4 none = all(d);
  const int end = n - n % 4;
  for (int i = 0; i < end; i += 4) {
    Numbers4 highest = all(0), best = none;
    for (int k = 0; k < d; k++) {
      const Numbers4 w = levels[k] + Numbers4::load(e + static_cast<std::ptrdiff_t>(k) * n + i);
      const Bits4 higher = w.above(highest);
      highest = Numbers4::choose(higher, w, highest);
      best = Numbers4::choose(higher, classes[k], best);
    }
    for (int k = 0; k < d; k++) {
      up_to[k] = up_to[k].minus(best.at_most(classes[k]));
    }
  }
  int before = 0;
  for (int k = 0; k < d; k++) {
    std::int64_t c[4];
    up_to[k].store(c);
    const int here = static_cast<int>(c[0] + c[1] + c[2] + c[3]);
    counts[k] = here - before;
    before = here;
  }
  counts[d] = end - before;
  for (int i = end; i < n; i++) {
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
  const int WIDE = 8;  // registers of 4, so that an addition need not wait for the one before
  const int end = n - n % (4 * WIDE);
  for (int i = 0; i < end; i += 4 * WIDE) {
    Numbers4 s[WIDE];
    for (int r = 0; r < WIDE; r++) {
      s[r] = Numbers4::load(total + i + 4 * r);
    }
    for (int k = 0; k < num; k++) {
      const double* v = x[k] + i;
      s[0] = s[0] + Numbers4::load(v), s[1] = s[1] + Numbers4::load(v + 4), s[2] = s[2] + Numbers4::load(v + 8), s[3] = s[3] + Numbers4::load(v + 12);
      s[4] = s[4] + Numbers4::load(v + 16), s[5] = s[5] + Numbers4::load(v + 20), s[6] = s[6] + Numbers4::load(v + 24), s[7] = s[7] + Numbers4::load(v + 28);
    }
    for (int r = 0; r < WIDE; r++) {
      s[r].store(total + i + 4 * r);
    }
  }
  for (int i = end; i < n; i++) {
    for (int k = 0; k < num; k++) {
      total[i] += x[k][i];
    }
  }
}

// The values of 4 records, looked up one by one
struct LookupInMemory {
  const double* value;
  explicit LookupInMemory(const LeafFit& fit) : value(fit.value) {}
  Numbers4 get(const std::uint16_t* leaf) const {
    return Numbers4::of(value[leaf[0]], value[leaf[1]], value[leaf[2]], value[leaf[3]]);
  }
};

template <class In, class Out>
void next_residuals_with(int n, double* __restrict r, const LeafFit& in, const LeafFit& out, const In& in_lookup, const Out& out_lookup) {
  const std::uint16_t* __restrict in_leaf = in.leaf;
  const std::uint16_t* __restrict out_leaf = out.leaf;
  const int end = n - n % 4;
  for (int i = 0; i < end; i += 4) {
    Numbers4 rest = Numbers4::load(r + i);
    if (in_leaf) {
      rest = rest - in_lookup.get(in_leaf + i);
    }
    (rest + out_lookup.get(out_leaf + i)).store(r + i);
  }
  for (int i = end; i < n; i++) {
    const double rest = in_leaf ? r[i] - in.value[in_leaf[i]] : r[i];
    r[i] = rest + out.value[out_leaf[i]];
  }
}

int split_sums(int n, const double* __restrict r, const std::uint16_t* __restrict codes, std::uint16_t shift, std::uint16_t last_left, double sums[2]) {
  // the comparison is one of signed numbers: taking 2^15 from both sides gives them the order of the unsigned ones
  const Shorts16 shifts = Shorts16::of(static_cast<std::int16_t>(static_cast<std::uint16_t>(shift + 32768))),
                 limit = Shorts16::of(static_cast<std::int16_t>(static_cast<std::uint16_t>(last_left + 32768)));
  Numbers4 left = Numbers4::of(0, 0, 0, 0), right = left;
  const std::int64_t zeros[4] = {0, 0, 0, 0};
  Bits4 num_right = Bits4::load(zeros);
  const int end = n - n % 16;
  for (int i = 0; i < end; i += 16) {
    const Masks16 goes_right((Shorts16::load(reinterpret_cast<const std::int16_t*>(codes + i)) + shifts).above(limit));
    for (int q = 0; q < 4; q++) {
      const Bits4 mask = goes_right.of4(q);
      const Numbers4 v = Numbers4::load(r + i + 4 * q);
      left = left + v.where_not(mask);
      right = right + v.where(mask);
      num_right = num_right.minus(mask);
    }
  }
  double l[4], k[4];
  std::int64_t counts[4];
  left.store(l);
  right.store(k);
  num_right.store(counts);
  int num_left = end - static_cast<int>(counts[0] + counts[1] + counts[2] + counts[3]);
  for (int i = end; i < n; i++) {
    const bool goes_left = static_cast<std::uint16_t>(codes[i] + shift) <= last_left;
    num_left += goes_left ? 1 : 0;
    l[i % 4] += goes_left ? r[i] : 0.0;
    k[i % 4] += goes_left ? 0.0 : r[i];
  }
  sums[0] = ((l[0] + l[1]) + l[2]) + l[3];
  sums[1] = ((k[0] + k[1]) + k[2]) + k[3];
  return num_left;
}

template <class Lookup>
void add_fit_with(int n, double* __restrict total, const LeafFit& fit, const Lookup& lookup) {
  const int end = n - n % 4;
  for (int i = 0; i < end; i += 4) {
    (Numbers4::load(total + i) + lookup.get(fit.leaf + i)).store(total + i);
  }
  for (int i = end; i < n; i++) {
    total[i] += fit.value[fit.leaf[i]];
  }
}

void split_block(const double* __restrict x, double split_value, bool missing_right, const std::int64_t* mask,
                 std::int64_t* __restrict left, std::int64_t* __restrict right) {
  const Numbers4 v = Numbers4::of(split_value, split_value, split_value, split_value);
  for (int i = 0; i < BLOCK; i += 4) {
    const Bits4 here = Bits4::load(mask + i);
    // a comparison with a missing value is false
    if (missing_right) {
      const Bits4 goes_left = Numbers4::load(x + i).at_most(v);
      here.both(goes_left).store(left + i);
      here.without(goes_left).store(right + i);
    } else {
      const Bits4 goes_right = Numbers4::load(x + i).above(v);
      here.without(goes_right).store(left + i);
      here.both(goes_right).store(right + i);
    }
  }
}

void add_block(double* __restrict sums, double value, const std::int64_t* __restrict mask) {
  const Numbers4 v = Numbers4::of(value, value, value, value);
  for (int i = 0; i < BLOCK; i += 4) {
    (Numbers4::load(sums + i) + v.where(Bits4::load(mask + i))).store(sums + i);
  }
}

// The leaf (its label) of every record of a block, see Kernels::add_ranked_tree
void label_records(const RankedSplit* splits, int num_splits, const std::int16_t* codes, std::uint16_t* label) {
  Shorts16 at[BLOCK / 16];
  const std::int16_t* code = codes + static_cast<std::ptrdiff_t>(splits[0].column) * BLOCK;
  Shorts16 rank = Shorts16::of(splits[0].rank), left = Shorts16::of(static_cast<std::int16_t>(splits[0].left)),
           right = Shorts16::of(static_cast<std::int16_t>(splits[0].right));
  for (int q = 0; q < BLOCK / 16; q++) {
    at[q] = left.replace(Shorts16::load(code + 16 * q).above(rank), right);
  }
  for (const RankedSplit* s = splits + 1; s < splits + num_splits; s++) {
    code = codes + static_cast<std::ptrdiff_t>(s->column) * BLOCK;
    rank = Shorts16::of(s->rank);
    left = Shorts16::of(static_cast<std::int16_t>(s->left));
    right = Shorts16::of(static_cast<std::int16_t>(s->right));
    const Shorts16 here = Shorts16::of(static_cast<std::int16_t>(s->at));
    for (int q = 0; q < BLOCK / 16; q++) {
      at[q] = at[q].replace(at[q].equal(here), left.replace(Shorts16::load(code + 16 * q).above(rank), right));
    }
  }
  for (int q = 0; q < BLOCK / 16; q++) {
    at[q].store(label + 16 * q);
  }
}
