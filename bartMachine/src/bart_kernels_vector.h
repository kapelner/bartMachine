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

// exp_in_range of bart_elementary.h
Numbers4 exp_4(const Numbers4& x) {
  const auto all = [](double v) { return Numbers4::of(v, v, v, v); };
  const Numbers4 shifted = x * all(ONE_OVER_LN2) + all(EXP_ROUND);
  const Numbers4 k = shifted - all(EXP_ROUND);
  const Numbers4 hi = x - k * all(LN2_HI), lo = k * all(LN2_LO);
  const Numbers4 r = hi - lo;
  Numbers4 p = all(EXP_TAYLOR[0]);
  for (int i = 1; i < 12; i++) {
    p = p * r + all(EXP_TAYLOR[i]);
  }
  const Numbers4 e = all(1) + (r + (r * r * p + ((hi - r) - lo)));
  return e.add_to_exponent(shifted);
}

// The operations of pnorm_cody (bart_math.cpp) for |x| <= sqrt(32), where nothing has to be clamped. Others are left to the scalar function.
void normal_cdfs(const double* x, double* out, int n) {
  const auto all = [](double v) { return Numbers4::of(v, v, v, v); };
  const Numbers4 zero = all(0), one = all(1), most = all(SQRT_32);
  int i = 0;
  for (; i + 4 <= n; i += 4) {
    const Numbers4 v = Numbers4::load(x + i);
    const Numbers4 y = Numbers4::choose(v.above(zero), v, zero - v);
    if (!y.at_most(most).all()) {
      for (int l = i; l < i + 4; l++) {
        out[l] = normal_cdf(x[l]);
      }
      continue;
    }
    const Numbers4 xsq = v * v;
    Numbers4 num = all(CODY_A[4]) * xsq, den = xsq;
    for (int l = 0; l < 3; l++) {
      num = (num + all(CODY_A[l])) * xsq;
      den = (den + all(CODY_B[l])) * xsq;
    }
    const Numbers4 center = all(0.5) + v * (num + all(CODY_A[3])) / (den + all(CODY_B[3]));
    num = all(CODY_C[8]) * y;
    den = y;
    for (int l = 0; l < 7; l++) {
      num = (num + all(CODY_C[l])) * y;
      den = (den + all(CODY_D[l])) * y;
    }
    const Numbers4 ratio = (num + all(CODY_C[7])) / (den + all(CODY_D[7]));
    // the whole part of 16 y: rounded to the nearest whole number, and one less if that is above
    const Numbers4 scaled = y * all(16), nearest = (scaled + all(4503599627370496.0)) - all(4503599627370496.0);
    const Numbers4 head = (nearest - one.where(nearest.above(scaled))) * all(0.0625);
    const Numbers4 del = (y - head) * (y + head);
    const Numbers4 tail = exp_4((zero - head) * head * all(0.5)) * exp_4((zero - del) * all(0.5)) * ratio;
    const Numbers4 side = Numbers4::choose(v.above(zero), one - tail, tail);
    Numbers4::choose(y.at_most(all(0.67448975)), center, side).store(out + i);
  }
  for (; i < n; i++) {
    out[i] = normal_cdf(x[i]);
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
