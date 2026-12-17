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

// The values of 4 records, looked up one by one
struct LookupInMemory {
  const double* value;
  explicit LookupInMemory(const LeafFit& fit) : value(fit.value) {}
  Numbers4 get(const std::uint16_t* leaf) const {
    return Numbers4::of(value[leaf[0]], value[leaf[1]], value[leaf[2]], value[leaf[3]]);
  }
};

template <class In, class Out>
void next_residuals_with(int n, const double* __restrict y, double* __restrict total, double* __restrict r, const LeafFit& in,
                         const LeafFit& out, const In& in_lookup, const Out& out_lookup) {
  const std::uint16_t* __restrict in_leaf = in.leaf;
  const std::uint16_t* __restrict out_leaf = out.leaf;
  const int end = n - n % 4;
  for (int i = 0; i < end; i += 4) {
    Numbers4 t = Numbers4::load(total + i);
    if (in_leaf) {
      t = t + in_lookup.get(in_leaf + i);
    }
    const Numbers4 f = out_lookup.get(out_leaf + i);
    ((Numbers4::load(y + i) - t) + f).store(r + i);
    (t - f).store(total + i);
  }
  for (int i = end; i < n; i++) {
    const double t = in_leaf ? total[i] + in.value[in_leaf[i]] : total[i];
    const double f = out.value[out_leaf[i]];
    r[i] = (y[i] - t) + f;
    total[i] = t - f;
  }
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
