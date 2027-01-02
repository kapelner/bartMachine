# What was done about the candidates

`REPORT.md` is written by `scripts/compiled_code_audit.py`. This file is written by hand: what was tried, timed in turns (ABBA) on a quiet machine, and kept only if the upper end of the 95% interval of the time ratio was at least
2% below 1 with the same results. Ratios are new to old. Read it before proposing anything.

## 2026-12-17 (2.2.0)

Kept:

| What | Ratio |
|---|---|
| Data with ties: whether the daughters of a proposal can be split is settled by their first 4 records each, instead of making their lists (`Chain::few_records_show_growable`) | fits 0.75 to 0.90 |
| Splits are ranked for predictions from 700 records on instead of 1,500 (`MANY_RECORDS`), since leaves are reused between draws | predictions at 1,000 records 0.81 |

Tried and reverted:

| What | Ratio |
|---|---|
| `exp_4` inlined into `normal_cdfs` | 1.03 (0.98-1.08) |
| Radix sort for the rank codes | ranking 0.55 to 0.6, whole fits 0.99 (0.98-1.01) |
| `std::lower_bound` without branches in `ForestEvaluator::encode` | 0.93 (0.84-1.02) with 50 predictors |
| A search for the threshold of the ranking below 500 records | 1.16 at 300 records |

Looked at, nothing to gain:

* `avx2::sum_at` (up to 29%): gathers with a load per number. The gather instruction is not faster on the processors tried (2.0.0), and its remaining scalar loop is the last 0 to 3 numbers.
* `avx2::next_residuals` (up to 30%): all vector instructions. At large n it waits for memory.
* `Chain::sample_tree`: the indirect calls are the kernels, once per 1,024 records. Its scalar loop sums over leaves, whose numbers conflict, so it has 4 totals per leaf instead.
* `Chain::partition`, `Chain::fill_daughter_records`: write both sides without a branch; AVX2 has no compress instruction.
* `sqrt` as a call in `sample_leaf_values`: only taken for negative numbers.
* `SplitTabulator::count_without_ties` (4% to 10%): looks for the place of the largest value. Drawing a record and drawing again if it was the largest would avoid it, but changes the draws of every seeded fit.
* Calls of kernels through pointers for small nodes: not tried. Trees have 2 to 3 leaves and cuts are drawn uniformly, so at 1,000 records only about 2% of the leaves should have fewer than 8 (an estimate).

Not again unless something changed (measured for EDI or before): other memory allocators, BOLT, link-time optimization by default, and `-ffast-math`, which breaks the rule that results are the same everywhere.

## 2027-01-02 (2.4.0): AVX-512, and kernels for splitting a node's records

Timed on GitHub's machines by `compiled-code-audit.yml`: loops by themselves (`cpp_tests/bench_candidates.cpp`, run 53352476660) and on an i7-9750H, whole fits in turns
(`scripts/bench_before_after.py`, 10 rounds, default priors, run 53353901032). Same bits everywhere. Ratios are new to old.

Kept, all chosen at run time:

| What | The loop | Whole fits |
|---|---|---|
| AVX-512 versions of `next_residuals`, `add_fit` and `split_values` (`Chain::partition` below the root), with the kernel `split_rows` of the next row | 0.25 to 0.58 for the residuals, 0.64 to 0.78 for the split (EPYC 9V45) | EPYC 9V74 (Zen 4), three machines: 0.72 to 0.87, and 0.95 at 200,000 records, where memory is the limit |
| `split_rows` (`Chain::fill_daughter_records`) with AVX2: 8 records are moved to the front by a table of permutations, which makes up for the missing compress instruction | 0.50 to 0.60 (EPYC), 0.63 to 0.72 (i7-9750H) | EPYC 7763: 0.967 (0.961-0.974) with 200 trees, 0.99 to 1.00 in most others, 1.005 (1.002-1.008) at 200,000 records |

Not kept:

| What | The loop |
|---|---|
| `Chain::partition` below the root with AVX2, by the same table for 4 responses | 0.92 to 1.13, once 1.88 (EPYC), 1.06 to 1.15 (i7-9750H) |
| `split_sums` with AVX-512 masks | 1.23 to 1.32 (EPYC 9V45) |
| `sum_at` with AVX2's gather | 1.4 to 2.5 (EPYC), 1.6 to 3.6 (i7-9750H) |
| `next_residuals` with NEON's table lookup | 2.1 to 2.6 (Neoverse N2), 0.96 to 1.16 (Mac) |

* "AVX-512" needs VBMI2, although it is not used: it leaves out Skylake-X and Cascade Lake, which run slower for a while after wide registers were used. Not timed on any Intel processor with AVX-512, as
  GitHub gave none.
* The table of the AVX-512 kernels must be a constant. Code that fills it in when the library is loaded is compiled for AVX-512 too, and would end the process on other processors.
