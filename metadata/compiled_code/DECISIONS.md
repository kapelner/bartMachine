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

## 2027-01-02 (2.4.0): loops by themselves on GitHub's machines

From `cpp_tests/bench_candidates.cpp` (run 53352476660 of `compiled-code-audit.yml`; same bits everywhere). Ratios are candidate to present loop, medians for 200 to 200,000 records. No
whole fits were timed yet, so nothing is kept or changed in the engine. AVX-512 was not timed: no machine with it had answered when this was written.

| What | Ratio | Then |
|---|---|---|
| `Chain::fill_daughter_records` with AVX2, 8 records moved to the front by a table of permutations (an answer to "AVX2 has no compress instruction" above) | 0.55 to 0.58 on an EPYC 7763 | to be tried in whole fits; the function is up to 9% of a fit |
| `Chain::partition` below the root, the same for 4 responses | 1.05 to 1.13 on an EPYC 7763 | no |
| `sum_at` with AVX2's gather | 1.42 to 1.84 on an EPYC 7763 | no |
| `next_residuals` with NEON's table lookup | 2.1 to 2.6 on a Neoverse N2, 0.96 to 1.16 on a Mac | no |
