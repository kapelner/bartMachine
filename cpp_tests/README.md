# Tests of the C++ engine without R

`bartMachine/src` is free of R except for `rcpp_bart.cpp`, `build_info.cpp` and `RcppExports.cpp` (checked by
`scripts/check_core_no_rcpp.py`). This directory compiles the rest on its own and tests it with [Catch2](third_party/catch2).

```sh
cmake -S cpp_tests -B build && cmake --build build -j 4 && ctest --test-dir build --output-on-failure
```

The headers of Eigen, Boost and dqrng come from the installed R packages RcppEigen, BH and dqrng, from
`-DBART_INCLUDE_DIRS=...`, or are downloaded from CRAN.

| Test | What it checks |
|---|---|
| `math`, `rng` | the normal distribution, quantiles, double-double sums; the distribution of every kind of draw, the streams, and that a seed always gives the same numbers |
| `kernels` | every version of the inner loops that the processor can run against the scalar one, bit for bit, at every length and alignment |
| `data` | ranks, missing values, the tabulation of split values |
| `forest` | predictions against the definition in `bartMachine/inst/export_format.md`, the counts, and that damaged trees are refused |
| `chain` | the sampler with 192 combinations of options: after every iteration everything it keeps up to date (`chain_inspector.h`: the records of the nodes, caches, leaf numbers, sums) against a recomputation from scratch; extreme and invalid data |
| `model` | independence of the number of threads, errors and interrupts, the OLS fit, a forked process |
| `refits` | everything that builds many models: cross-validation, permutation tests and selection, replicates; that the null models are fitted to the response that they are compared with |
| `preprocess` | the model matrix, new data, options and their defaults |
| `summaries` | intervals, partial dependence, interactions, nodes, projection weights |
| `diagnostics` | quantiles, R-hat, effective sample sizes, Geweke's z-scores, the errors of predictions |
| `c_interface`, `python`, `pybind` | the interfaces for other languages (`bindings/`) from C99, Python's ctypes and pybind11 |

That the sampler draws from the right posterior is tested by `calibration/stationarity/exact_check.R`, which compares it with an
enumerated one.

## Sanitizers

```sh
cmake -S cpp_tests -B build-asan -DCMAKE_CXX_COMPILER=clang++ -DBART_SANITIZE=address,undefined
cmake -S cpp_tests -B build-tsan -DCMAKE_CXX_COMPILER=clang++ -DBART_SANITIZE=thread
```

## Fuzzing

Needs clang. `fuzz/forest.cpp` gives arbitrary arrays as a model's trees, `fuzz/sampler.cpp` arbitrary data and settings to the
sampler (with the checks of `chain_inspector.h` after every iteration), `fuzz/kernels.cpp` arbitrary numbers to the kernels,
`fuzz/model_file.cpp` arbitrary bytes as a saved model.

```sh
cmake -S cpp_tests -B build-fuzz -DCMAKE_CXX_COMPILER=clang++ -DBART_FUZZ=ON && cmake --build build-fuzz -j 4
cpp_tests/fuzz/run.sh build-fuzz 300   # seconds per harness
```

`ctest` in that build runs the corpus only. When a harness finds something, fix it and add the input (`crash-...`) to
`fuzz/corpus/<harness>` under a name that says what it was. Found so far: a response at the limit of the double range, whose
fits overflowed. (The tests above found that an infinite response crashed R.)

## Benchmark

`build/bench <records> <predictors> <trees> <iterations> [class] [ties]` times one fit, for `perf record`. `build/bench_kernels` times
every kernel in every version (never with `-march=native`, see its first lines). To compare whole
builds of the package use `scripts/benchmark_build_modes.sh`.
