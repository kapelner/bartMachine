# Using the engine from other languages

All computation of bartMachine is in `R/src` (`bart_*.cpp`, C++17 without R): the preparation of data frames, the sampler, predictions and
intervals, cross-validation, permutation tests, variable selection, partial dependence and the convergence diagnostics. A language needs
only a thin layer that checks arguments and converts data, as `R/R` and `R/src/rcpp_bart.cpp` are for R.

| | For | What it is |
|---|---|---|
| `cpp/bart.hpp` | languages that can bind to C++ | a class `bart::BartModel` and functions, with exceptions, vectors and callbacks |
| `c/bart.h` | languages that can call C only | the same as plain functions: opaque models, status codes, arrays of the caller |

R uses neither: it keeps models as R lists, so that `saveRDS()` works, and calls the engine itself through Rcpp. `c/` is a layer over
`cpp/` and adds nothing to the time of a call that can be measured; both leave the work to the same code.

```sh
cmake -S bindings/c -B build && cmake --build build -j 4 && cmake --install build --prefix <where>
```

**Interrupts.** The engine knows nothing of Ctrl+C. The language hands it a function, `set_interrupt_check()` in C++ or `bart_set_interrupt()` in C, that
every call asks about every 0.1 seconds, on the calling thread, whether to stop. How it finds out is up to the language: Python asks
`PyErr_CheckSignals()`, others can read a flag. The call then ends with `Interrupted` or `BART_INTERRUPTED`. Note that the two functions return
opposite values: in C++ `true` means go on, in C anything but 0 means stop.

Models are saved in a format of their own (`BartModel::serialize()`, `bart_save()`), which every language reads alike.

**In the background.** `bart_fit_start()` and its relatives (`cpp/bart_build.hpp`) build a model on a thread of the library's own, with a copy of the data, and return at once: R's
`wait = FALSE`. This is the only thread that the interface starts itself; `-DBART_BACKGROUND=OFF` (or `BART_NO_BACKGROUND`) leaves it out where there are none, as WebAssembly without threads does by
itself, and starting a build is then an error.

**Stopping without a function.** Where C cannot call back safely, `bart_set_stop()` takes a flag that any thread can raise.

The packages for other languages are in folders of their own at the root of the repository (`python/`, `julia/`, ...); how each is released is in
`foreign_language_releases/` at the root (one file per language) (Go, for example, from a release branch that holds the engine's sources). `CONTRACT.md` says what every one of them does and what its functions are called (R's names, in the language's case style), `reference/` has the models that all must reproduce, and `vendor.py` copies the engine into a package.

The tests are in `cpp_tests/`: `test_c_interface.c` (C99), `test_from_python.py` (the C interface from Python's ctypes), `test_pybind.cpp` (the C++
interface through pybind11), and a fuzzer for damaged model files.

**Versions.** Every language's package has the version of the engine it holds in its first two numbers: the packages of 2.4.x hold an
engine of 2.4, give the same bits for the same seed and share R's model files. A 2.4.x may add options, models and kinds of model files, but what was there before keeps
its results, and the files of every earlier 2.4.x can be read. A change of existing results or of the format of existing files raises the minor version, and every package
is released with it. The third number is each package's own: a fix to one
language's layer alone (Python 2.3.2, say) is released in that language only, and the others stay where they are. The version is written once,
in `R/DESCRIPTION`; `scripts/sync_version.py` copies it into every package's manifest and `--check` (pre-push, CI) fails if the
major.minor of one differs. From version 2 on, Go requires the major version in the module path: `github.com/kapelner/bartMachine/go/v2`.
