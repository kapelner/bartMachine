# Using the engine from other languages

All computation of bartMachine is in `bartMachine/src` (`bart_*.cpp`, C++17 without R): the preparation of data frames, the sampler, predictions and
intervals, cross-validation, permutation tests, variable selection, partial dependence and the convergence diagnostics. A language needs
only a thin layer that checks arguments and converts data, as `bartMachine/R` and `bartMachine/src/rcpp_bart.cpp` are for R.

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

The tests are in `cpp_tests/`: `test_c_interface.c` (C99), `test_from_python.py` (the C interface from Python's ctypes), `test_pybind.cpp` (the C++
interface through pybind11), and a fuzzer for damaged model files. Packages for the languages are planned under 2.5.0 in `ROADMAP.md`, each with its own version number.
