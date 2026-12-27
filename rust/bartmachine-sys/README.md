# bartmachine-sys

Raw declarations of the C interface of [bartMachine](https://github.com/kapelner/bartMachine)'s engine for Bayesian additive regression trees (BART), and
the engine itself, which the build script compiles. Use the safe crate [`bartmachine`](https://crates.io/crates/bartmachine).

You need a C++17 compiler (GCC, Clang or MSVC) and nothing else. If it has OpenMP, the engine uses several threads; the feature `openmp`, on by default, asks for it.

`BARTMACHINE_LIBRARY=/path/to/libbart.so` links a compiled library instead. The program must find that library again when it runs, for example with
`LD_LIBRARY_PATH`.

In a checkout of the repository, first get the sources of the engine: `python3 bindings/vendor.py rust/bartmachine-sys/engine`.

MIT license. The headers of Eigen (MPL 2.0) and Boost (BSL 1.0) in `engine/include` keep theirs; see `engine/LICENSES`.
