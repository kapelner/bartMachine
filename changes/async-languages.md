# Models built in the background in the 13 other languages

## NEWS: New functions and options
* In the 13 other languages too, models can be built in the background, with R's `wait = FALSE`, `bart_machine_progress()`, `bart_machine_stop()` and `bart_machine_wait()`: `wait` is an option of the functions that
  fit in Python, Julia, Ruby, JavaScript, MATLAB, PHP and Erlang, `nowait` in Stata, and functions with `no_wait` in their names (`bartMachineNoWait()`) do it in Java, C#, Swift, Rust and Go. In JavaScript
  it needs Node: WebAssembly has no threads for it. The C interface has it as `bart_fit_start()` and `bart_build_*()`.

## FINISHED: Building models in the background
- [x] `bartMachine (wait)`, `bart_machine_progress()`, `bart_machine_stop()`, `bart_machine_wait()` and `print.bartMachineBuild()` in the 13 languages (branch `async-languages`): `bart::ModelBuild`
  (`bindings/cpp/bart_build.hpp`), `bart_fit_start()`, `bart_fit_extended_start()`, `bart_fit_ordinal_start()` and `bart_build_*()` in `bindings/c/bart.h`, tested by `cpp_tests/test_c_background.c` (also under the
  address and thread sanitizers) and a file of tests in every package.

## ROADMAP
- The item "Every language gets `bartMachine (wait)`" is removed in ROADMAP.md of this branch already.
