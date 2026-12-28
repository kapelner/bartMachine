# Quantile BART in every language

## NEWS: Additions to the sampler and second forests
* Quantile BART (`quantile = p`) is in all 13 language packages, the C and C++ interfaces and the three MCP servers, under R's name in each language's case style, for `bart_machine`, `bart_machine_extended` and `k_fold_cv`,
  with the same numbers, texts and model files as R (kind 37), and the same default `k` of 5 unless the user gives a `k`. (Then drop "and in R only so far" from the bullet on `quantile`.)

## FINISHED: 2.3.1
- [x] Quantile BART in every language: the option `quantile` and the default of `k` (NaN in `bart_options`: 5 for a quantile, else 2) in `bindings/c/bart.h` and `bindings/cpp`, `bart_quantile_errors()`, `bart_extended_quantile()`,
      `bart_extended_prior_k()`, `bart_predict_for_test_data` of an extended model, the check loss in `k_fold_cv`, R's refusals; reference models in `bindings/reference/quantile/` (`make_quantile_reference.R`), compared bit for bit
      by `cpp_tests/test_quantile.py` and a test in every package; `quantile` in `fit_model` and `cross_validate` of the MCP servers; a recipe in every language.
      Tested on 2026-12-28 (Linux, in a sandbox), no comparison loosened:
      - `test-lang` ok in all 13 languages, each with its comparison with `bindings/reference/quantile/` and its test that the default of `k` is 5 with a quantile and 2 without: python (463 passed, 5 skipped),
        julia, javascript (Node 185; also, by hand, the types and the WebAssembly build), matlab (151, in Octave, not in MATLAB), java, csharp (172), ruby (190 runs, 1 skipped), rust, go, php (144), swift (84), erlang (125), stata (432,
        also in the real Stata). In Stata's vignette the first run failed only because the sandbox blocked the download of Pima.te; with the site allowed that test passed. The recipes of every language ran.
      - `mcp-test` ok for R (248 checks), Python (255) and JavaScript (255, with a fresh WebAssembly build given by `MCP_WASM`; without one it is skipped); the servers' answers do not differ in any pair.
      - `skill-recipes`, `checks`, `test-cpp` (41 of 41) and `bit-identity v2.3.1 tree` (no difference; its fits have no quantile model, but `R/src` is that of v2.3.1) ok.
      - `vignettes java swift` ok, the two whose code changed (`k` is optional there), 56 blocks each compared with R's; the other languages' vignettes were not run again, but Stata's (in `test-lang`).
      - `sanitize` (address with undefined, and thread) ok, 33 tests each, with the engine's quantile test; the C and C++ interfaces' quantile code is tested from Python only (`quantile_in_c`), which `sanitize` leaves out.
      Corrected after the first compile: only tests (Python's, JavaScript's, Julia's MLJ test, Swift's), nothing in the packages.
      To decide: `k` in the options is now optional (nothing, null, `OptionalDouble`, `Option<f64>`, `Double?`, ...) in Julia, Java, C#, Rust, PHP, Swift and Erlang, and NaN in Go, which breaks code that reads it as a number.

## ROADMAP
- Remove the item "Quantile BART in every language" of 2.3.1.
