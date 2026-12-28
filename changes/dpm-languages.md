# Nonparametric errors in every language and in the MCP servers

## NEWS: Other
* Nonparametric errors (`nonparametric_errors = TRUE` with `error_prior`, and `get_error_density()`) are in all 13 language packages and in the C and C++ interfaces, with R's numbers and R's model file; the MCP servers
  have them as options of `fit_model` and as the tool `error_density`.

## FINISHED: Quantile BART, nonparametric errors, log-linear models and soft splits
- [x] Nonparametric errors in every language: `bartMachine (nonparametric_errors)` with `error_prior`, and `get_error_density`. C: `nonparametric_errors` and `error_prior_nu`, ..., `error_prior_concentration` (NaN: not given) at the end of
      `bart_options`, `bart_extended_has_nonparametric_errors()`, `bart_extended_error_density()`, `BART_KIND_NONPARAMETRIC_ERRORS`; C++: `FitOptions::nonparametric_errors` and `error_prior`, `ExtendedModel::error_density()`. Such a model is
      an `ExtendedModel` in every language. Its intervals are `response_intervals()`; what R refuses is refused, in R's words (a bad part is `error_prior: nu` where R says `error_prior$nu`). Reference: `bindings/reference/dpm/` (four models of `make_dpm_reference.R`), compared with `==` (the p-value of R's own t-test to 1e-9), the files' bytes
      included, by `cpp_tests/test_nonparametric_errors.py` and a test in each package.

## ROADMAP
- Tick "Nonparametric errors in every language" under 2.3.1.
- For the merge of the three branches: `double quantile` in `bart_options` and in the struct mirrors (Julia, Java, C#, Rust) is only a reserved place here, refused by one line of `bindings/c/bart_c.cpp`; take the lines of
  `quantile-languages`. Stata installs at most 100 files of a package: with `get_error_density.ado` (without a help file of its own) it is 100 (98 lines `f` of `bartmachine.pkg`, `bartmachine_licenses.sthlp`, which `scripts/place_stata_package.sh`
  adds, and the user's plugin), so a further command needs a file less.

## State (delete at the merge)
- `test-lang` passes for all 13 languages, with their recipes; JavaScript also with its types and the WebAssembly build. MATLAB's was run in Octave, not in MATLAB. A run that failed only in a test of the package was repeated in its work directory after
  the fix (python: the corrected test file and the recipes; javascript, ruby, rust, stata: all tests).
- Corrected in the draft: Stata's `bart_machine_load` refused files of kind 38, and forgot of every extended model from another language's file that it takes missing values. The rest were mistakes in the tests.
- `mcp-test` (R, Python, JavaScript, and against each other), `skill-recipes`, `checks`, `test-cpp`, `sanitize` (address) and `bit-identity v2.3.1 tree` pass. Not run: the R test suite, `sanitize thread`, the vignettes, `R CMD check`.
