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

## State (not for the merge; delete when all is shown)
- Shown: `make_dpm_reference.R` run twice gives the same bytes; the reference files of before are unchanged; `cpp_tests/test_nonparametric_errors.py` (323 results and texts, 4 model files), `test_extended.py` and `test_checks.py` pass
  against the C library of this branch.
- Compiled or parsed only: the C++ glue of Python, JavaScript (Node), MATLAB (Octave), Ruby, Erlang and Stata, the Erlang module, Java's and C#'s library; the syntax of the PHP, Ruby, Julia and JavaScript sources and of the MCP servers.
- Neither compiled nor run: Go, Rust, Swift, the WebAssembly build. No language's tests have run.
- Left: `test-lang` of all 13, `mcp-test`, `skill-recipes`, `checks` (its Python scripts pass; the unity build has not been tried), all of `test-cpp`, `sanitize`, `bit-identity r-folder tree`. `mcp-test` needs this branch's R package installed: the library in
  ~/R/tmp-dpm-languages/lib is of b79a5008, before the change to `R/inst/mcp`.
