# Quantile BART in every language

## NEWS: Additions to the sampler and second forests
* Quantile BART (`quantile = p`) is in all 13 language packages, the C and C++ interfaces and the three MCP servers, under R's name in each language's case style, for `bart_machine`, `bart_machine_extended` and `k_fold_cv`,
  with the same numbers, texts and model files as R (kind 37), and the same default `k` of 5 unless the user gives a `k`. (Then drop "and in R only so far" from the bullet on `quantile`.)

## FINISHED: 2.3.1
- [ ] Quantile BART in every language: the option `quantile` and the default of `k` (NaN in `bart_options`: 5 for a quantile, else 2) in `bindings/c/bart.h` and `bindings/cpp`, `bart_quantile_errors()`, `bart_extended_quantile()`,
      `bart_extended_prior_k()`, `bart_predict_for_test_data` of an extended model, the check loss in `k_fold_cv`, R's refusals; reference models in `bindings/reference/quantile/` (`make_quantile_reference.R`), compared bit for bit
      by `cpp_tests/test_quantile.py` and a test in every package; `quantile` in `fit_model` and `cross_validate` of the MCP servers; a recipe in every language.
      NOT READY TO MERGE while this box is open. Passed: `test-cpp` (41 of 41, with `quantile_in_c`), the MCP server in R (248 checks), R's recipes, `checks`. Not run: `test-lang` of every
      language (their code was never compiled), the MCP servers in Python and JavaScript and their comparison with R's, `sanitize`, `bit-identity r-folder tree`.

## ROADMAP
- Remove the item "Quantile BART in every language" of 2.3.1 once the box above is ticked.
