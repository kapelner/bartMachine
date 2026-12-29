# The checks of models in the C++ and C interfaces

## NEWS: Other
* The C and C++ interfaces have the checks of fitted models: `bart_check_calibration()`, `bart_log_predictive_density()`, `bart_check_posterior_predictive()`, `bart_check_survival_predictions()`,
  `bart_check_causal_assumptions()`, `bart_check_systematic_error_regions()` and `bart_check_extrapolation()`, with R's numbers, the text that R prints (`bart_check_text()`) and R's plots
  (`bart_plot_check()`), for every kind of model but those with soft splits. The language packages follow.

## Handover to the language stage
(Remove this section before the entries are merged.)

**State (2026-12-30, on v2.4.0 at 1222e541).** The C and C++ interfaces are done; no language package is begun. `bindings/CONTRACT.md`, "The checks of models", is the guide; `cpp_tests/test_model_checks.py` has every call written
out with ctypes.

| What | Shown by |
|---|---|
| All seven functions, `bart_finish_posterior_predictive`, `bart_check_text`: 1168 comparisons with R's numbers and texts (`reference/diagnostics/`), all with `==`; also the refusals, loaded models with new data, the progress function's stop, 1 against 2 threads | ctest `checks_of_models_in_c` |
| `bart_plot_check`: all 11 figures drawn and looked at, 10 of them beside R's plot of the same model | `plot_gallery`, by eye |
| Nothing older changed: R and the engine have no change; the eight older reference files and the 41 PNG and JSON files of the older gallery are bit-identical | `SHA256SUMS`, `cmp` |
| `checks`, `test-cpp` (46 tests), `sanitize`, `sanitize thread` (34 each), `test-lang python` (486 passed, 5 skipped) on the merged code | `scripts/dev/run` |

The Python tests, so also `checks_of_models_in_c`, do not run under the sanitizers; `plot_gallery` does and calls every check but the log predictive density. The other 12 languages were not tested with the new `bart.h`.

### Tolerances
None. One caution: `log()` and `exp()` of another platform may differ from the reference in the last bit; the test therefore takes log(time) from the reference file (`aft.response`). A language's tests should do so too.

### Choices to check
- `BART_OF_BCF` stands for R's `bart_machine_causal(method = "bcf")`; R refuses a model of `bart_machine_bcf()`. R passes on to the propensity models only the settings the user gave; C cannot tell, so `num_trees`, `num_burn_in`
  and `num_samples` equal to the defaults of BCF (200, 500, 1000) count as not given.
- Soft splits are left out: no language has them. Panels that R puts side by side are one above the other.
- The balance figure has open and filled circles (as other figures of ours), where R has circles and triangles.
- Where R's refusal comes from checkmate, the message is our own; R's `stop()` texts are copied.
- `bart_check_text()` wraps at 80 letters like R, but does not cut tables at `max.print`.
- The folds of a count model have the `prior_sd` that the fit to all the data chose, as R does. So the held-out counts have a small say in the prior of their own predictions.

### Fault in R (confirmed, not fixed)
`check_calibration(new_y_upper = )` and `log_predictive_density(new_y_upper = )` refuse a censored model loaded from a file:

    m = bartMachine(X, pmin(time, 1), censored = time > 1)
    f = tempfile(); bart_machine_export(m, f); loaded = bart_machine_import(f)
    check_calibration(loaded, X, new_y, new_y_upper = upper)   # works with m
    # Error: new_y_upper is for models built with censored or y_upper, and must not be below new_y.

`check_new_responses()` (`bart_package_calibration.R`) asks for `additions$upper`, the training data's, which a loaded model lacks; `additions$censored` is TRUE there. The C++ layer does the same on purpose
(`new_responses()` in `bart_model_checks.cpp`, `s.upper.empty()`): change both together, and the line of the test that expects the refusal.

### Traps
- The progress function goes on with 0 and stops with anything else.
- `df` and other columns hold NaN: compare results as arrays that take NaN as equal.
- In the sandbox the default ccache directory is read-only: set `CCACHE_DIR` to a directory of your own.
- `test_bindings.cpp` includes `bart_wrapper_models.cpp` in its own unit, so helpers without linkage must not share names with those of that file.
- After a change of `bart.h`, copy it to `php/resources/` and `swift/Sources/CBartSystem/`.
