# The checks of models in the C++ and C interfaces

## NEWS: Other
* The C and C++ interfaces have the checks of fitted models: `bart_check_calibration()`, `bart_log_predictive_density()`, `bart_check_posterior_predictive()`, `bart_check_survival_predictions()`,
  `bart_check_causal_assumptions()`, `bart_check_systematic_error_regions()` and `bart_check_extrapolation()`, with R's numbers, the text that R prints (`bart_check_text()`) and R's plots
  (`bart_plot_check()`), for every kind of model but those with soft splits. The language packages follow.

## Handover
(For the next agent; remove this section before the entries are merged.)

**State: everything below is written; nothing has been compiled, run or compared with R.** The one build that was started waited for a compute slot and never got to the compiler. Statements in the
NEWS bullet, CONTRACT.md and `bindings/reference/README.md` ("compares all of it with `==`") describe the aim, not a result.

| Function | Written | Compiled | Compared with R |
|---|---|---|---|
| `bart_check_calibration`, `bart_log_predictive_density`, `bart_check_posterior_predictive` (+ `bart_finish_posterior_predictive`), `bart_check_survival_predictions`, `bart_check_causal_assumptions`, `bart_check_systematic_error_regions`, `bart_check_extrapolation` | yes | no | no |
| `bart_check_text`, `bart_results_num_texts`, `bart_results_text` | yes | no | no |
| `bart_plot_check`, `bart_num_check_figures` | yes | no | never drawn, never looked at |

### Design
- `bindings/cpp/bart_model_checks.{hpp,cpp}` is R's layer: refusals, defaults, folds, tables, text, choice of figures. One `CheckOptions` (C: `bart_check_options`) and one signature serve all checks; in C a model is `(BART_OF_..., pointer)`.
- A model of any kind answers through `internal::CheckSubject` (`bart_internal.hpp`): functions for new rows, held-out fits, replicates, survival and the design matrix. `BartModel` and `ExtendedModel` make it at the end of `bart.cpp`,
  `WrapperModel` and `Multiclass` at the end of `bart_wrapper_models.cpp`. Causal models and `BcfModel` have `CausalSubject`.
- Held-out fits: models do not keep their covariates, so the caller gives `training` again. Fitted models now keep their response and options in memory (`fitted`, `options`, `classes`; not in the file); a loaded one has none and is refused with
  R's words. The fits are the engine's (`held_out*`, `ordinal_cross_validate`, `multiclass_held_out`), with one chain unless the user set `num_chains`. Causal propensities use `cross_validate()`.
- Results: `NamedArray` got a last member `texts`; `<table>.<column>` names are columns of a table, the one called `table` is R's data frame.
- User's statistics: no callback. NULL in `statistics` gives unfinished results with `y` and `replicates`; the language sends the values to `bart_finish_posterior_predictive()`.
- Figures: `bart_plot_check()` reads the results; builders with plain arguments are in `bart_plot.cpp`. The JSON has new keys, written only when used: panel `y_categories`, `y_absolute`; layer type `texts` with `labels`; legend entry `dashed`, shape `none`.
  Python, MATLAB, Julia and Stata must learn to draw these in the language stage.

### Tolerances
None is set: every comparison in `test_model_checks.py` is `==`. If one is needed, first find out whether R computes that number itself. Suspects: means of draws in other orders (`at_new` of `ExtendedModel` uses `reduce_matrix`, R `bart_draws_mean_cpp`).

### Open, in this order
1. Build (`cmake -S cpp_tests -B <dir>`, target `bart`), fix the errors.
2. `scripts/dev/run install <private lib>`, run `make_diagnostics_reference.R` (it also writes the new files `more_*.txt` and `printed.txt`; this part has never run). `git diff` must show the eight old files unchanged; add the new ones to `SHA256SUMS`.
3. ctest `checks_of_models_in_c`; then `plot_gallery <dir>` and look at all `check_*.png`.
4. `bit-identity`, or the existing ctests at least, for what was there before; `checks`, `test-cpp`, `sanitize`, `sanitize thread`, `test-lang python`. The Python tests do not run under the sanitizers; `plot_gallery` does, and calls most checks.
5. CONTRACT.md, "The checks of models": complete as a draft; correct it where the code changes. After any change of `bart.h`, copy it to `php/resources/` and `swift/Sources/CBartSystem/`.

### Choices to check
- `BART_OF_BCF` stands for R's `bart_machine_causal(method = "bcf")`; R refuses a model of `bart_machine_bcf()`. R passes on to the propensity models only the settings the user gave; C cannot tell, so `num_trees`, `num_burn_in`
  and `num_samples` equal to the defaults of BCF (200, 500, 1000) count as not given.
- Soft splits are left out: no language has them. Panels that R puts side by side are one above the other.
- Where R's refusal comes from checkmate, the message is our own; R's `stop()` texts are copied.
- `bart_check_text()` wraps at 80 letters like R, but does not cut tables at `max.print`.

### Possible fault in R (from reading the code, not run)
- `check_calibration(new_y_upper = )` of a censored model loaded from a file: `check_new_responses()` asks for `additions$upper`, which such a model lacks, and would say that `new_y_upper` is for models built with `censored`. The C++ layer does the same on purpose.
No fault of the engine was found; nothing was run that could have shown one.

### Traps
- `TMPDIR` is reset in every Bash call: write `/home/kapelner/R/tmp-diagnostics-languages` out. The edit scripts there (`edit1.py` to `edit6.py`) are applied already; do not run them again.
- `test_bindings.cpp` includes `bart_wrapper_models.cpp` in its own unit, so helpers without linkage must not share names with those of that file.
- The names of `bart_checks.h` (`covariate_balance`, `confounding_sensitivity`, `error_regions`, `propensity_overlap`, `probability_calibration`) are also those of builders in `bart::plot`: qualify them.
- `held_out_options_of`, `CheckKind` and others are in an anonymous namespace of `bart_model_checks.cpp`; `strings()` in the test keeps its arrays alive in `kept`.
- Both compute slots were held by long jobs of other sessions for the whole time.
