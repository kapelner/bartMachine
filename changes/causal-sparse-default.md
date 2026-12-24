# sparse = FALSE is the default of bart_machine_causal(), in R and in every language

## NEWS: Changes in results
* `bart_machine_causal()` now has `sparse = FALSE` by default, for the model of the response and that of the propensity score, so its seeded results
  change; `sparse = TRUE` gives the former ones. The sparse prior shrank small average effects towards 0: over 1,200 simulated
  data sets with an average effect of 0.5, the estimate was too small by 0.060, its 95% intervals covered 92.4% and the effect was found in 52% of the
  data sets, against 0.010, 95.1% and 73% now. Where there is no effect, `sparse = TRUE` is more accurate (RMSE 0.11 against 0.18). Every other model
  keeps `sparse = TRUE`, and `method = "bcf"` is unchanged.
* In the other languages the option `sparse` has a third state, as `sample_k` has, which is its default: the default of the model (on, but off for causal
  effects). It is -1 in C, C++, Python, JavaScript, MATLAB and Ruby, and null, nil, `nothing`, `None` or `undefined` in the others. In Go the
  field is now a `*bool` (`opts.Sparse = bartmachine.Bool(false)`), in Rust an `Option<bool>` (the setter `.sparse(false)` is as before), and in Java, C#,
  PHP and Swift the value that is read can be null.

## FINISHED: 2.3.0
- [x] **`sparse = FALSE` as the default of `bart_machine_causal()`**, in R and in the 13 other languages, and `fit_causal` of the MCP servers. Study:
      `calibration/causal/small_effects/` (36 settings of 100 data sets, 14,400 fits). The unset state is -1 in the engine's `Options::sparse`, which `model_spec()`
      takes as on, so that every fit and refit that does not say otherwise has the sparse prior; only `WrapperModel::fit_causal()` of `bindings/cpp/`
      turns it off before (R passes its own default). No reference model changes, as those of `bindings/reference/wrappers/` set `sparse=1`.

## ROADMAP
- New, optional, for a later version: in `bart_machine_causal()`, keep the sparse prior for the covariates but exempt the treatment from it (a fixed share of
  the splits, or a weight outside the Dirichlet distribution), which could have the accuracy of the sparse prior with many noise covariates without shrinking
  small average effects. To be compared with both settings by `calibration/causal/small_effects/run_study.R`.
