# sparse_covariates_only in bart_machine_causal(): the sparse prior for the covariates, but not for the treatment

## NEWS: New functions and options
* `bart_machine_causal()` has the option `sparse_covariates_only`, off by default. With `TRUE` the sparse prior is used for the covariates, but not for the treatment and the propensity score, which have a fixed
  share of the splits, `1 / (number of covariates + 2)` each: with `sparse = TRUE` the treatment is under that prior too, which shrinks small effects. The option is meant for observational studies with a numeric
  response and many covariates of which few are expected to matter. In simulations the RMSE of the average effect was 5 to 7% lower than with the default for 5 and 20 covariates and about 20% lower for 100, and 14% lower on
  two tables of real covariates with 58 and 99 columns, with intervals that covered about as often. In randomized trials with few covariates it gains little, where half of the covariates matter or the response is binary next to
  nothing, and it takes 7 to 10% longer. It is in the packages for all 13 other languages, the C and C++ interfaces and the MCP servers too.

## FINISHED: the entry on `sparse = FALSE` as the default of `bart_machine_causal()` (`calibration/causal/small_effects/`)
- [x] Whether the s-learner can keep the sparse prior for the covariates with the treatment exempt from it, at a fixed share of the splits:
      `calibration/causal/treatment_outside_sparse/` (54 settings, twice 100 data sets, 5 arms, 54,000 fits; the rule was committed first). With the treatment and the
      propensity score each fixed at 1 / (p + 2), an effect of 0.5 is no more shrunk than with `sparse = FALSE` (bias -0.003 against -0.004; `sparse = TRUE`: -0.053), and the
      RMSE of the ATE is 5 to 7% lower with 5 and 20 covariates and 20% lower with 100. The rule is not met: it held on the first data, but on the repetition the coverage for an
      effect of 0.5 with 100 covariates was 0.912 for a bound of 0.92 (`sparse = FALSE`: 0.920). The accuracy of the sparse prior without an effect does not survive: it came from
      shrinking the effect. The defaults stay. In the engine it is
      `Settings::fixed_split_probs`, whose posterior `calibration/stationarity/exact_check.R` (`ONLY="exempt"`) checks.
- [x] The same prototype on binary responses and real covariates (second part of the same README; 126 settings of 100 data sets, 37,800 fits, rule committed first): for continuous
      responses on the real covariates of ACIC 2016 and Communities and Crime the RMSE of the ATE is 14% lower than with today's default and coverage is no worse (0.016 higher over all three tables);
      half of all covariates in the response: no gain and no loss. For binary responses no harm, but on real covariates a gain below 1%. The rule speaks for an option for continuous responses only.
- [x] `sparse_covariates_only` of `bart_machine_causal()`: that prior as an option, off by default, in R, the C and C++ interfaces, all 13 languages (`bindings/parity.csv`) and the MCP servers. The shares are fixed at
      1 / (number of covariates + 2), a factor counted once. It is refused with `sparse = FALSE`, with prior weights for the treatment or the propensity score, and with `method = "bcf"`. The reference model
      `bindings/reference/wrappers/causal_sparse_covariates_only.bart` is reproduced by every language's tests.

## ROADMAP
- Remove the section "The treatment and the sparse prior in `bart_machine_causal()`" with its item (done, above).
