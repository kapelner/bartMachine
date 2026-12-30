# The treatment exempt from the sparse prior in bart_machine_causal(): a prototype and its study, no change for users

## FINISHED: the entry on `sparse = FALSE` as the default of `bart_machine_causal()` (`calibration/causal/small_effects/`)
- [x] Whether the s-learner can keep the sparse prior for the covariates with the treatment exempt from it, at a fixed share of the splits:
      `calibration/causal/treatment_outside_sparse/` (54 settings, twice 100 data sets, 5 arms, 54,000 fits; the rule was committed first). With the treatment and the
      propensity score each fixed at 1 / (p + 2), an effect of 0.5 is no more shrunk than with `sparse = FALSE` (bias -0.003 against -0.004; `sparse = TRUE`: -0.053), and the
      RMSE of the ATE is 5 to 7% lower with 5 and 20 covariates and 20% lower with 100. The rule is not met: it held on the first data, but on the repetition the coverage for an
      effect of 0.5 with 100 covariates was 0.912 for a bound of 0.92 (`sparse = FALSE`: 0.920). The accuracy of the sparse prior without an effect does not survive: it came from
      shrinking the effect. The defaults stay. The prototype is `Settings::fixed_split_probs` in the engine and the internal argument `.fixed_split_shares` in R, off by default, with
      which seeded results are bit-identical; `calibration/stationarity/exact_check.R` (`ONLY="exempt"`) checks its posterior.

## ROADMAP
- Remove the item under "The treatment and the sparse prior in `bart_machine_causal()`" (done, above). Open for the user to decide, no version planned: drop the prototype, or make
  the shares 1 / (p + 2) for the treatment and the propensity score a documented option. An option needs the argument in the 13 languages or a row in `bindings/parity.csv`, and a
  look at binary responses and real data, which the study left out.
