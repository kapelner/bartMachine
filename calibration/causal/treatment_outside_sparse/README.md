# The treatment exempt from the sparse prior in bart_machine_causal()

`../small_effects/` found that the sparse Dirichlet prior shrinks a small average effect, as the treatment is one of the columns among which it
shares out the splits, and that it is the more accurate prior where there is no effect. The question here: does it keep its accuracy with many noise
covariates, without shrinking the effect, if the treatment is exempt from it and has a fixed share of the splits?

**Answer.** Mostly yes, but no arm meets the rule written beforehand on both sets of data. With the treatment and the propensity score each fixed at the share 1 / (p + 2)
(`exempt_u_ps`), an effect of 0.5 is no more shrunk than with today's default, and the ATE is more accurate for every effect size: RMSE 5 to 7% lower with 5 and 20
covariates, 20% lower with 100 over all effect sizes. It met all five rules on the first data and missed rule 2 on the repetition, by a coverage of 0.912 for a bound of 0.92, where today's
default has 0.920. See "Results".

**The second study** (binary responses and real covariates, at the end) had a rule of its own for an option that is off by default: `exempt_u_ps` meets it for continuous responses, with an RMSE of the ATE 14% lower on real
covariates with 58 and 99 columns, and does not meet it for binary ones, where it does no harm but gains less than 1% there. Today's default stays. **The user then
decided for the option: it is `sparse_covariates_only` of `bart_machine_causal()` since 2.4.0**, allowed for binary responses with a word of warning in the help.

**The design and the rule below were written and committed (853e2b66) before any result was seen.**

## The prior and its full conditional

Let `s` be the split probabilities, `E` the exempt columns with fixed `s_j = f_j`, `F = sum_E f_j < 1`. The other `m` columns have `s_j = (1 - F) t_j`,
`t ~ Dirichlet(theta b)`, `sum b = 1`, and `theta / (theta + m) ~ Beta(1/2, 1)`, as in the ordinary sparse prior, whose case is `F = 0`.

A node that can split on the columns `A` takes column `j` with probability `s_j / sum_A s`. This is what drawing columns from `s` until one is in `A`
gives. With the failed draws as extra data (Linero 2018), the node contributes `s_j` times the product of the `s_k` of its failed draws, without a
denominator. With `n_j` the number of all draws of column `j`, over all nodes, successes and failures, the likelihood is

    prod_E f_j^n_j  x  prod_(not E) ((1 - F) t_j)^n_j .

Every factor but `t_j^n_j` is constant in `t`, so `t | trees, draws ~ Dirichlet(theta b_j + n_j)` over the columns that are not exempt:

- draws of an exempt column, successes or failures, are dropped, not added to anything;
- the failed draws must still be drawn from all of `s`, exempt columns included: below a split on the treatment, the treatment cannot split again,
  fails with probability `f`, and the number of failures of the other columns depends on it;
- `theta` is drawn given `t`, not `s`: its density has `sum b_j log t_j`, without the `log(1 - F)`, and its grid uses `m`, not the number of all columns.

The Metropolis-Hastings steps use `s` as before. `f` is the share of the draws, so where the treatment cannot split a node, the others share all of it.
The check of this is `calibration/stationarity/exact_check.R` (`ONLY="exempt"`).

## Design

- The 36 settings, seeds and metrics of `../small_effects/`: its data sets bit for bit, 100 per setting, with the estimated propensity score.
- **Added**: the same 18 combinations of assignment, effect and n with p = 100 (95 noise covariates), as 15 noise covariates may show the case for the sparse
  prior too weakly. They are reported apart and never averaged with the 36.
- 5 arms on every data set, with the same seed. The propensity model has no treatment column; it is sparse in all arms but `uniform`.

| arm | covariates | treatment | propensity score |
|---|---|---|---|
| `sparse` | Dirichlet | in it | in it |
| `uniform` (today's default) | equal | equal | equal |
| `exempt_u` | Dirichlet | fixed at 1 / (p + 2) | in the Dirichlet prior |
| `exempt_0.2` | Dirichlet | fixed at 0.2 | in the Dirichlet prior |
| `exempt_u_ps` | Dirichlet | fixed at 1 / (p + 2) | fixed at 1 / (p + 2) |

Why these shares: 1 / (p + 2) is what the treatment has with the uniform prior, so `exempt_u` against `uniform` is the sparsity of the covariates and
nothing else. But it falls with every covariate added, needed or not. 0.2 does not; it is somewhat more than the 1/7 of p = 5. The propensity score stays in the
Dirichlet prior by default because it is an estimate that may be worth nothing (a randomized trial), which the prior can learn; `exempt_u_ps` tests whether
leaving it to the prior costs anything under confounding.

## The rule

An exempt arm A counts as **better than both present settings** if all of these hold (`uniform`, `sparse`: the arms rerun here; differences paired by data set):

1. It does not shrink. Effect 0.5, average over the 12 settings of the 36: `|bias(A)| <= |bias(uniform)| + 0.015` and coverage of at least 0.93; and in the
   setting that was worst for the sparse prior (randomized, n = 200, p = 20) the bias of A minus that of `uniform` is at least -0.06 (the sparse prior: -0.166).
2. Nor with p = 100. Effect 0.5, 6 settings: the bias of A minus that of `uniform` is at least -0.03, and coverage at least 0.92.
3. It gains from sparsity. p = 100, all 18 settings: the squared error of the ATE and the PEHE are both lower than those of `uniform` by at least 2 standard
   errors of the paired difference.
4. It costs nothing against `uniform`. For each effect, 12 settings of the 36: RMSE of the ATE and PEHE at most 1.03 times those of `uniform`.
5. It beats `sparse` where that fails and matches it for large effects. Effect 0.5: squared error lower by at least 2 standard errors. Effect 1.5: RMSE at most
   1.03 times.

With no effect, `sparse` is expected to stay the most accurate, as it shrinks to the truth; that is reported and not required, and rule 4 bounds the loss
against today's default. If 1 to 5 hold, A is a candidate for the default. If 1 to 3 hold but not 4 or 5, it is worth an option, off by default. Otherwise neither.

### Added after the first results were seen

On the first 100 data sets per setting `exempt_u_ps` meets all five rules, but rule 2 only just (coverage 0.922, standard error 0.011, for a bound of 0.92), and it is the one
of three arms that does. So the study is repeated with 100 fresh data sets per setting (replicates 101 to 200), the same arms and the same rule. **The repetition was decided after
seeing the first results; its own results were not known when this was written.** An arm is recommended only if it meets the rule there too.

## Results

Two sets of 100 data sets for each of the 54 settings: 10,800 data sets, 54,000 fits. The library was the working tree that became commit 054bcfe5 (base 875387b5, engine 2.3.1; the
line under development is now 2.4.0). `sparse` and `uniform` on the first set give the numbers of `../small_effects/README.md`, to the digits printed there.

### The rule

| arm | set | 1 no shrinkage | 2 nor at p = 100 | 3 gain at p = 100 | 4 no loss | 5 against `sparse` |
|---|---|---|---|---|---|---|
| `exempt_u` | first | yes | **no** (bias -0.036, coverage 0.912) | yes | yes | yes |
| | repetition | yes | **no** (bias -0.047) | yes | yes | yes |
| `exempt_0.2` | first | yes | yes | **no** (PEHE) | **no** (PEHE) | yes |
| | repetition | **no** (bias +0.022) | yes | **no** (PEHE) | **no** (PEHE) | yes |
| `exempt_u_ps` | first | yes | yes (coverage 0.922) | yes | yes | yes |
| | repetition | yes | **no** (coverage 0.912) | yes | yes | yes |

(Biases under rule 2 are differences from `uniform`.) So **the rule is not met**: by its last sentence no arm becomes a candidate for the default or an option on the strength of this study alone.

About `exempt_u_ps` and rule 2, said after seeing the results and changing nothing above: the bound of 0.92 was set without knowing the coverage of today's default there, which is
0.918 and 0.920, 0.919 in all, so the default does not meet it either. The arm has 0.917 in all (standard error about 0.008). The bias part of the rule it meets both times
(-0.009 and -0.005, standard error 0.006, bound -0.03). A bound relative to `uniform` would have been the better rule.

### Both sets together

2,400 data sets per row (12 settings) for p = 5 and 20, 1,200 (6 settings) for p = 100; bias with its standard error.

| p | effect | arm | bias (SE) | RMSE | coverage | found | PEHE |
|---|---|---|---|---|---|---|---|
| 5, 20 | 0 | `sparse` | +0.015 (0.002) | 0.116 | 0.992 | 0.008 | 0.115 |
| | | `uniform` | +0.022 (0.003) | 0.177 | 0.964 | 0.036 | 0.206 |
| | | `exempt_u` | +0.021 (0.003) | 0.163 | 0.967 | 0.033 | 0.196 |
| | | `exempt_0.2` | +0.026 (0.004) | 0.180 | 0.952 | 0.048 | 0.280 |
| | | `exempt_u_ps` | +0.021 (0.003) | 0.164 | 0.966 | 0.034 | 0.198 |
| 5, 20 | 0.5 | `sparse` | -0.053 (0.004) | 0.211 | 0.925 | 0.528 | 0.221 |
| | | `uniform` | -0.004 (0.004) | 0.183 | 0.953 | 0.735 | 0.220 |
| | | `exempt_u` | -0.005 (0.004) | 0.173 | 0.955 | 0.765 | 0.214 |
| | | `exempt_0.2` | +0.015 (0.004) | 0.174 | 0.956 | 0.810 | 0.278 |
| | | `exempt_u_ps` | -0.003 (0.003) | 0.173 | 0.956 | 0.758 | 0.214 |
| 5, 20 | 1.5 | `sparse` | -0.015 (0.004) | 0.180 | 0.951 | 0.998 | 0.322 |
| | | `uniform` | -0.019 (0.004) | 0.189 | 0.952 | 1.000 | 0.320 |
| | | `exempt_u` | -0.019 (0.004) | 0.177 | 0.953 | 1.000 | 0.322 |
| | | `exempt_0.2` | +0.004 (0.004) | 0.179 | 0.951 | 1.000 | 0.354 |
| | | `exempt_u_ps` | -0.016 (0.004) | 0.178 | 0.952 | 1.000 | 0.321 |
| 100 | 0 | `sparse` | +0.018 (0.002) | 0.084 | 0.998 | 0.002 | 0.038 |
| | | `uniform` | +0.064 (0.004) | 0.166 | 0.989 | 0.011 | 0.107 |
| | | `exempt_u` | +0.022 (0.003) | 0.105 | 0.999 | 0.001 | 0.067 |
| | | `exempt_0.2` | +0.054 (0.005) | 0.217 | 0.929 | 0.071 | 0.304 |
| | | `exempt_u_ps` | +0.037 (0.003) | 0.118 | 0.995 | 0.005 | 0.072 |
| 100 | 0.5 | `sparse` | -0.150 (0.007) | 0.295 | 0.809 | 0.271 | 0.263 |
| | | `uniform` | -0.038 (0.006) | 0.263 | 0.919 | 0.347 | 0.224 |
| | | `exempt_u` | -0.080 (0.006) | 0.229 | 0.917 | 0.384 | 0.197 |
| | | `exempt_0.2` | +0.045 (0.006) | 0.218 | 0.928 | 0.772 | 0.301 |
| | | `exempt_u_ps` | -0.046 (0.006) | 0.225 | 0.917 | 0.457 | 0.193 |
| 100 | 1.5 | `sparse` | -0.043 (0.007) | 0.240 | 0.943 | 0.940 | 0.344 |
| | | `uniform` | -0.031 (0.007) | 0.266 | 0.951 | 0.937 | 0.367 |
| | | `exempt_u` | -0.073 (0.006) | 0.238 | 0.929 | 0.948 | 0.345 |
| | | `exempt_0.2` | +0.040 (0.006) | 0.220 | 0.935 | 0.998 | 0.383 |
| | | `exempt_u_ps` | -0.029 (0.006) | 0.203 | 0.956 | 0.978 | 0.331 |

In the setting that was worst for the sparse prior (randomized, effect 0.5, n = 200, p = 20; 200 data sets) the bias is -0.219 with `sparse`, -0.050 with `uniform`, -0.061 with `exempt_u`,
-0.009 with `exempt_0.2` and -0.053 with `exempt_u_ps` (standard errors 0.014 to 0.017).

The biases at p = 100 are averages of opposite ones: for the effect of 0.5, `uniform` has -0.17 in the randomized settings and +0.14 under targeted selection, `exempt_u_ps` -0.14 and +0.09
(400 data sets each).

What it shows:

- **Exempting the treatment removes the extra shrinkage of the sparse prior** for p = 5 and 20, and keeps a part of its accuracy: with either arm at the share 1 / (p + 2) the squared error of the ATE is lower than that of
  `uniform` for each effect size, by 4.8 to 7.4 standard errors.
- **The accuracy of `sparse` without an effect does not survive** (RMSE 0.116 against 0.164): `sparse` and `exempt_u` differ only in the treatment, so it came from
  shrinking the effect, not from finding the covariates.
- **The propensity score matters with many covariates.** Left in the Dirichlet prior (`exempt_u`) it loses its splits at p = 100 and under targeted selection the bias moves down by
  0.12 to 0.18 against `uniform`, below the truth for an effect of 1.5. Exempt as well, it moves by 0.05 to 0.07, towards the truth, and with an effect the RMSE is lower than with `exempt_u` (0.225 and 0.203 against 0.229 and 0.238;
  without one 0.118 against 0.105).
- **A large constant share is no cure.** 0.2 has the smallest shrinkage and the most power, but splits on the treatment that the data do not ask for: the individual effects are worse everywhere (PEHE 0.28 against 0.21),
  and at p = 100 without an effect it finds one in 7% of the data sets.
- **What is left of the shrinkage at p = 100 is that of a share of 1 / 102**, which `uniform` has too: randomized, effect 0.5, n = 200: -0.23 with `uniform`, about -0.22 with `exempt_u_ps`.
- `exempt_u_ps` is not better in everything: for the effect of 1.5 under confounding its PEHE is higher than that of `uniform` (0.314 against 0.304, 6.6 standard errors).
- Time: 7% (n = 500) to 14% (n = 200) more than `uniform`, as with `sparse`.

Without the propensity score (secondary, 36 settings, first set only, no part in the rule) `exempt_u` has a lower squared error than `uniform` for every effect size, but coverage stays low (0.91 to 0.92, `uniform`: 0.88 to 0.89): keep `propensity = TRUE`.

Not covered: binary responses, other shares between 1 / (p + 2) and 0.2, correlated covariates, real data, more than 100 covariates, and the other models built on the fits.

## The prototype and its checks

The studies were run with a prototype whose internal argument took any shares: `bart_machine_causal(..., sparse = TRUE, .fixed_split_shares = c(treatment = , propensity_score = ))`
(commit 054bcfe5; `run_study.R`, `run_study2.R` and `nsw.R` need that version). Since 2.4.0 `exempt_u_ps` is the option `sparse_covariates_only = TRUE` in R and all other languages, and the argument of the
prototype is gone. In the engine it is `Settings::fixed_split_probs`, one number per column, empty by default.

`exact_check.R` with `ONLY="exempt"` compares the sampler with an enumerated posterior in five cases: all agree (mean z^2 0.97 to 1.29, 18 runs of 200,000 draws). Three wrong versions of the conditional were made
on purpose, and each fails: failed draws of the exempt columns taken as successes (mean z^2 217 to 901 in the three cases with two-valued predictors; the other two cases do not see it), `log s` instead of
`log t` in the density of `theta` (7 to 1,555, all five), and the draws of the exempt columns shared out among the others (90 to 759, all five).

## Files

`run_study.R` simulates and fits, `summary.R` makes the tables and applies the rule: `summary.txt` (first set), `summary_confirm.txt` (repetition), `summary_pooled.txt` (both) and
`summary_no_propensity.txt`. The raw results are not kept in the repository. With `R_LIBS` a private library that has the prototype, and again until it reports 5,400 data sets:

```sh
scripts/dev/compute_slot.sh Rscript calibration/causal/treatment_outside_sparse/run_study.R 1 100 out        # 101 200: the repetition
Rscript calibration/causal/treatment_outside_sparse/summary.R out > calibration/causal/treatment_outside_sparse/summary.txt
```

(1.1 to 1.4 hours on 6 cores for each set.)

# Second study: binary responses and real covariates

The first study ends without a recommendation for the default, and today's default stays whatever comes out here. The question now: should `exempt_u_ps` become an option, off by
default? Asked where the first study did not look: binary responses, and covariates that are real (correlated, discrete, skewed).

**Everything up to "Results of the second study" was written and committed before any result was seen** (a timing run on data sets outside the study printed only times, event rates and
the true effects). The rule and the verdict of the first study are above, unchanged.

## Design

Arms: `uniform`, `sparse` and `exempt_u_ps` as before, same seeds and data for all, with the estimated propensity score. The share is 1 / (number of covariates + 2), where a factor counts
once: that is the treatment's share with uniform splits, as the dummies of a factor share the weight of one covariate. 100 data sets per setting; the truth is the average of the sample's true
individual effects, for binary responses differences of probabilities.

**1. Binary responses, simulated** (54 settings). P(y = 1) = plogis(c + 1.2 (mu(x) - mean) / sd + d z), with the surfaces `mu` and the three assignments of the first study (the model's own link is the probit, so
its form is not favored). `c` and `d` give a rate under control and an average effect:

| family | rate under control | effects | n | p |
|---|---|---|---|---|
| `sim-binary` | 0.40 | 0, 0.10, 0.25 | 500, 1,000 | 20, 100 |
| `sim-rare` | 0.10 | 0, 0.05, 0.12 | 1,000 | 20, 100 |

**2a. Real covariates, simulated treatment and response** (72 settings, n = 500 rows drawn from the table for every data set). What it can show: accuracy with the dependence, ties and skewness of real covariates.
What it cannot: whether real responses look like these surfaces.

| table | rows, covariates | what it is | source, licence |
|---|---|---|---|
| `ihdp` | 985, 28 | Infant Health and Development Program: 6 numeric, the others binary | R package npci (V. Dorie), GPL (>= 2) |
| `acic` | 4,802, 58 | the 2016 competition's covariates, from the Collaborative Perinatal Project: counts, many zeros, 3 factors | R package aciccomp2016 (V. Dorie), GPL (>= 2) |
| `crime` | 1,994, 99 | Communities and Crime: 99 shares and rates, many strongly correlated (the 90% quantile of the absolute correlations is 0.56, the 99% quantile 0.90) | UCI Machine Learning Repository, CC BY 4.0 |

A new response surface in every data set, from the ranks of the covariates: `sparse`, 5 covariates in linear, step, square or sine form and one product; or `dense`, half of all covariates with normal weights, **which the sparse prior is wrong
about**. Assignment: `randomized`, or `targeted`, by the surface and one covariate that has no part in the response. `real-x-continuous`: signal of standard deviation 2, noise 1, effects 0, 0.3 and 1. `real-x-binary`: as `sim-binary`. The
large effects vary with a covariate, the others are the same on the scale of the index.

**2b. A real treatment and response** (`nsw.R`): the National Supported Work experiment (Dehejia and Wahba's sample, 185 treated and 260 controls; R package causaldata, MIT), its treated also with controls from the
Current Population Survey in place of the randomized ones. The arms' effects on the treated beside the experimental difference of means. It is one data set and the benchmark has a standard error of its own, so it
is **an illustration with no part in the rule**.

The tables are fetched by `fetch_data.sh` into a git-ignored folder; none is part of the repository.

## Predictions

- Coverage of `exempt_u_ps` within 0.01 of `uniform` in every family. `sparse` covers less for the small effect, by 0.03 or more with 100 covariates.
- Binary responses: a smaller gain than before, as there is less information per record: RMSE of the ATE 2 to 5% lower at p = 20, about 10% at p = 100. With a rare event both arms shrink the small effect, and the gain is mostly
  that of less noise.
- Real covariates: a gain on `acic`, little on `ihdp` (few covariates), less on `crime` than its 99 covariates suggest, as correlated columns stand in for each other. On the dense surfaces no gain, perhaps a loss of 1 to 2%.
- NSW: the three arms closer to each other than to the experiment.

## The rule

For `exempt_u_ps` against `uniform`, paired by data set, separately in each of the four families. The coverage is judged against that of `uniform` and not against a number: the first study's bound was one that
today's default missed too.

1. **Coverage is not worse.** Coverage minus that of `uniform`: the lower end of the one-sided 95% interval is at least -0.02 over the family, and the estimate at least -0.02 for each effect size. Why 0.02: from 0.95 it is a miss
   rate of 7% in place of 5%, about the most that one could still call the same interval; the standard error of the paired difference is about 0.003 to 0.005 per family, so the study can tell.
2. **No more shrinkage.** Small effect, each assignment by itself, as biases of opposite sign cancel in averages: the absolute bias is at most that of `uniform` plus a tenth of the effect.
3. **A gain worth an option**, where it is claimed, with many covariates (p = 100; `acic` and `crime`): RMSE of the ATE at least 5% lower, and squared error lower by at least 2 standard errors.
4. **No harm elsewhere.** For each effect size RMSE of the ATE and PEHE at most 1.03 times those of `uniform`; on the dense surfaces RMSE at most 1.03 times.

For an option **for continuous responses** speaks: `real-x-continuous` meets 1 to 4 (added to the gains of the first study). **For binary responses**: `sim-binary` and `real-x-binary` meet 1 to 4, and `sim-rare` meets 1, 2 and 4 (no gain is asked where
events are few). If only one of the two holds, the option is for those responses only. If neither does, the prototype should be dropped. Against it speaks in any case: more to explain, 13 languages to keep
equal, and a fit that takes 7 to 14% longer; a gain of less than 5% is not worth that.

## Results of the second study

12,600 data sets, 37,800 fits (design: commit 3a266041; library as in the first study; no fit failed and nothing was cut).

### The rule

| family | 1 coverage (minus `uniform`, SE) | 2 no more shrinkage | 3 gain with many covariates (RMSE ratio) | 4 no harm |
|---|---|---|---|---|
| `real-x-continuous` | yes (+0.016, 0.003) | yes | **yes** (0.858) | yes |
| `sim-binary` | yes (+0.006, 0.003) | yes | yes, just (0.945, bound 0.95) | yes |
| `real-x-binary` | yes (+0.002, 0.002) | yes | **no** (0.994) | yes |
| `sim-rare` | yes (0.000, 0.004) | yes | no (0.979), not asked | yes |

So by the rule there is a case for the option **for continuous responses, and none for binary ones**.

### The numbers

1,200 data sets per row (600 for `sim-rare`), averages over assignments, n, p, tables and surfaces.

| family | effect | arm | bias (SE) | RMSE | coverage | found | PEHE (SE) |
|---|---|---|---|---|---|---|---|
| `sim-binary` | 0 | `sparse` | +0.0049 (0.0006) | 0.0207 | 0.998 | 0.003 | 0.0128 (0.0005) |
|  |  | `uniform` | +0.0147 (0.0008) | 0.0360 | 0.973 | 0.028 | 0.0266 (0.0006) |
|  |  | `exempt_u_ps` | +0.0123 (0.0008) | 0.0332 | 0.978 | 0.022 | 0.0249 (0.0006) |
| `sim-binary` | 0.1 | `sparse` | -0.0222 (0.0014) | 0.0526 | 0.879 | 0.298 | 0.0527 (0.0007) |
|  |  | `uniform` | -0.0032 (0.0012) | 0.0457 | 0.925 | 0.540 | 0.0465 (0.0006) |
|  |  | `exempt_u_ps` | -0.0068 (0.0011) | 0.0439 | 0.932 | 0.527 | 0.0449 (0.0006) |
| `sim-binary` | 0.25 | `sparse` | -0.0122 (0.0014) | 0.0492 | 0.938 | 0.962 | 0.0812 (0.0005) |
|  |  | `uniform` | -0.0109 (0.0012) | 0.0482 | 0.919 | 0.992 | 0.0832 (0.0005) |
|  |  | `exempt_u_ps` | -0.0119 (0.0012) | 0.0469 | 0.923 | 0.998 | 0.0806 (0.0005) |
| `sim-rare` | 0 | `sparse` | +0.0027 (0.0005) | 0.0116 | 0.993 | 0.007 | 0.0090 (0.0004) |
|  |  | `uniform` | +0.0060 (0.0006) | 0.0165 | 0.975 | 0.025 | 0.0143 (0.0005) |
|  |  | `exempt_u_ps` | +0.0051 (0.0006) | 0.0156 | 0.978 | 0.022 | 0.0138 (0.0005) |
| `sim-rare` | 0.05 | `sparse` | -0.0148 (0.0010) | 0.0283 | 0.897 | 0.195 | 0.0374 (0.0005) |
|  |  | `uniform` | -0.0055 (0.0009) | 0.0233 | 0.937 | 0.405 | 0.0331 (0.0004) |
|  |  | `exempt_u_ps` | -0.0069 (0.0009) | 0.0230 | 0.935 | 0.367 | 0.0322 (0.0004) |
| `sim-rare` | 0.12 | `sparse` | -0.0100 (0.0011) | 0.0296 | 0.918 | 0.895 | 0.0590 (0.0005) |
|  |  | `uniform` | -0.0067 (0.0010) | 0.0270 | 0.915 | 0.977 | 0.0601 (0.0004) |
|  |  | `exempt_u_ps` | -0.0081 (0.0010) | 0.0269 | 0.913 | 0.978 | 0.0579 (0.0004) |
| `real-x-continuous` | 0 | `sparse` | +0.0193 (0.0017) | 0.0694 | 0.993 | 0.007 | 0.0380 (0.0018) |
|  |  | `uniform` | +0.0379 (0.0025) | 0.1076 | 0.986 | 0.014 | 0.0769 (0.0023) |
|  |  | `exempt_u_ps` | +0.0248 (0.0021) | 0.0843 | 0.993 | 0.007 | 0.0636 (0.0019) |
| `real-x-continuous` | 0.3 | `sparse` | -0.0293 (0.0043) | 0.1690 | 0.844 | 0.320 | 0.1588 (0.0026) |
|  |  | `uniform` | +0.0163 (0.0039) | 0.1576 | 0.886 | 0.504 | 0.1466 (0.0026) |
|  |  | `exempt_u_ps` | +0.0039 (0.0037) | 0.1443 | 0.900 | 0.488 | 0.1366 (0.0024) |
| `real-x-continuous` | 1 | `sparse` | +0.0267 (0.0030) | 0.1248 | 0.932 | 1.000 | 0.2313 (0.0018) |
|  |  | `uniform` | +0.0368 (0.0032) | 0.1406 | 0.910 | 1.000 | 0.2516 (0.0020) |
|  |  | `exempt_u_ps` | +0.0226 (0.0030) | 0.1226 | 0.938 | 1.000 | 0.2300 (0.0019) |
| `real-x-binary` | 0 | `sparse` | +0.0103 (0.0007) | 0.0288 | 0.993 | 0.007 | 0.0186 (0.0006) |
|  |  | `uniform` | +0.0129 (0.0009) | 0.0344 | 0.989 | 0.011 | 0.0251 (0.0007) |
|  |  | `exempt_u_ps` | +0.0126 (0.0008) | 0.0336 | 0.991 | 0.009 | 0.0247 (0.0007) |
| `real-x-binary` | 0.1 | `sparse` | -0.0081 (0.0014) | 0.0537 | 0.885 | 0.303 | 0.0535 (0.0008) |
|  |  | `uniform` | -0.0028 (0.0013) | 0.0491 | 0.912 | 0.422 | 0.0493 (0.0007) |
|  |  | `exempt_u_ps` | -0.0032 (0.0013) | 0.0489 | 0.913 | 0.420 | 0.0491 (0.0007) |
| `real-x-binary` | 0.25 | `sparse` | -0.0033 (0.0013) | 0.0481 | 0.932 | 0.996 | 0.0888 (0.0005) |
|  |  | `uniform` | -0.0087 (0.0012) | 0.0468 | 0.936 | 0.997 | 0.0893 (0.0005) |
|  |  | `exempt_u_ps` | -0.0086 (0.0012) | 0.0465 | 0.938 | 0.997 | 0.0885 (0.0005) |

### Where the gain is

RMSE of the ATE relative to `uniform`, all effect sizes; in brackets the paired difference of the squared errors in its standard errors. **This table was made after the results were seen** and has no part in the rule.

| responses | covariates and surface | randomized | confounded | targeted |
|---|---|---|---|---|
| continuous | first study, p = 5 and 20 | 0.92 (-6.0) | 0.95 (-6.8) | 0.94 (-7.0) |
| continuous | first study, p = 100 | 0.75 (-9.0) | 0.91 (-3.7) | 0.78 (-11.6) |
| continuous | real, 5 active covariates | 0.95 (-3.9) | | 0.71 (-14.4) |
| continuous | real, dense surface | 1.01 (0.7) | | 0.98 (-1.5) |
| binary | simulated, rate 0.4 | 1.00 (0.4) | 0.99 (-1.3) | 0.92 (-8.0) |
| binary | simulated, rate 0.1 | 0.99 (-0.8) | 1.02 (2.3) | 0.95 (-3.8) |
| binary | real, 5 active covariates | 0.99 (-1.4) | | 0.98 (-3.0) |
| binary | real, dense surface | 1.00 (-0.3) | | 0.99 (-0.8) |

- **On real covariates the gain comes from sparse surfaces under targeted assignment.** There `uniform` also covers too little: 0.868, against 0.940 with `exempt_u_ps`. If half of the covariates matter, the two arms are
  the same: the prior loses nothing where it is wrong, but has nothing to give.
- By table, on the sparse surfaces: 0.73 on `acic`, 0.75 on `crime`, 0.93 on `ihdp` (28 covariates).
- Binary responses carry too little about which covariates matter: the gains are small except for the simulated targeted assignment.
- `sparse` again shrinks the small effect in every family: coverage 0.844 to 0.897, 0.03 to 0.05 less than `uniform`. It is not an alternative.
- Predictions that were wrong: about 10% at p = 100 for binary responses (it was 5.5%); a smaller gain on `crime` than on `acic` (on the sparse surfaces it is about the same); coverage within 0.01 (for `real-x-continuous` it is better by 0.016).
- Time: 7% (binary) to 10% (continuous) more than `uniform`, medians. During six fits that ended in the same ten seconds the machine stood still for 73 minutes; their times say nothing about the engine.

### The National Supported Work data

`nsw.txt`: effect on the treated, mean of 3 seeds. Experimental difference of means: 1,794 dollars (standard error 671) and 0.111 (0.043) for having any earnings in 1978.

| response | data | `sparse` | `uniform` | `exempt_u_ps` |
|---|---|---|---|---|
| earnings | experiment (445) | 1,347 (0 to 2,938) | 1,609 (309 to 2,873) | 1,688 (451 to 3,019) |
| | treated, all CPS controls (16,177) | 1,697 (502 to 2,881) | 1,573 (282 to 2,823) | 1,677 (495 to 2,833) |
| | treated, CPS controls with low earlier earnings (3,583) | 2,385 (1,078 to 3,673) | 2,511 (1,182 to 3,831) | 2,485 (1,240 to 3,782) |
| any earnings | experiment | 0.088 (0.000 to 0.177) | 0.093 (0.010 to 0.179) | 0.094 (0.012 to 0.180) |
| | treated, all CPS controls | 0.118 (0.039 to 0.196) | 0.116 (0.042 to 0.190) | 0.118 (0.044 to 0.192) |
| | treated, CPS controls with low earlier earnings | 0.141 (0.057 to 0.225) | 0.145 (0.055 to 0.236) | 0.133 (0.045 to 0.216) |

`uniform` and `exempt_u_ps` differ by about as much as two seeds do (standard deviation over seeds 39 to 128 dollars), and by far less than the standard error of the benchmark: these data cannot tell them apart. In the experiment itself `sparse`
shrinks: its interval starts at 0.

### What it means

- **An option for whom**: observational studies with a numeric response and many covariates of which few are expected to matter. In a randomized trial with few covariates there is little to gain, with a binary response next to nothing.
- What the option should fix, not ask: both shares at 1 / (number of covariates + 2), a factor counted once. The one larger share that was tried was worse for the individual effects.
- Still not studied: real responses with a known truth (there are none), other surfaces than these, more than 100 covariates, n above 500 with real covariates, missing values, prior weights or interaction constraints together with the exemption, and
  `propensity = FALSE` with a share of 1 / (p + 1).

Files of the second study: `fetch_data.sh DIR`, `run_study2.R 1 100 out2 DIR` (3.1 hours on 6 cores), `summary2.R out2 > summary2.txt`, `nsw.R DIR > nsw.txt`.
