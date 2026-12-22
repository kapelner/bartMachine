# Do the permutation tests and selection rules have the error rates they promise?

`null_rates.R` applies `cov_importance_test()`, `linearity_test()` and `var_selection_by_permute()` to many data sets in which the null hypothesis is true and
counts how often they find something. It ends with an error if a test rejects clearly too often. Run it after any change to these functions.

It was written for 2.1.0, when reading the code showed that the omnibus test compared the models of a permuted response with the original one. Until then, versions were
only compared with each other, which cannot show an error that they share. Results at the 5% level (versions before 2.1.0 with 40 data sets, 2.1.0 with 200; 39
permutations, short chains):

| Test or rule, data without the effect | 2.0.0 | 2.1.0 |
|---|---|---|
| Omnibus `cov_importance_test()`, regression | 100% | 2.5-5.5% (all regression tests) |
| `linearity_test()` | 100% | 4.6% (2.3.0, see below) |
| `cov_importance_test()` of given covariates, classification | about 15% next to a useful predictor | 1.5-4.5% (all classification tests) |
| `var_selection_by_permute()`, local rule, share of useless predictors selected | - | 1.6-2.3% (2.3.0, see below) |
| `var_selection_by_permute()`, global rules, share of data sets with any selection | - | 0.5-1.0% (2.3.0, see below) |

The p-value was b / (B + 1) when these were run, with b of the B permuted models at least as good as the model, and is (b + 1) / (B + 1) now. The scripts' cutoff
moved with it, from 1/40 to 2/40, so both reject for b <= 1 and the rates in the tables stay as they are.

The rate of `linearity_test()` is that of 2.3.0 (commit 6717f94, 1000 data sets, run on 2026-12-22 with `null_rates.R <library> 1000 4 linearity`; standard error
0.66%), whose null draws are sign flips of the residuals. With the permuted residuals of 2.1.0 it was 3.5%.

The rates of `var_selection_by_permute()` are those of 2.3.0 (commit 6717f94, 200 data sets each for regression and classification, run on 2026-12-22 with
`null_rates.R <library> 200 4 selection`): 100 records, 5 useless predictors, 3 replicates, 40 permutations. The cutoffs count the observed value among
the null ones (global SE: since 2.2.0, the others since 2.1.0), so each of the three rules may select at most 2/41 = 4.9%: the local rule each useless
predictor, the global rules anything at all. Standard errors in brackets; the local rule's allows for the dependence between the predictors of a data set:

| | Local | Global max | Global SE |
|---|---|---|---|
| Regression | 2.3% (0.45%) | 1.0% (0.71%) | 1.0% (0.71%) |
| Classification | 1.6% (0.38%) | 0.5% (0.50%) | 1.0% (0.71%) |

All are below the level, as expected: the proportions on the data are averages over the replicates and vary less than those of one null model. The cutoffs before
2.1.0's correction, the 1 - alpha quantiles of the null values alone, allowed up to 3/41 = 7.3%; with them the local rule selected 3.5-3.9% and the global rules at
most 2.5%.

## Several covariates: permuted together or each by itself

Since 2.1.0, `cov_importance_test()` permutes the rows of all tested covariates together. `group_permutation.R` tests three collinear covariates (correlation
about 0.96) in 200 data sets of 100 records, the same for both ways:

| Rejected at 5% | Each by itself (before) | Together (2.1.0) |
|---|---|---|
| No effect | 3.0% | 4.5% |
| Weak effect | 17.5% | 26.5% |

Permuted together, the error rate stays at the level and the test finds more.

## Size and power of `linearity_test()`

`linearity_study.R` (run monthly and by hand by `.github/workflows/linearity-study.yml`, one job per scenario) runs `linearity_test()` at the package's defaults on
linear responses, where it should reject at the level, and on non-linear ones of growing size, where it should reject as often as possible. Five U[0, 1]
predictors, n 100 and 500, N(0, 1) noise; the non-linear part (quadratic, an interaction, a step, Friedman's terms) is scaled to sd 1 and multiplied by
delta in {0.25, 0.5, 1}, the departure from linearity in noise sds. The null cells also include correlated predictors and noise whose sd changes along x1.
The workflow fails when a null cell rejects significantly more often than 5% or 10%. The report is the run's summary and the artifact report-linearity.

## Error rates and power of `var_selection_by_permute()`

`var_selection_study.R` (run monthly and by hand by `.github/workflows/var-selection-study.yml`, one job per scenario) runs `bartMachine()` and
`var_selection_by_permute()` at their defaults on data whose first 5 predictors matter (none in `null`): linear effects of decreasing size, Friedman's
function, Friedman's function with correlated predictors and with 100 predictors, and binary classification. For each rule it reports the share of
useless predictors selected, the share of data sets with any false selection, the share of useful predictors found and of exact recoveries. Every data
set is also run through the same procedure with dbarts' fits (same model and rules), with runtime, CPU time and peak memory for both. The workflow fails when, with no useful predictor, the local rule
selects a predictor or a global rule (max or SE) selects anything significantly more often than 5%.

## The other inference and interpretation functions

`function_study.R` (run monthly and by hand by `.github/workflows/function-study.yml`, one job per component) covers the functions the main study
does not reach: `cov_importance_test()` (size and power, for regression, binary, multiclass and ordinal responses), `pd_plot()` (against the true partial dependence, and
against dbarts' and BayesTree's `pdbart`), `bart_machine_hazard_ratio()` (against the true hazard ratio, and against the same ratio from
`BART::surv.bart`), `bart_machine_aft_survival()` (against the true survival curves, and against `BART::abart`), `interaction_investigator()`
(how highly it ranks the true interacting pairs), `investigate_var_importance()` (how highly it ranks the useful predictors, and against the same
proportions from dbarts), `var_selection_by_permute_cv()` (false selections and power, and against the same procedure with dbarts) and
`k_fold_cv()` (its RMSE against the RMSE on new data). Packages are compared only with bartMachine fitting their model, each set to
bartMachine's priors where an argument allows, with runtime, CPU time and peak memory. The workflow fails when `cov_importance_test()` rejects
covariates without effect significantly more often than 5%.
