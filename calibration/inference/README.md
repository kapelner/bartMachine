# Do the permutation tests and selection rules have the error rates they promise?

`null_rates.R` applies `cov_importance_test()`, `linearity_test()` and `var_selection_by_permute()` to many data sets in which the null hypothesis is true and
counts how often they find something. It ends with an error if a test rejects clearly too often. Run it after any change to these functions.

It was written for 2.1.0, when reading the code showed that the omnibus test compared the models of a permuted response with the original one. Until then, versions were
only compared with each other, which cannot show an error that they share. Results at the 5% level (versions before 2.1.0 with 40 data sets, 2.1.0 with 200; 39
permutations, short chains):

| Test or rule, data without the effect | 2.0.0 | 2.1.0 |
|---|---|---|
| Omnibus `cov_importance_test()`, regression | 100% | 2.5-5.5% (all regression tests) |
| `linearity_test()` | 100% | 3.5% |
| `cov_importance_test()` of given covariates, classification | about 15% next to a useful predictor | 1.5-4.5% (all classification tests) |
| `var_selection_by_permute()`, local rule, share of useless predictors selected | - | 3.5-3.9% |
| `var_selection_by_permute()`, global rules | - | at most 2.5% |

The p-value was b / (B + 1) when these were run, with b of the B permuted models at least as good as the model, and is (b + 1) / (B + 1) now. The scripts' cutoff
moved with it, from 1/40 to 2/40, so both reject for b <= 1 and the rates in the tables stay as they are.

The rates of `var_selection_by_permute()` were measured with the cutoffs before 2.1.0's correction, the 1 - alpha quantiles of the 40 null values alone, with which a
useless predictor could be selected at up to 3/41 = 7.3%. The cutoffs now count the observed value among the null ones (at most 2/41 = 4.9% for the local and
global max rules), so a new run should give lower rates. It has not been done yet.

## Several covariates: permuted together or each by itself

Since 2.1.0, `cov_importance_test()` permutes the rows of all tested covariates together. `group_permutation.R` tests three collinear covariates (correlation
about 0.96) in 200 data sets of 100 records, the same for both ways:

| Rejected at 5% | Each by itself (before) | Together (2.1.0) |
|---|---|---|
| No effect | 3.0% | 4.5% |
| Weak effect | 17.5% | 26.5% |

Permuted together, the error rate stays at the level and the test finds more.
