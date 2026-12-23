# Ordinal models: tuning, tests, importance, selection and partial dependence in all languages, and what was left in R

Replaces, for these functions, what `changes/ordinal-model-functions.md` says is left: when both are merged, leave out the last sentence of its NEWS bullet ("Models that also have ... still stop with a message") and
its new ROADMAP item.

## NEWS: Additions to the sampler and second forests
* Ordinal models: `bartMachineCV()` also searches (`search = "random"`, `"halving"`, `"bayesopt"`), `interaction_investigator()` and `var_selection_by_permute_cv()` (whose rules are compared by the
  ranked probability score) work, and all functions that build many models, `cov_importance_test()` and `pd_plot()` take models with `linear_covariates` and `random_intercepts` too. The covariate test can
  be of a linear covariate or of the groups, and `pd_plot()` can be of a linear covariate; importance and selection are among the predictors of the trees.

## NEWS: Other
* The packages for the other 13 languages have these functions for ordinal responses, with R's numbers: `k_fold_cv`, `bart_machine_cv` with its searches, `cov_importance_test`, `pd_plot`, `investigate_var_importance`,
  `interaction_investigator`, `var_selection_by_permute` and `var_selection_by_permute_cv`. The default loss is the ranked probability score.

## FINISHED: Ordinal responses
@@FINISHED@@

## ROADMAP
- Remove "Ordinal models in the other languages: cross-validation, importance, partial dependence, the covariate test and variable selection" (an entry of `changes/lang-parity.md`): done.
- Remove, or do not add, "Ordinal models, what is left" (an entry of `changes/ordinal-model-functions.md`): done.
- In "Gaps of 2.3.0 not yet listed here": remove "and the ordinal models' gaps in R itself (no tuning, importance, partial dependence or covariate tests for them)": done.
