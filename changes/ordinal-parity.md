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
- [x] **Ordinal models: tuning, tests, importance, selection and partial dependence in the 13 languages, and what was left of them in R**: the loops are in the engine (`bart_ordinal.h`,
      `bart_ordinal.cpp`), which R, C (`bart_ordinal_*()`, `bart_fit_ordinal_cv()`) and C++ call, so all languages have R's numbers for any number of threads. In R they now take
      `linear_covariates` and `random_intercepts`, the searches of `bartMachineCV()`, `interaction_investigator()` and `var_selection_by_permute_cv()`. `response_transform` and
      `print_tree_illustrations` work beside them: the trees of the model that the ordinal cross-validation builds are drawn once. Evidence, on the merged tree of 2.3.0 (2026-12-24):
      `bindings/reference/ordinal/` (three models: plain, with a linear covariate and random intercepts, cloglog), compared with `==` by `cpp_tests/test_ordinal.py` and by a test in each package;
      C++ tests 33 of 33, address sanitizer 27 of 27; the R suite 4279 passed, 0 failed; `bit-identity a5c75b0 tree` identical; `test-lang` ok in all 13 languages (MATLAB's in Octave,
      Stata's against the stand-in). Before the merge 96 result objects of R's earlier ordinal functions were identical to those of the R code that the engine replaced.

## ROADMAP
- Remove "Ordinal models in the other languages: cross-validation, importance, partial dependence, the covariate test and variable selection" (an entry of `changes/lang-parity.md`): done.
- Remove, or do not add, "Ordinal models, what is left" (an entry of `changes/ordinal-model-functions.md`): done.
- In "Gaps of 2.3.0 not yet listed here": remove "and the ordinal models' gaps in R itself (no tuning, importance, partial dependence or covariate tests for them)": done.
