# wait = FALSE for the models of several forests, soft trees and cross-validation

## NEWS: New functions and options
* `wait = FALSE` builds more kinds of models in the background: `bartMachine()` for more than two classes (every `multiclass_method`) and with `soft_splits = TRUE`, `bartMachineCV()`, `bart_machine_causal()` (both methods),
  `bart_machine_bcf()`, `bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()`, `bart_machine_hurdle()` and `bart_machine_count()`. A stop leaves all forests that belong together with the
  same draws, as in a shorter run. A stop before the propensity scores or the cross-validation are done is an error, as there is nothing to use yet. `bartMachineCV(wait = FALSE)` takes every loss, search and `_cvs` argument, `loss_function = "log_density"` and `heteroskedastic_cvs` included. `k_fold_cv()` and `linearity_test()` refuse `wait = FALSE`. The default, `wait = TRUE`,
  changes nothing.

## ROADMAP
- The item for the kinds of models that `wait = FALSE` refused is replaced in ROADMAP.md of this branch by one for the other languages.
