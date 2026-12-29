# Models built in the background (wait = FALSE)

## NEWS: New functions and options
* `bartMachine()` and `build_bart_machine()` have an argument `wait`. With `wait = FALSE` they return at once and the model is built in the background: `bart_machine_progress()` tells how far it is,
  `bart_machine_stop()` ends it early and `bart_machine_wait()` returns the model. A stopped model keeps the draws made after the burn-in, the same number from every chain, and with a `seed` it is
  the model that a run with that many draws gives. Not for multiclass responses, `soft_splits = TRUE` or cross-validation. The default, `wait = TRUE`, changes nothing. In R only so far.

## ROADMAP
- The section "Building models in the background" is in ROADMAP.md of this branch already.
