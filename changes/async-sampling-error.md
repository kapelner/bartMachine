# The sampling error of the mean prediction

## NEWS: New functions and options
* `summary()` and `print()` of a model of two chains or more show the sampling error of the mean prediction, as a share of the variance of `y`: the variance between the chains' mean predictions divided by the number of
  chains, averaged over 50 training rows (`sampling_error` in the list that `summary()` returns). `bart_machine_progress()` shows it for a model that is being built. It falls as chains or draws are added. It is
  not a sign of convergence, as it does not see what is left of the burn-in.
* `summary()` and `bart_machine_convergence_diagnostics()` calculate R-hat and the effective sample sizes on all cores that `set_bart_machine_num_cores()` allows, with the same results. This takes many seconds for
  models with a hundred thousand draws or more.

## ROADMAP
- In ROADMAP.md of this branch already: the item "The sampling error of the mean prediction" (section "Convergence: what a build shows, and the number of chains") now asks for the other languages only.
