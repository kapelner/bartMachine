# Builds without OpenMP say that they use one core

## NEWS: Corrections
* A package compiled without OpenMP, as on macOS without extra steps, works on one core, but `summary()` and `print()` named the number that `set_bart_machine_num_cores()` had set, e.g. "built in 2.1 secs on 12 cores". They say "1 core" now, with the number of chains, `num_cores` of `summary()`'s
  list is 1, and `set_bart_machine_num_cores()` says that there is no OpenMP. The setting still gives the default number of chains, so results do not change.

## FINISHED: 2.3.1
- [x] A build without OpenMP says "on 1 core" (`threads_in_use()` in `R/src/bart_parallel.h`, `cores_in_use()` in R; seen first in Stata for Windows). Only what is reported changes: the number of chains follows the number of cores that was set, with and without OpenMP, so results are the same bits.
      The summary shows the number of chains where it differs from the cores shown. The tests of the C interface pass on libraries built with and without OpenMP, and the R tests on such a package. The languages' tests that compare a summary with R's text leave out the number of cores, since theirs may have no OpenMP (Swift's never has).

## ROADMAP
- Remove "Builds without OpenMP say how many cores they used wrongly" from 2.3.1.
