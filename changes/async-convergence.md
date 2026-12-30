# The convergence of a model while it is built in the background

## NEWS: New functions and options
* `bart_machine_progress()` also tells how well the chains of a model that is built with `wait = FALSE` agree so far: the split R-hat and effective sample size of f(x) at 50 training rows (the R-hat that `summary()` of
  the finished model reports) and of sigma^2, of the draws made after the burn-in, the same number from every chain. With `draws = TRUE` it returns sigma^2 and the number of leaves of every iteration so far.
  The new function `bart_machine_watch()` plots them and renews the plot until the build has ended. They only inform: nothing stops by itself, and the draws are the same whether anybody looks or not.

## ROADMAP
- The item "Follow the convergence while a model is built" (section "Building models in the background") is removed in ROADMAP.md of this branch already, and `bart_machine_watch()` is added to that of the other languages.
