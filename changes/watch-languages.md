# The live plot of a build in the background, in every language

## NEWS: The other languages
* `bart_machine_watch()` in all 13 language packages: while a model is built in the background it plots sigma^2, or the number of leaves, of every chain by iteration, with the end of the burn-in and the
  convergence so far, until the build has ended. Python, MATLAB, Octave and Stata renew a window of their own graphics; the other languages give every plot to a function of yours. The result has the draws so far
  (not in Stata).

## FINISHED: Predictions, builds in the background and the packages of Python
- [x] `bart_machine_watch()` in the other languages. The C interface has two more functions: `bart_build_progress_draws()`, the progress with the draws of every iteration so far, and `bart_plot_build()`, R's plot of
      them. `cpp_tests/test_bindings.cpp` compares the plot with R's own of six sets of draws (`bindings/reference/watch/`, `make_watch_reference.R`): texts, limits of the axis, colors, and the points that are left of
      long chains. A watched build gives the same bytes as a fit (`cpp_tests/test_c_background.c` for nine kinds of model, and the tests of the packages).
      On GitHub on a17703e8: languages.yml 53045623728 (all languages and platforms), cpp-checks.yaml 53045626400 and parity.yml 53045629443, all passed. Not run: Stata itself (its plugin was
      tested without it), and nobody has looked at the plots on a screen.

## ROADMAP
- In "Building models in the background", remove `bart_machine_watch()` in the other languages from the open item (no version planned): it is done, and with `changes/background-models-languages.md` nothing of that item is left.
- "GPU backend: what is left", the item on Stata's 100 files: with `bart_machine_watch.ado` the package installs exactly 100 (98 `f` lines, the licenses and the plugin), so the next command needs the second package first.
