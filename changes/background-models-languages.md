# Builds in the background of every kind of model, in every language

## NEWS: The other languages
* All 13 language packages build every kind of model in the background, as R does: models of several classes, `bart_machine_cv`, causal effects and Bayesian causal forests, survival, competing risks,
  recurrent events, hurdle models and counts have `wait = FALSE` in the form of each language. A stopped model has the same draws in all of its forests; one stopped before its propensity
  scores or its cross-validation were complete is an error that says so.
* `bart_machine_progress` of the 13 language packages also has the convergence of the chains and the sampling error of the mean prediction so far, as R's.

## FINISHED: Predictions, builds in the background and the packages of Python
- [x] Builds in the background of the remaining kinds of models in all languages. One handle, `bart::ModelBuild` and `bart_build` in C, serves every kind (12 more functions that start one, `bart_build_kind()`,
      `bart_build_stats()`, `bart_build_progress_convergence()`). The engine's wrappers tell a caller that can stop them when their arguments are checked, so that a start gives wrong arguments as errors. A build is identical
      to the fit that waits, and a stopped one to the shorter run, for every kind (`cpp_tests/test_c_background_kinds.c`, under both sanitizers, and a test file in each package).
      The sanitizers found two mistakes: a table of numbers of the engine (`log_gamma()`) and the state of the GPU were destroyed at the end of the program before a build that nobody waits for had
      ended, if that build was the first to use them (also possible for the kinds that there were before).
      GitHub's Windows runners found two more. With MSVC a wrong argument of the wrappers and causal forests ended the program (C#, PHP), because the functions that read the options stood inside
      `extern "C"`, where MSVC takes it that nothing throws. Go's tests did not start, because `std::promise` needs variables that the libstdc++ of Git for Windows, first on the PATH, does not have.
      At 3884ebfe all is well on GitHub: languages 53023072657, language-vignettes 53023077520, julia-docs 53023082580, cpp-checks 53023087083.

## ROADMAP
- In "Building models in the background", the open item keeps only `bart_machine_watch()` in the other languages (no version planned); the rows `(wait)` of `bindings/parity.csv` are filled in for all 13 languages.
- Remove the row "In the 13 other languages: builds in the background" from the table of versions (2.4.0).
- New item (no version planned): the C interface has no number of chains for multiclass, wrapper and BCF models, so after a stop that leaves a chain out, Stata's `e(num_chains)` of a multiclass model is the number asked for.
