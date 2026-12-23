# The other languages offer every function of R's, and a check keeps it so

## NEWS: Other
* The packages for the other 13 languages offer what R's bartMachine offers: also Bayesian causal forests, linear parts, random intercepts, censored and ordinal responses, heteroskedastic
  noise, `bartMachineCV()` with its searches, variable selection by cross-validation, the checks of the assumptions about the noise, `tidy()`, `glance()` and R's messages.
  Their functions have R's names, in each language's case style (`calc_credible_intervals`, `calcCredibleIntervals`, `CalcCredibleIntervals`), the same in all 13.
  `bindings/LANGUAGES.md` has the table, and what only R has, with the reason.

## FINISHED: The other languages: what R does that they don't yet
- [x] **The rule**: every function that R's bartMachine exports has a counterpart in every language, or a reason why not. In `bindings/CONTRACT.md` ("The rule: parity with R") and AGENTS.md
      ("Invariants"): every function has R's name in the language's case style and the same behavior and defaults everywhere; a new export comes with its counterparts, or with `missing` cells and a roadmap item, in the same change.
- [x] **The parity manifest**, `bindings/parity.csv`: a row for each of the 53 exports and 17 S3 methods of NAMESPACE, and 19 rows of kind `option` for what a name alone hides (the option
      `bartMachine.verbose`, multiclass models, causal forests, draws, limits), a column per language, reasons for the cells `n/a`. "What only R has", "Where the 13 differ" and the name map of
      `bindings/LANGUAGES.md` are generated from it (`scripts/check_parity.py --write`). R only: `bart_machine_num_cores`, `bart_machine_upgrade` and, but for Python and JavaScript, `mcp_serve`. An independent
      review found names that hid a partial function; each has a row now, and its `missing` cells are the items below.
- [x] **The check**, `scripts/check_parity.py`, in `scripts/dev/run checks` and `pre-push`: it reads NAMESPACE, the public names in each package's sources (no toolchain), ROADMAP.md and the entries that wait in
      `changes/`. It fails for an export or method without a row, a name that a package does not publicly have or that belongs to another kind of model, a `missing` cell without an open item that names the
      function, the case and the language, an `n/a` without a reason, and tables of LANGUAGES.md that the manifest does not give. JavaScript's names must be declared and defined. Evidence:
      `scripts/test_checks.py` breaks each of these in a copy, with the false names that the review got past the first version. It checks names, not what the functions compute: that is for each package's tests.
- [x] **R's names in the 13 languages**: every function that R exports has R's name in the language's case style, the same in all 13, instead of names of the packages' own (`fit`, `cross_validate`,
      `permutation_test`, ...). `bart_predict_for_test_data` and `bart_machine_get_sd_posterior` are functions of their own; `pd_plot` gives the values and the figure, `plot_convergence_diagnostics` R's four
      figures; `bart_machine_load` reads every kind of model; functions that came in pairs have R's argument (`type`, `num_draws_per_row`, `stop_alpha`, `regression_kludge`). `summary` is the printed text and
      `summary_values` the numbers for every kind of model. The few cases that a language's types or rules force to differ are in `bindings/CONTRACT.md` ("Names"). The C and C++ interfaces keep their names.
      Evidence: `scripts/check_parity.py`, which reads the names in the packages' sources.
- [x] **The gaps found when the manifest was filled**: the tests of constant variance and of independence, the test of normality as R returns it, the list of `summary()`, `tidy()` and `glance()` of plain
      models, `tidy()` and `augment()` of causal ones, `bart_machine_build_info()`, and the messages of `verbose` for the models with additions to the sampler and the causal forests.
      The three checks have R's names in every language's case style (`check_assumption_error_normality`, ...), and the first two draw their own plots, as R's (`plot`, on by default); the function that drew
      both figures at once is gone. C interface: `bart_check_homoskedasticity()`, `bart_check_independence()`, `bart_check_error_normality()`, `bart_assumption_test_name()` / `_structure()`,
      `bart_summary_values()`, `bart_extended_summary_values()`, `bart_multiclass_summary_values()`, `bart_summarize_draws()`, `bart_extended_fit_messages()`,
      `bart_bcf_fit_messages()`, `bart_build_info()`, with the same in C++. Evidence: `bindings/reference/checks/` (R's numbers, `make_checks_reference.R`) and
      `cpp_tests/test_checks.py` (ctest `checks`): every number bit for bit, but the Shapiro-Wilk and t-tests, which R computes itself, to 1e-9; the same with GCC's address and
      undefined-behaviour sanitizers. Quiet mode needed nothing: `verbose` is off by default in the 13.
      Fixed on the way: the `sig_sq_est` that the C interface keeps for the summary was up to 1 ulp off R's.
- [x] **Multiclass models: partial dependence, importance and the covariate test** in the C and C++ interfaces: `bart_multiclass_partial_dependence()`, `bart_multiclass_inclusion()`,
      `bart_multiclass_permutation_test()` and their three plots; the test of normal residuals for regressions with additions to the sampler, as R allows it; and `averaged_ate_draws` of a causal forest,
      without which `tidy()` of one that leaves flagged units out gave the effect over all units. Evidence: R's numbers in `bindings/reference/checks/`, `cpp_tests/test_checks.py`, bit for bit.
- [x] **R's messages during a fit and its warnings** in every language, behind `verbose` (off by default): shared texts of the C interface (`bart_fit_messages()` and its relatives). Evidence:
      `bindings/reference/studies/messages.txt`, `cpp_tests/test_studies.py` and each package's tests.
- [x] **Cross-validation that behaves the same everywhere**: `k_fold_cv` gives R's errors and the best point, `bart_machine_cv` is `bartMachineCV()` with its refit
      (`bart_k_fold_cv()`, `bart_fit_cv()`); **the hyperparameter searches** (random, halving, Bayesian optimization) and **`var_selection_by_permute_cv`** (`bart_select_variables_cv()`).
      Evidence: `bindings/reference/studies/`, compared with `==` in C and in each package.
- [x] **Smaller gaps**: inclusion counted by trees, the split probabilities and concentrations of the sparse prior, `regression_kludge` (to 1e-10: R's slope is `lm()`'s), the convergence
      diagnostics of multiclass models, and in Stata the leaves shared by rows (`node_prediction_training_data`) and the model matrix (`dummify_data`).
- [x] **Bayesian causal forests and the additions to the sampler** (a linear part, random intercepts, censored and ordinal responses, heteroskedastic noise) in C, C++ and the 13 languages, and
      recurrent events and the cumulative incidence of competing risks in Stata. `bart_fit_extended()`, `bart_fit_ordinal()`, `bart_fit_bcf()`; model file kinds 30 to 35. Evidence:
      `bindings/reference/extended/` (R's files, predictions and printed text), `cpp_tests/test_extended.py` and each package's tests of these models: the same bytes and numbers.
- [x] **Recipes for the other languages** in `skills/bartmachine/references/recipes_<language>.md`, one file for each of the 13.

- [x] **R's names in every language**: every function has the name of R's function in the language's case style, the same in all 13 (`calc_credible_intervals`, `calcCredibleIntervals`,
      `CalcCredibleIntervals`), and the arguments have R's names; what cannot follow R is listed in `bindings/CONTRACT.md`, "Names" (asked by the user, 2026-12-22).

Evidence for this section: `scripts/dev/run test-lang` of each of the 13 languages on 2026-12-23, on 34c6529 (this work with v2.3.0's 4ab55c4 merged in) and the few files committed after it: ok for python, julia,
javascript (WebAssembly too), matlab (in Octave 11.1; not in MATLAB itself since the names changed), java, csharp, ruby, rust, go, php, swift, erlang and stata (in Stata MP 19.5), none skipped; `test-cpp` and `sanitize address` and `thread` ok.
The Octave tests now start with `--norc`, since a `~/.octaverc` can put another checkout's toolbox on the path.

## ROADMAP
In the section "The other languages: what R does that they don't yet": remove the paragraphs above the list and its items (done: the entries above) but "Stata's leftovers from the native
package", which stays, and add these. Each names the cells of `bindings/parity.csv` that say `missing`; `scripts/check_parity.py` reads them here until they are merged. Do not add the items that
`changes/heteroskedasticity-tests.md`, `changes/independence-tests.md` and `changes/agents-14-languages.md` propose for the other languages: done here.

- [ ] **Ordinal models in the other languages: cross-validation, importance, partial dependence, the covariate test and variable selection**: `k_fold_cv()`, `bartMachineCV()`, `cov_importance_test()`, `pd_plot()`,
      `investigate_var_importance()` and `var_selection_by_permute()` take (ordinal) models in R and are missing in every language. First their loops move from `R/bart_package_ordinal.R` into the engine (as
      `multiclass_cross_validate()` and `multiclass_permuted_losses()` are), then into the C and C++ interfaces with reference numbers made by R, then into the 13 packages. The ranked probability score
      (`loss_function = "RPS"`) is the default loss and the statistic of the test; `pd_plot()` gives every level's probability and the latent mean.
- [ ] **The tools of the MCP servers in Python and JavaScript**: the counterparts of R's `mcp_serve()` do less than it: in Python and JavaScript there is no
      `check_assumption_homoskedasticity` or `check_assumption_independence`, no models with additions to the sampler, no `method = "bcf"`, no survival curves of censored models (`times`,
      `log_scale`). The packages have all of these functions (`mcp/python`, `mcp/javascript`, `tools.json`).
- [ ] **The trees drawn to files**: `bartMachine(print_tree_illustrations = TRUE)`, which draws every tree of the posterior to PNG files, is in every language missing. `extract_raw_node_data` has the numbers.
- [ ] **The parity check on GitHub**: `scripts/check_parity.py` in `.github/workflows/cpp-checks.yaml` beside the other checks, with a trigger on the language folders and `bindings/`
      (`scripts/test_checks.py`, which that workflow runs, includes it, but the workflow does not run when only a language changes).
