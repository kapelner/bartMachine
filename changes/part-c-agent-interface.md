# Quiet mode, summary() returns its numbers, tidy()/glance() of plain models, clearer errors, fingerprint tests

## NEWS: New options
* `options(bartMachine.verbose = FALSE)` silences the package's messages for the session (quiet mode): the start-up message, building
  (`bartMachine`, `build_bart_machine`, `bartMachineCV`, `bart_machine_bcf`), predicting, `set_bart_machine_num_cores`,
  `cov_importance_test`, `linearity_test` and variable selection. It is the default of their `verbose` argument, which still wins when
  given; printed output that is asked for (`print`, `summary`, the diagnostics, plots) is unchanged. Results do not depend on it.

## NEWS: New functions
* `tidy()` and `glance()` (generics, broom) for models of `bartMachine()`: a row per predictor with its share of the splits (or trees)
  and its count, and one row with the model's size, in-sample fit and R-hat.

## NEWS: Other (a new section of 2.3.0, after "Changes in results")
* `summary()` of a `bartMachine` model returns, invisibly, a list of the numbers it prints (`rmse`, `PseudoRsq`, `sigsq_mean`, `rhat`,
  `confusion_matrix`, ...; see `?summary.bartMachine`) instead of the model. `print()` still returns the model. The printed text is
  unchanged.
* Clearer error messages: about thirty messages of building, cross-validation, prediction and plots now name the argument to change and
  say how (`y has 39 values but X has 40 rows`, `new_y has levels the model was not trained on: z`, `Give both new_data and new_y`, ...),
  and two named the wrong thing (`plot_y_vs_yhat()` spoke of X and y; `check_bart_error_assumptions()` of convergence diagnostics).

## FINISHED: Agents (a new heading under 2.3.0)
- [x] **Part C of the agent-friendliness plan** (released by the 2.3.0 coordinator, done in the main checkout):
      - quiet mode: `getOption("bartMachine.verbose", TRUE)` as the default of `verbose` in the 13 functions whose `verbose` only prints
        messages (not in `print`, `summary`, the diagnostics or the plots, where it is the output), and in `.onAttach`; `?bartMachine`
        section "Quiet mode"; the MCP server sets it;
      - `summary.bartMachine` computes its numbers once, prints them and returns them (`convergence_summary_stats` split from
        `convergence_summary_line`); the printed text is byte for byte the same (`test-print-every-object.R`, `test-quiet-summary-tidy.R`);
      - `tidy.bartMachine` / `glance.bartMachine` (R/bart_package_tidy.R) from the engine's inclusion shares and split counts
        (`bart_inclusion_shares_cpp`, `bart_count_splits_cpp`, `engine_col_sums`) and summary()'s list;
      - error-message audit of the 160 `stop()` of the R layer (checkmate's assertions already name the argument): 29 rewritten,
        tests in `test-error-messages.R` and the updated coverage tests;
      - `test-fingerprints.R`: 13 results of seven seeded fits (regression, classification, missing data, interaction constraints, two
        chains, thinning, sampled k) with the current defaults and fixed `num_chains`, compared with `fixtures/fingerprints.rds` bit
        for bit, with 1 and 2 threads (the engine's seeded fits are also checked through `bindings/reference/` by the C tests and
        `test-model-file.R`);
      - `bit-identity HEAD tree`: DIFFERENT: none. The skill (rules 10 and 11, recipes 0 and 1) and the MCP server (`summarize_model`
        returns summary()'s numbers and the shares of the splits) are updated.

## ROADMAP
- Agent-friendliness plan, part C: done. Not done, by decision: a `test-fast` tier, since the whole R suite takes 85 s (2026-12-20,
  NOT_CRAN=true, 3870 tests; the slowest file, test-refits.R, 18 s) and the C++ tests seconds, so a second tier would save under a
  minute. Still open: refreshing the graft index automatically (a hook in scripts/, not done).
