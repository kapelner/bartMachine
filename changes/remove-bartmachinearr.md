# bartMachineArr is removed: one model with more chains does the same

## NEWS: Changes that break code
* `bartMachineArr()` and `predict_bartMachineArr()` are removed: they only stop with a message that says what to use instead. One model with more chains averages over them too, and also gives intervals and convergence diagnostics. Instead of
  `predict_bartMachineArr(bartMachineArr(bartMachine(X, y), R = 10), new_data)` use `predict(bartMachine(X, y, num_chains = 10), new_data)`; for as many draws as 10 models had, multiply `num_samples` by 10. The models in an array that an
  earlier version saved still work one by one: `rowMeans(sapply(array, predict, new_data))`. Of the packages for the other languages, none of which was released with them, the counterparts are gone.

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **`bartMachineArr` is removed** in R, the 13 other languages, and the C and C++ interfaces (`bart_replicates()`, `bart_average_prediction()`), as one model with more chains does the same averaging and also gives intervals and diagnostics. In R both names stay as
      functions that stop and name `num_chains` (`?"bartMachine-defunct"`, `test-renamed-arguments.R`), as does `predict()` of an array that an earlier version saved. No file of `bart_machine_export()` or `bart_machine_save()` ever held an array: both take one model only. In Stata
      `bart_machine_arr` and the option `average()` of `predict` are gone. No other result changes.

## ROADMAP
- 2.4.0, the item on the 100 files that Stata's `net install` takes: without `bart_machine_arr` and its help the package installs 98 files (96 `f` lines, the licenses and the plugin), so one more command with its help fits before a second package is needed.

## For burn-in-languages, which builds the vignettes again (delete this part when merging)
- The texts are changed in the three sources: `R/vignettes/bartMachine.Rnw`, `bindings/vignette/vignette.src.md` and `julia/docs/src/vignette.md`. The section "Averaging Several Models" (`subsec:bart_arrays`, lines 3363-3389 before this change) is gone, "and several models can be
  averaged" in the introduction of the section on the extensions, and `bartMachineArr` in the list of functions that take the model's seed. The section on chains has one more sentence on `num_chains`.
- To redo: `r_lines.py remap`. In the `.Rnw`, lines after the new sentence moved by +3, those after the removed section by -24; the block at line 3376 no longer exists.
- To redo: `r_outputs.txt`: its block "line 3376" goes, and the line numbers of the others move. No output after it changes: the block only set `set.seed(1)` and made `bart_machine_arr` and `y_hat_arr`, which nothing uses; every later example has a `seed` or its own `set.seed()`.
  (Read from the source, not run.)
- In Python and Ruby the removed block also read the data that the next one uses (`X` and `y` of `friedman_interactions_train.csv`); these two lines are now in the block that saves the model (R's line 3414).
- To redo: `vignette_source.py assemble`, the pages of all languages with their outputs, `python/docs/vignette.ipynb`, `matlab/doc/Vignette.m`, and the prebuilt PDF and HTML. They still have the section, and call functions that no longer exist.
- Generated files edited by hand here, as tests compile or read them: only the block was deleted from `rust/bartmachine/tests/vignette.rs`, `go/vignette_test.go`, `stata/bartmachine_vignette.do`, `stata/bartmachine_vignette.sthlp` and `stata/tests/vignette_help.smcl`.
- The entry 3376 is gone from the tables of `check_vignette.py` (Python, JavaScript, Ruby, MATLAB) and `stata/tests/vignette_run.py`.
