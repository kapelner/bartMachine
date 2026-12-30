# The vignettes of the 13 other languages show the checks of the predictions

## NEWS: Other
* The vignettes of the 13 other languages have R's section on checking the predictions, and the checks in the sections on classification, causal effects and survival times. Every number that they print is compared with R's.

## FINISHED: The other languages
- [x] The model diagnostics in the vignettes of the 13 languages. Runs on GitHub at c1f79671: `language-vignettes` 52821369857 (12 languages) and `julia-docs` 52821364757, all passed, numbers equal to R's; Stata's also in StataNow 19.5 (`run_in_stata.py vignette model_checks`, 2 of 2). The models that are checked leave `num_chains` at its default on four threads, as R's: with 4 given, the models of the folds have four chains too, and other numbers.

## ROADMAP
- Remove the two items on the vignettes of the languages ("Finish the vignettes of the languages on the model diagnostics ..." and "(2.4.0) The model diagnostics in the vignettes ..."), and "and the model diagnostics in the vignettes" in the table's row of 2.4.0.
- New item: say in "Checking the Predictions" of R's vignette and in `check_calibration.Rd` that the models of the folds have one chain only if `num_chains` was left at its default.
