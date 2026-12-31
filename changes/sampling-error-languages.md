# The sampling error of the mean prediction in the summaries of every language

## NEWS: The other languages
* The summaries of the 13 other languages have the line of R's `summary()` on the sampling error of the mean prediction, and their `summary_values` (in each language's case style; in Stata `r()` of `bartmachine_summary`) have the number, `sampling_error`,
  with R's bits. Where there is none (one chain, a censored response, a loaded model, too few draws) the line gives R's reason and the number is missing.

## FINISHED: Predictions, builds in the background and the packages of Python
- [x] The sampling error of the mean prediction in the summaries of the 13 other languages: `ModelAssembly::chains_of_f()` in `bindings/cpp/bart.cpp`, from the draws that give the R-hat of the summary, with R's reasons where there is none; no new C function.
      The printed summaries and numbers of `bindings/reference/` are R's again and only gained lines (no model, prediction or other line changed); `cpp_tests/test_checks.py` checks the reasons. On fe0ad3f4 all jobs passed of
      languages (52927963700, all 13 and C), language-vignettes (52927966770), julia-docs (52927976358), cpp-checks (52927969954, with the sanitizers and valgrind) and parity (52927973170). Not run: Stata itself, only its stand-in. R-CMD-check (52927979395)
      failed in `test-background-models.R:96` and, on macOS, `test-background-cv.R:140,144`, where the build ended before the test stopped it; the branch changes nothing in `R/`, and a7e9945c of another branch fails the same way (52923790447).

## ROADMAP
- Remove the item "(2.4.0) The sampling error of the mean prediction, which R's `summary()` and `bart_machine_progress()` show, in the summaries of every language" (its part on the summaries is done; what `bart_machine_progress()` of the languages lacks is for the branch `background-models-languages`).
