# bart_machine_update(): new records in a fitted model

## NEWS: New options
* `bart_machine_update(bart_machine, X_new, y_new)` takes new records into a fitted regression or binary classification model. Each chain starts from its own last draw instead of from scratch, so it needs a much shorter burn-in, and the result
  is an ordinary model of all the records with the same posterior as a new fit to them. It can be updated again. New factor levels are taken in. Models with additions to the sampler, multiclass models and those of the wrappers cannot be updated yet.
* `bart_machine_export(include_training_data = TRUE)` also writes the training data, so that the model that `bart_machine_import()` reads can be updated. Such a file holds the raw data; the default is `FALSE`, as before.
  On 20 data sets the held-out error of models updated in 2 to 20 chunks was typically within 1% of a full fit's (`calibration/model_update/`); one update takes 0.6 to 0.8 of the time with 4 chains, about as long as a new fit with the same short burn-in.

## FINISHED: 2.3.1
- [x] **Updating a fitted model with new data**: `bart_machine_update()`, and `bart_machine_export(include_training_data = TRUE)`. The engine starts chains from given trees (`Chain::start_from`, `chain_starts`). Tests: `test-model-update.R` (a long
      update and a long fit from scratch agree in distribution), `test_chain.cpp`, `test_model.cpp`, the sampler's fuzz harness.
- [x] **The benchmark of chunks against a full fit** (`calibration/model_update/`): the mean error ratio is 0.990 in random order (median 1.001), but the upper end of its 95% interval is 1.018, where the rule wanted less than 1.01; a first run had 1.020. So the rule
      is not passed, and whether to release the function, and its default burn-in, is open in ROADMAP.md.
- [x] **Updates with a predictor that matters only in the new records** (`calibration/model_update/drift/`): with the sparse prior, the split probabilities taken over from the old trees kept it out for hundreds of iterations (error of f up to 2.6 times
      the full fit's). An update now starts with equal ones for 10 iterations: 1.01 to 1.08.
- [x] **What an update is worth** (`calibration/model_update/README.md`; `stream.R`, `cost.R`, run by `.github/workflows/model-update-study.yml`): it saves 24 to 40% of the time of a full fit at the defaults and nothing against a fit from scratch with a burn-in of
      50, needs up to 1.38 times the memory, and is more accurate than the short fit only where chains converge slowly. Along a stationary stream the gap to a refit grows with the number of updates, as with long chains.
- [x] **`sim-update` in the monthly extended calibration** (`calibration/study_update.R`): iid rows in 5 and 20 chunks, and the drift that the update failed before, which has a gate in `analyze_study.R`.

## ROADMAP
- To be merged only once the user has decided to release `bart_machine_update()`: the NEWS bullets above assume it.
