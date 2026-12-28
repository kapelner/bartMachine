# bart_machine_update(): new records in a fitted model

## NEWS: New options
* `bart_machine_update(bart_machine, X_new, y_new)` takes new records into a fitted regression or binary classification model. Each chain starts from its own last draw instead of from scratch, so it needs a much shorter burn-in, and the result
  is an ordinary model of all the records with the same posterior as a new fit to them. It can be updated again. New factor levels are taken in. Models with additions to the sampler, multiclass models and those of the wrappers cannot be updated yet.
* `bart_machine_export(include_training_data = TRUE)` also writes the training data, so that the model that `bart_machine_import()` reads can be updated. Such a file holds the raw data; the default is `FALSE`, as before.
