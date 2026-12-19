# The bindings of 2.3.0: the engine's model file, the models built on the fits, multiclass classification

## FINISHED: 2.5.0: GPU backend and other languages / Bindings for the major languages
- [x] **The engine's model file in every binding.** `bindings/cpp/bart.cpp` reads and writes through `bartMachine/src/bart_model_file.h`:
      `bart_save()` / `bart_serialize()` write version 2 (compact trees), `bart_save_version()` / `bart_serialize_version()` version 1 or 2,
      `bart_load()` reads both. `bindings/reference/{regression,classification}/model.bart` is version 2 and equals the files R's
      `bart_machine_save()` writes for the same fits (the package's fixtures `tests/testthat/fixtures/engine_v2` are these files);
      `model_v1.bart` beside it is the same fit in version 1, which every binding's tests load. Reference numbers are written as `%.17g`
      (R's parser misreads some shortest decimals by 1 ulp).
- [x] **The models built on the fits, in C, C++ and all 13 languages.** `bindings/cpp/bart_wrapper_models.{hpp,cpp}` (`bart::WrapperModel`)
      and `bart_fit_causal()`, `bart_fit_events()` (survival, competing risks), `bart_fit_recurrent()`, `bart_fit_hurdle()`, `bart_wrapper_*()`,
      `bart_kind_of()`, results as named arrays (`bart_results_*()`); saved as version 3, kinds 10-14. Evidence: `bindings/reference/wrappers/`
      (one model of each kind with its predictions at 10 rows); `check_wrappers_in_r.R` (R's fit of each saves the same bytes, and R's
      `predict()` of each file gives every number of the predictions file: all identical); `cpp_tests/test_c_wrappers.c` (ctest
      `c_wrappers`); every package fits each kind to the file's bytes and reproduces every predicted number with `==`, with 1 and 4 threads.
- [x] **Multiclass classification in C, C++ and all 13 languages.** `bart::Multiclass`, `bart_fit_multiclass()`, `bart_multiclass_*()`: the
      three methods (probit_independent the default, as in R), class order, reference class, probabilities with draws, credible intervals,
      in-sample errors; kinds 20-22 with the class labels in the file. A response with more than two classes in a plain fit gives a multiclass
      model, as in R. Evidence: `bindings/reference/multiclass/` and `check_multiclass_in_r.R` (R's fits save the same bytes, labels,
      probabilities, draws and intervals identical); each package's multiclass tests.
- [x] **The 2.3.0 defaults in the C interface.** `bart_options_default()` takes `sparse`, `sample_k` (now -1/0/1) and `keep_leaf_y_avg` from the
      engine; every binding leaves unset options to the engine (a three-valued `sample_k` where the language had a boolean).
- [x] **Found by the bindings and fixed in the engine or the tools:** the average RMST summed in `long double` (R's `colMeans`; different bits
      on every platform and inside MATLAB): now `EventCurves::average_rmst`, plain double in subject order; `build_multiclass` with an empty
      progress function; `bart_multiclass_covariances()` for methods without covariances (refused); `scripts/vignette/run_examples.R` ran the
      examples in its own environment, so the vignette's `b` and `time` overwrote its loop variable (88 empty blocks, the "incompatible
      dimensions" error of the random-intercepts example); the vignette's sampler examples overwrote the automobile `X`, `y` of the save demo.
- [x] **R's engine-side numbers in every binding, bit for bit.** The C interface gained what R computes in the engine and the bindings had
      computed in their own language: `bart_reduce()` (the engine's `reduce_matrix`: R's means of variable importance, partial dependence,
      `rmse_by_num_trees`, the sigma^2 draws and the tree shapes), `bart_regression_errors()` and `bart_classification_errors()` (R's
      `bart_errors_cpp`: L1, L2, rmse, pseudo-R^2; counts, misclassification, Brier, log loss, in sample and in `k_fold_cv`),
      `bart_average_prediction()` and `bart_replicates()` (R's `bartMachineArr` and `predict_bartMachineArr`). All 13 packages use them in
      place of their own sums (numpy's pairwise mean, Java's compensated `average()`, Julia's pairwise `sum`, ...), each with a test that its
      result `==` the engine's. Evidence: `bindings/reference/{regression,classification}/array_predictions.csv` (the reference fit and 2
      replicates, averaged) equal R's `predict_bartMachineArr(bartMachineArr(bm, R = 3), X)` (identical, regression and classification with
      missing values), and every package reproduces them with 1 and 4 threads; the vignettes' "Averaging Several Models" now gives R's numbers.
      Still computed in each language, as R computes them outside the engine: the OLS sigma^2 estimate, the importance sd (`matrixStats::colSds`)
      and the vignette's coverage shares. The C++ plot code's tree-shape means were sums of quotients; now R's sum then divide.
- [x] **The vignettes of every language have the section "Models built on the fits"** (causal effects, survival on `lung`, downloaded like
      `Pima.te`, competing risks, recurrent events, hurdle, prior weights / constraints / missing values), and every number they print equals
      R's (`bindings/vignette/r_outputs.txt`, from the fixed `run_examples.R`); counts per language in each `TESTED.md`.
