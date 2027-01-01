# For FINISHED.md, no news for users: TabArena, OpenML-CC18 and data with more predictors than rows

* Calibration study: the 51 tasks of TabArena-v0.1 on OpenML's splits, compared with the errors that TabArena publishes for other methods, and 10 data sets with more predictors than rows
  (`calibration/study_tabarena.R`). `calibration-study.yml` takes `components`, to run only some shards without a pull request.
* Crash corpus: OpenML-CC18 (72 data sets) and 12 data sets with up to 54,621 predictors (`crash-corpus-openml.yml`, monthly); more kinds of model (treatments that depend on a covariate, continuous
  survival times, interval censoring, cross-validation of classification, the data's own classes) and the arguments that only some kinds have.
