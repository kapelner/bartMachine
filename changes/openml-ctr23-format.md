# The calibration study reads OpenML's new task format

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **The OpenML-CTR23 shards of the calibration study (`bench-ctr23-1..4`) download their data again.** Since December 2026 OpenML gives a task's data set and response as XML in a text; `openml_source()` of `calibration/run_study.R` reads both forms,
      and `calibration/stationary_prior/fetch_data.R` uses the same functions.

## ROADMAP
- Remove the item on `calibration/run_study.R` and OpenML's tasks that `changes/centre-of-f.md` and `changes/variance-prior-sd.md` propose, if it was added.
