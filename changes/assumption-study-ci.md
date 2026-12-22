# The assumption checks and more of the inference functions are calibrated on CI

## FINISHED: 2.3.0
- [x] **The studies of the assumption checks run on CI**: `.github/workflows/assumption-study.yml`, one job each for normality (new:
      `calibration/normality/level_and_power.R`), constant variance and independence, monthly, by hand, and when a study changes on a version branch. A job
      fails when a test rejects clearly more often than 5% where the assumption holds.
- [x] **`function-study` covers `cov_importance_test()` for multiclass and ordinal responses**, in six parts each, and **`var-selection-study` fails** when
      the global SE rule selects anything too often without a signal (it keeps to alpha since 2.2.0; the script still said that it promises nothing).
- [x] **`R-tests.yml`**: R CMD check with the full test suite on Linux, macOS and Windows for each push to a version branch that changes the R package.
