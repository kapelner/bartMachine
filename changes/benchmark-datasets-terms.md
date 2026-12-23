# The data sets in the R package: sources, terms, and six taken out of benchmark_datasets

## NEWS: Changes that break code
* `benchmark_datasets` no longer has `ankara`, `baseball`, `boston`, `compactiv`, `ozone` and `pole`, whose terms conflict with the package's license or are not stated.
  `triazine`, `wine.red` and `wine.white` stay. `Boston` is in the package MASS.

## NEWS: Other
* The help pages of `automobile` and `benchmark_datasets` give the source, the terms (CC BY 4.0) and the changes of every data set.

## FINISHED: 2.3.0: new models that keep the core assumption
- [x] **The sources and terms of the data sets in the package.** `benchmark_datasets` said only "See vignette for details", and the vignette did not say. Each data set was
      compared with public copies value by value (2026-12-23), and all were identified. `automobile`, `triazine`, `wine.red` and `wine.white` are under CC BY 4.0
      (stated on their UCI pages): they stay, with the attribution in the help pages and `inst/COPYRIGHTS`. Taken out, as the maintainer decided: `boston`, `ozone` and `pole`
      (no terms stated), `ankara` (from Weather Underground: personal, non-commercial use, no distribution), `baseball` (Journal of Statistics Education: the
      contributor's consent is needed for published material) and `compactiv` (Delve's notice: non-commercial purposes only; whether it covers the data is not said; in
      294 of its 8192 rows the last four columns also hold the values of other variables). No example, test, vignette, language package or MCP server used them. The three
      scripts that did (`bart_package_paper/appB.R`, `calibration/java_vs_cpp/cases.R`, `calibration/stationarity/change_any_node_accuracy.R`) read the same data from
      `datasets/` through `datasets/benchmark_datasets_removed.R`, which gives data frames with the same values and types.

- [x] **The same data sets in the repository's `datasets/`**: the copies of the six, the smaller versions of `r_boston.csv`, `r_cars.csv` and `r_bbb.csv` are deleted.
      `datasets/download_data.R` downloads the six from public copies when a script or a study in CI needs them, and compares their MD5 with the former files.
