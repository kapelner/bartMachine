# bartMachine compared with the BART packages of Python

## NEWS: Other
* The vignette compares bartMachine's Python package with bartz and pymc-bart, in Python (section "Packages in Python"). The monthly calibration study runs the comparison; its report is `calibration/REPORT-python.md`.

## FINISHED: 2.3.1: for CRAN and the registries of the other languages
- [x] **BART packages of other languages.** Only Python has maintained and released ones with an engine of their own: bartz 0.15.0 and pymc-bart 0.14.0. `calibration/python_bakeoff/` compares them with `bartmachine` in Python
      (`calibration-python.yml`, called by `calibration-study.yml`; run 52371861287, and 52405148934 for 16 of the 18 real data sets). bartz has the same model and gives the same accuracy. pymc-bart 0.14.0 with bartrs 0.4.0 gives
      every chain seed 0 (`check_seeds.py`), which the study corrects.
      A Julia package (ecorecipes/BayesianAdditiveRegressionTrees.jl) was not released yet in December 2026.
