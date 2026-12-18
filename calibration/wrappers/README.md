# The 2.3.0 wrappers in the calibration study

The components `sim-causal`, `sim-survival`, `sim-competing-risks`, `sim-recurrent`, `sim-hurdle` and `bench-hurdle` of the calibration
study (`calibration/run_study.R`, workflow `.github/workflows/calibration-study.yml`) live in `calibration/study_wrappers.R`, which also
writes their section of the report (`report_wrappers()`, called by `analyze_study.R`). The data-generating processes, metrics and
competitors are described at the top of that file. All fits use the study's settings: 200 trees, 250 burn-in, 1000 draws in 4 chains.

Competitors, where an R package fits the same kind of model: bartCause and grf (`causal_forest`, a non-BART reference) for causal effects;
BART's `surv.bart` (survival), `crisk.bart` (competing risks) and `pbart` on the same person-time records as `recur.bart` (recurrent
events), each with one chain of 1000 kept draws after 250 burn-in and `keepevery = 1`. No R package fits a BART hurdle model, so
`sim-hurdle` and `bench-hurdle` compare with bartMachine on y itself (`_plain`) and, on the real data, on log(1 + y), back-transformed (`_log1p`).

## Local run at reduced size (2026-12-18)

`smoke_2026-12-18/`: the CSVs and the report section of a local run of every component with `--reps 6 --competitor-reps 3` (the
competitors on 3 replicates) and, for `bench-hurdle`, 5 folds (`BART_STUDY_FOLDS=5`), on the working tree of the v2.3.0-wrappers worktree
(commit 80fe789 plus uncommitted edits), 4 cores. These are first numbers, to check that the components run; the full run (100 replicates,
10 folds) is the CI run. Cells: mean over replicates (standard errors in `report_section.md`).

| component | bartMachine | competitor |
|---|---|---|
| sim-causal, hill | ATE cov 0.83 (6 reps), width 0.47, PEHE 0.34, CATE cov 0.974; 0.7 s | bartCause: cov 1.00 (3), width 0.44, PEHE 0.30, CATE cov 0.975; 4.0 s. grf: PEHE 0.40, CATE cov 0.73 |
| sim-causal, targeted selection | ATE cov 0.83, bias +0.04, PEHE 0.38, CATE cov 0.970 | bartCause: bias -0.06, PEHE 0.49, CATE cov 0.89. grf: bias +0.51, ATE cov 0/3 |
| sim-causal, binary | ATE cov 1.00, PEHE 0.097, CATE cov 0.973 | bartCause: PEHE 0.090, CATE cov 0.958. grf: PEHE 0.095, CATE cov 0.80 |
| sim-survival | RMSE of S(t\|x) 0.093, cov 0.991, RMST cov 0.997; 1.5 s | surv.bart: RMSE 0.089, cov 0.992, RMST cov 1.00; 25 s |
| sim-competing-risks | CIF1 RMSE 0.105 cov 0.987, CIF2 0.084 / 0.988; 3.0 s | crisk.bart: 0.094 / 0.994, 0.088 / 0.978; 48 s |
| sim-recurrent | intensity RMSE 0.039 cov 0.989, expected events RMSE 1.32 cov 0.990; 2.6 s | pbart: 0.035 / 0.985, 1.25 / 0.973; 44 s |
| sim-hurdle | RMSE of E(y\|x) 0.96, CI cov 0.997, PI cov 0.974 (width 13.3) | bartMachine on y: RMSE 1.32, CI cov 0.990, PI cov 0.947 (width 17.4) |
| bench-hurdle (ctr23_forest_fires, 5 folds) | RMSE 54.9, MAE 19.3, PI cov 0.967 (width 98) | on y: 68.7, 27.7, 0.946 (154); on log(1 + y): 55.3, 13.1, 0.946 (53) |

Read with the replicate counts in mind (6 and 3). What they show: the wrappers are about as accurate as the packages that fit the same
models and 10 to 17 times as fast; the intervals of the discrete-time models over-cover (0.99) in both implementations, as BART intervals
for f often do; the sd overlap rule flags about 10% of the units at 200 trees in the two continuous settings (52 and 50 of 500), so
`exclude_flagged` is off by default. The dedicated causal study with 100 replicates at the package defaults is in `calibration/causal/`.
