# Do the pre-drawn random tables cause the U-shaped SBC histogram? (2026-12-16)

The calibration study's approximate simulation-based calibration (`run_sbc()` in `../run_study.R`, 100 replicates)
gave a mildly U-shaped rank histogram. This experiment tests whether the sampler's pre-drawn tables of 10,000
normals and chi-squares (`num_rand_samps_in_library`) cause it. Answer: no. See `analysis.txt` and the
"Simulation-based calibration" item in `../../ROADMAP.md`.

Arms, 1500 replicates each, same seeds (`500000 + r`), n = 250, 50 test points, 200 trees, 4 cores (4 chains),
250 burn-in, 1000 draws, 99 thinned draws per test point:

- A: the package as of commit 178479f, 10,000-value tables.
- B: the same with `armB.diff` applied (direct normals from the chain's generator, sigma^2 from a Marsaglia-Tsang
  gamma draw), jar rebuilt.
- C: arm A's build with `num_rand_samps_in_library = 1e6`.

Files:

- `sbc_driver.R`: standalone reproduction of `run_sbc()`, also recording 95% credible-interval coverage and width
  for f and sigma^2 summaries. Usage: `Rscript sbc_driver.R <lib> <rep_from> <rep_to> <cores> <num_rand_samps> <out.csv>`.
- `run_all.sh`: runs the three arms (about 75 minutes on 12 cores).
- `analyze.R`: histograms, uniformity and homogeneity tests, edge-bin share with standard errors clustered by
  replicate, coverage, sigma^2 calibration. Run from this directory; it reads the `.csv.xz` files.
- `analysis.txt`: output of `analyze.R` for this run.
- `sbc_A.csv.xz`, `sbc_B.csv.xz`, `sbc_C.csv.xz`: raw ranks and summaries, 75,000 rows per arm.
- `armB.diff`: the direct-draw patch to `StatToolbox.java` (against commit 178479f).
