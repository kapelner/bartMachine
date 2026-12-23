# Reverse-dependency check, maintainer notes and two patches for 2.3.0

## FINISHED: 2.3.0
- [x] **The reverse dependencies against 2.3.0** (commit 6717f94, 2026-12-22): `scripts/revdep/direct_checks.R` with 1.4.4 (CRAN), 1.4.5 and 2.3.0, and
      `scripts/revdep/check_packages.sh` with 1.4.4 and 2.3.0, whose results are the same for all 8 packages. bartMan's `extractTreeData()` and what
      is built on it fail with 2.x. bartXViz's `barps()` gives intervals of 0 with 2.3.0; they are right with 1.4.5 (and 0 with 1.4.4). Everything else that was run
      works. The table in `bartMachine/cran-comments.md` is renewed.
- [x] **Patches for bartMan 0.2.1 and bartXViz 1.0.11** (`metadata/maintainer_notes/*.patch`, not in the repository). They work with 1.4.4, 1.4.5 and
      2.3.0: with the first two, bartMan's tree data are identical to those without the patch; with all three, bartXViz's bounds equal those of
      `calc_credible_intervals()`.

## ROADMAP
- CRAN release of 2.3.0, the item on the notes to the maintainers: they are updated to 2.3.0; sending them, with the date, is left.
- CRAN release of 2.3.0, new item: repeat the reverse-dependency check on the final release code (the R code has changed since 6717f94), outside the sandbox.
- The same item: with 1.4.5 as the old version (`check_packages.sh` was run with 1.4.4), since 1.4.5 goes to CRAN first; and `R CMD check` of the
  patched bartMan and bartXViz.
- The same item: tidytreatment is an eighth reverse dependency (`Enhances`), which `scripts/revdep/direct_checks.R` does not call. Its `epred_draws()`,
  `predicted_draws()` and `residual_draws()` methods were not run (they need tidybayes attached), and it has no note. Its
  `covariate_with_treatment_importance()` returns the counts of `interaction_investigator()`, which 2.1.0 corrected (they were halved).
