# The page on the end of the burn-in is for all languages

## NEWS: Other
* The page "Can bartMachine tell when its burn-in is over?" (`vignette("burn-in")`, and [on the website](https://kapelner.github.io/bartMachine/articles/burn-in.html)) is for all 14 languages and has its example, the comparison of three
  values of `num_burn_in` by cross-validation, in each of them. The example is also in the vignette of every language. (This belongs to the bullet on the new vignette `vignette("burn-in")`.)

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **The page on the burn-in is one page for all 14 languages.** Its source is `bindings/vignette/burn-in.src.md`; `scripts/vignette/burn_in_page.py` takes the example from the vignettes, where every language runs it and compares
      its numbers with R's, and writes `R/vignettes/burn-in.Rmd`, from which the website's page (same address as before) and R's packaged vignette are made. The responses of the example are rounded to 6 decimals, so that they are the
      same on every machine: of its six numbers one changed (1.103 to 1.114), and what the text says stays true, also with three more seeds. A stale page fails `vignette_source.py check`, `scripts/dev/run checks` and the workflow vignette-freshness.

## ROADMAP
- Nothing new. The item on `vignette("burn-in")` in the other languages' documentation, which `changes/vignette-responses-languages.md` would have added, is done and was taken out there.
