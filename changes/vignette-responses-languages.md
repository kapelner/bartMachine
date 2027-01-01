# The vignettes are the same in all languages

## NEWS: Other
* The vignettes of the 13 other languages have nearly all that R's has: building in the background, a linear part and random intercepts, censored responses, heteroskedastic BART, a transformed response,
  quantiles, errors of any shape, counts, more than two classes, ordinal responses, Bayesian causal forests, the changes since the original publication, the calibration study with its tables,
  interoperability, models of old versions, the plans and the references. Their numbers equal R's.

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **The vignettes are the same in all 14 languages.** The sections, examples, tables and statements of R's vignette that the others lacked are in `bindings/vignette/vignette.src.md`, and in Julia's page,
      which now takes what it shares word for word from there. The section on calibration and the references are made from the `.Rnw` (`make_calibration.py`). Two examples are still only described (see the roadmap). Left out, and said: installing R's package, bartMan and bartXViz.
      `bindings/vignette/README.md` has the rule that a new section goes into all of them in the same change.

- [x] **The vignette's examples with `rexp()` give the same numbers on every machine.** The last bit of `rexp()` differs between builds of R (fused multiply-add), and the chain of the quantile example ended elsewhere on GitHub.
      The simulated responses are rounded to 6 decimals, in the vignette and in `export_data.R`; with the draws computed without fused operations, or moved by one unit in the last place either way, the rounded data are
      bit-identical. The quantile example's numbers and the sentence after it changed.

## ROADMAP
- New item, for 2.4.0 or later: what the vignettes of the other languages say and R's does not (see the report of `vignette-responses-languages`), into `R/vignettes/bartMachine.Rnw`.
- New item, for 2.4.0 or later: `vignette("burn-in")` of R in the other languages' documentation, or as one page of the website for all: 1,500 words of text that hold for every language, and one example of 20 lines (a few values of `num_burn_in` compared by cross-validation) to write in 13 languages.
- New item, for 2.4.0: two examples of R's vignette that the others only describe: the weights of the sparse prior (R's block 2714, in all but Julia; `split_probabilities`, in Stata `get_var_counts_over_chain, splitprobs`)
  and `var_selection_by_permute_cv` (block 2587, in all 13; 21 seconds in R).
