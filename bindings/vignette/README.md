# The vignette in every language

R's vignette (`R/vignettes/bartMachine.Rnw`, the article of Kapelner and Bleich 2016 brought up to date) has a counterpart in every
other language: the same sections, data, settings and seeds, with that language's code, outputs and figures. The engine gives the same bits in
every language, so every number in another language's vignette equals the number in R's; each vignette's build checks that.

| File | What it is |
|---|---|
| `theory.md` | the sections that do not depend on the language: the overview of BART (model, priors, posterior, classification) and the appendix on the Metropolis-Hastings steps, as Markdown with `$...$` math. Made by `make_theory.py` from the `.Rnw`; every vignette includes it (copied by a script, never by hand) |
| `calibration.md`, `references.md` | the section on calibration and other packages, and the list of references, the same for every language. Made from the `.Rnw` by `make_calibration.py` (needs pandoc; run it again when that section or a citation of R's vignette changes, and never edit the two by hand). The line `<!-- include calibration.md -->` of `vignette.src.md` puts a file in its place: `vignette_source.py assemble` copies its lines there |
| `vignette.src.md`, `vignette_names.json` | the one source of the vignettes of every language but R (Go, Rust, Java, C#, PHP, Erlang, Ruby, JavaScript, Swift, Python, MATLAB, Stata): the prose once, `{{go rust: ...}}` spans and `<!-- only ... -->` regions where a language differs, `{{name}}` for API names (their spelling per language in `vignette_names.json`), and every language's code blocks. `scripts/vignette/vignette_source.py assemble` writes each language's vignette from it (they say so in a comment; never edit them; for Ruby, JavaScript, Python, MATLAB and Stata it writes the `vignette.src.md` their builders read; for Ruby, JavaScript, Swift and Stata, whose documentation tools show no formulas, inline math becomes Unicode text); `add LANG` brings a new language in; `check` fails if one was edited by hand (CI runs it). Then run the language's own runner, which writes the outputs and checks the numbers against R's |
| `burn-in.src.md` | the one source of the page "Can bartMachine tell when its burn-in is over?", for all 14 languages. `scripts/vignette/burn_in_page.py assemble` puts the example in every language into it, taken from the block of each vignette that reads `data/burn_in.csv` (R's draws the data), and writes `R/vignettes/burn-in.Rmd`, which is never edited. From that come [the page of the website](https://kapelner.github.io/bartMachine/articles/burn-in.html), one address for all languages, and `vignette("burn-in")` of R's package. `burn_in_page.py check` fails if it is stale (`vignette_source.py check` and `scripts/dev/run checks` run it) |
| `data/` | the data sets of R's vignette as CSV, made by `export_data.R`: `automobile` (UCI, CC BY 4.0) and the simulated data, drawn with R's random numbers as the vignette draws them, with 17 significant digits |
| `r_outputs.txt` | what every code block of R's vignette prints, run with the engine of this tree (`scripts/vignette/run_examples.R`): the numbers the other vignettes must give. The vignettes name R's blocks by their lines in the `.Rnw`, as this file does: after an edit of the `.Rnw`, `scripts/vignette/r_lines.py` moves every reference and checks that each still names the same code |

The page on the burn-in names no language as the normal one. After a change of its example, in `vignette.src.md`, Julia's page or the `.Rnw`, run `burn_in_page.py assemble` and
`build_web_vignette.R`.

**A new section, example or statement of one vignette goes into all of them, R's included, in the same change**: none is the first. R's goes into the
`.Rnw`, the one of Python, Go and the other ten into `vignette.src.md`, and Julia's into `julia/docs/src/vignette.md`. Julia's page is a file of its own, as
Documenter runs its blocks; what it shares word for word with the others stands between `<!-- part NAME -->` and `<!-- end part -->` in
`vignette.src.md`, and `assemble` writes it between `<!-- shared: NAME ... -->` and `<!-- end of shared -->` of Julia's page.

## Pima.te, downloaded

The classification part uses `Pima.te` of the R package MASS, which is under the GPL, so it is not copied into this repository (MIT). Each vignette
downloads it when it runs, from the Rdatasets collection, which has it as CSV:

- URL: <https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv>
- SHA-256: `b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032` (333 lines; checked on 2026-12-18 to equal MASS 7.3-66's `Pima.te`
  bit for bit, column by column)
- Drop its first column, `rownames`; `type` is the response, with the levels `No` and `Yes`.

Save it as `bindings/vignette/data/downloaded/Pima.te.csv` (git-ignored) and download it only if it is not there. Check the SHA-256 every time;
if it differs, stop with a message that names the URL and both hashes (the vignette's numbers are R's only for these exact data).

## lung, downloaded

The section on survival uses `lung` of the R package survival, which is under the LGPL, so it is not copied either. Rdatasets has it under its
other name in survival, `cancer`:

- URL: <https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv>
- SHA-256: `4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6` (229 lines; checked on 2026-12-18 to equal survival 3.8-12's `lung`
  bit for bit, column by column)
- Drop its first column, `rownames`. As R's vignette: keep the rows with none of `time`, `status`, `age`, `sex`, `ph.ecog` missing (`na.omit()` of those
  five columns), and the event is `status == 2`.

Save it as `bindings/vignette/data/downloaded/lung.csv`, with the same rules as `Pima.te.csv`.

## What each vignette has

In the order of R's vignette, with its section titles:

1. Introduction: what bartMachine is, in this language; the packages of all languages; installing; a note that this is the counterpart of R's article; what has
   changed since the original publication.
2. Overview of BART: `theory.md`, its first part.
3. How bartMachine works: speed, missing data and the selection rules; the parameters that matter for speed and threads in this language (R's "Speed Improvements and Parallelization" and "Computing Parameters").
4. The features for regression, on `automobile` and the simulated data: model building (and its out-of-sample error by cross-validation), assumption
   checking (the three checks; `data/independence_groups.csv`, `data/independence_order.csv` and `data/independence_coordinates.csv` for independence), multiple chains and convergence diagnostics, the burn-in compared by cross-validation (`data/burn_in.csv`), credible and prediction intervals, checking the predictions (calibration and posterior predictive checks on
   `data/counts.csv`, regions of systematic error on `data/error_regions.csv`, extrapolation), variable importance, variable effects (the
   permutation tests), partial dependence, drawing the trees, missing data, variable selection, informed priors on covariates (with the sparse prior), interaction
   detection, interaction constraints, split values from a grid; building in the background; the extensions of the model (a linear part and random
   intercepts on `data/random_intercepts*.csv`, censored responses on `data/censored.csv`, heteroskedastic BART on `data/heteroskedastic.csv`, a transformed
   response on `data/skewed_*.csv`, quantiles and errors of any shape on `data/growing_noise_*.csv`, counts on `data/visits.csv`), averaging several models;
   saving a model, models of old versions, reproducibility.
5. The features for classification, on `Pima.te`, with the calibration of its probabilities; more than two classes on `data/iris_*.csv`; ordinal responses on
   `data/ordinal.csv`.
6. Models built on the fits (R's Section "Models Built on the Fits"): causal effects (`data/causal.csv`; the tidy summary as this language shows a
   table), survival times (`lung`, downloaded; the curves, median survival, RMST to 365 and the hazard ratio of sex 2 to sex 1), Bayesian causal forests (`data/bcf.csv`), competing risks
   (`data/competing_risks.csv`), recurrent events (`data/recurrent.csv` with the event times of `data/recurrent_events.csv`), responses with many
   zeros (`data/hurdle.csv`), and prior weights, constraints and missing values (`data/wrapper_options.csv`, whose empty fields are missing values;
   R's constraint `list(c("x1", "x2", "propensity_score"), "treatment")` names the added columns, which the bindings number after the covariates).
7. Calibration and other packages: `calibration.md`.
8. Interoperability: the model file between languages (the four predictions from `x_new.csv`), what other software can use of a model, AI assistants.
9. Discussion, future work, replication, acknowledgments, references (`references.md`).
10. Appendix: `theory.md`, its second part.

Left out is only what needs R itself: how R's package is installed, and the examples with the R packages bartMan and bartXViz. Each vignette says so. Where a
package has no counterpart of a function of R's (`bindings/parity.csv`), its vignette says so in a sentence.

## Rules

- **The same numbers as R.** Every model uses the settings of R's vignette, which runs `set_bart_machine_num_cores(4)`: so `num_chains = 4` wherever R
  leaves it to the number of cores, and the seeds R gives. The number of threads does not change results; use what the machine allows. The build of a
  vignette runs its code and compares every number it prints with the same number in `r_outputs.txt` (to the digits R prints), and the names (the variables that
  a rule selects, the classes) and `TRUE` of a block that prints no number. A difference is a bug to
  find, in the vignette's code or in the binding, not a number to change in the text.
- **R's random numbers are not available elsewhere**, so data that R draws come from `data/`. Where R's vignette draws random numbers in a function
  without a seed (so its numbers cannot be reproduced), say so in the text and show this language's numbers.
- **The text** follows R's, adapted to the language: its names, its data structures, its way of showing results. Its outputs and figures are real.
- **Figures** are drawn with the language's own graphics (Python, MATLAB, Julia, Stata) or are the package's figures saved as PNG files.
- **Math:** where the documentation tool renders `$...$` (Sphinx with MyST, Documenter, MATLAB's live scripts, ex_doc with KaTeX), include it there;
  where it does not (DocC, rustdoc, Javadoc, Go's documentation, YARD, phpDocumentor), keep the theory in a Markdown file beside the vignette, which GitHub
  renders, and link to it.
- A feature that the binding lacks and that is more than a few lines of the language's own code is left out with a sentence saying so, and reported.
