# The trees drawn to files in every language, a section on it in the vignette, and the parity check on GitHub

## NEWS: Other
* The packages for the other 13 languages draw the trees of a model to PNG files too, as `bartMachine(print_tree_illustrations = TRUE)` does: one file per posterior sample, with R's file names,
  nodes, rules and values. Off by default; a package in a browser (JavaScript) has no files and refuses it. The vignette has a section on it, "Drawing the Trees".

## FINISHED: The other languages: what R does that they don't yet
- [x] **The trees drawn to files**: `bartMachine(print_tree_illustrations = TRUE)` in the 13 languages, by one drawing in shared C++ (`bart::plot::tree_layout()`, `tree_illustration()`,
      `print_tree_illustrations()` in `bindings/cpp/bart_plot.cpp`) and four functions of the C interface (`bart_print_tree_illustrations()`, `bart_tree_illustration()`, `bart_tree_layout_json()`,
      `bart_tree_illustrations_message()`). As R: a file per posterior sample in the working directory (`BART_sample_00001.png`, ...), of `bartMachine()` with any response but one of three or more
      classes, the additions to the sampler included, and of the model that `bartMachineCV()` builds; multiclass models and those built on the fits refuse it, before anything is built. R keeps its
      own drawing. The files are compressed (R writes one per sample, and so do these): about the size of R's. Evidence: `bindings/reference/illustrations/` (what R draws of 14 models, 31 pictures, models of log(y) among them, whose leaves are on that scale:
      stumps, trees of depth 5, 200 trees in the widest picture, labels in scientific notation, every kind with additions) and `cpp_tests/test_illustrations.py`: every place, label and picture size with `==`,
      the names, that each file decodes and has its lines and values where the layout says; the same drawing in `plot_gallery` under the address and undefined-behaviour sanitizers; a test in each
      package: names and sizes of R's files, the message, the same bytes of the model with it on and off, nothing written by default, the refusals.
- [x] **The parity check on GitHub**: `.github/workflows/parity.yml` runs `scripts/check_parity.py` (a second, no toolchain) when a language's folder, `bindings/`, `ROADMAP.md`, `changes/` or
      R's NAMESPACE changes. A workflow of its own and not a step of `cpp-checks.yaml`, so that a change to one language does not start the engine matrix, the sanitizers and the fuzzing.

## ROADMAP
- Tick, or leave out when `changes/lang-parity.md` is merged: "The trees drawn to files" and "The parity check on GitHub".
- To do once after the merge: `bartMachine/vignettes/bartMachine.Rnw` has a new section and a new figure (`tree_illustrations_5.png`), so run `Rscript scripts/vignette/build_web_vignette.R` (the
  prebuilt PDF and HTML, `scripts/vignette/prebuilt.sha256`, the article in `docs/`); renew `bindings/vignette/r_outputs.txt`, whose blocks are numbered by the lines of the `.Rnw`: those after
  "Partial Dependence" move down by the length of the new section, and so do the numbers that `vignette.src.md` checks against (`check(1733, ...)`, `<!-- R: 1733 -->`); and put
  `changes/tree-illustrations-vignette.src.md` into `bindings/vignette/vignette.src.md` (its first lines say where, and which names `vignette_names.json` needs), then assemble the vignettes.
