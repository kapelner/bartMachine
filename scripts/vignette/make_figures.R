#!/usr/bin/env Rscript
# Regenerates the figures of the vignette (bartMachine/vignettes/*.png).
#
# The code of each figure is in the vignette itself, in comment lines that start with "%R> " just above the figure.
# This script extracts those lines and runs them; to change a figure, edit its comment and run this again.
#
#   Rscript scripts/vignette/make_figures.R                      # all figures
#   Rscript scripts/vignette/make_figures.R pdp_stroke_5 ...     # only these
#
# Consecutive "%R> " lines are a block. A block without fig() is setup and always runs; a block with fig() runs if one of
# its figures was asked for. Needs bartMachine installed, bartMan and bartXViz for the figures that use them, and
# python3 with Pillow, as each figure is saved with 256 colours (quantize_png.py).

root <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])), "..", ".."))
setwd(root)
vignette_dir <- file.path(root, "bartMachine", "vignettes")
wanted <- commandArgs(trailingOnly = TRUE)

lines <- readLines(file.path(vignette_dir, "bartMachine.Rnw"))
is_code <- grepl("^%R> ?", lines)
runs <- rle(is_code)
block_id <- rep(seq_along(runs$lengths), runs$lengths)
blocks <- split(sub("^%R> ?", "", lines[is_code]), block_id[is_code])
figure_names <- lapply(blocks, function(b) {
  hits <- regmatches(b, regexpr("fig\\(\"[^\"]+\"", b))
  sub("^fig\\(\"", "", sub("\"$", "", hits))
})
unknown <- setdiff(wanted, unlist(figure_names))
if (length(unknown) > 0) stop("no such figure in the vignette: ", paste(unknown, collapse = ", "))

# The seed is reset before each figure, so a figure does not depend on which others are made.
# (The figures of rmse_by_num_trees(), investigate_var_importance(), interaction_investigator(), prediction intervals and
# the covariate tests of factors and classification models still vary a little: those functions ignore the seeds.)
fig <- function(name, expr, width = 7, height = 5, res = 150) {
  if (length(wanted) > 0 && !(name %in% wanted)) return(invisible(NULL))
  message("== ", name)
  path <- file.path(vignette_dir, paste0(name, ".png"))
  unlink(path)
  grDevices::png(path, width = width, height = height, units = "in",
    res = res, type = "cairo")
  device <- grDevices::dev.cur()
  on.exit(if (device %in% grDevices::dev.list()) grDevices::dev.off(device))
  set.seed(1)
  value <- withVisible(expr)
  if (value$visible && ggplot2::is_ggplot(value$value)) print(value$value)
  grDevices::dev.off(device)
  if (!file.exists(path)) stop("the code of ", name, " drew nothing")
  # 256 colours: looks the same and halves the size of the figure, which is in the package tarball three times
  if (system2("python3", c(shQuote(file.path(root, "scripts", "vignette", "quantize_png.py")), shQuote(path))) != 0) {
    stop("could not quantize ", name, " (quantize_png.py needs python3 with Pillow)")
  }
  invisible(value$value)
}

source(file.path(root, "scripts", "vignette", "patch_bartman.R"))
env <- new.env(parent = globalenv())
env$fig <- fig
for (i in seq_along(blocks)) {
  if (length(wanted) > 0 && length(figure_names[[i]]) > 0 && !any(figure_names[[i]] %in% wanted)) next
  eval(parse(text = blocks[[i]]), envir = env)
}
