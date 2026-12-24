#!/usr/bin/env Rscript
# Confirmation: today's default and the chosen candidates at the default burn-in (250) and at a long one, on the data of the calibration study's
# main components: the 8 simulations (regression, balanced and 7% positives; n = 250 and 1,000), the repository's real data (bench-small, -large,
# -highdim, -missing, -letters), OpenML-CTR23 and PMLB (from fetch_data.R). The other components are run by study_driver.R.
# One unit = one arm at one burn-in on one replicate or fold: all arms see the same data and seeds, and short units end within a chunk. Real data: the study's 10 folds (set.seed(700000 / 800000)), of which the
# first FOLDS are run. Simulations: seeds from 8,000,000 on, used nowhere else.
# Usage: confirm.R <out dir> <repository root> <data dir of fetch_data.R> <group> <arms> <reps or folds> <long burn-in>
#   group: sim | small (n <= 1700 repository data) | large (r_compactiv, r_pole) | highdim | missing | letters | ctr23 | pmlb
args <- commandArgs(trailingOnly = TRUE)
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
source(file.path(here, "common.R")); load_study_definitions(args[2])
root <- args[2]; data_dir <- args[3]; group <- args[4]; arms <- strsplit(strsplit(args[5], "/")[[1]], ","); REPS <- as.integer(args[6]); LONG <- as.integer(args[7])
datasets_dir <- file.path(root, "datasets")
source(file.path(datasets_dir, "download_data.R"))

read_classification <- function(name) {
  d <- read.csv(file.path(datasets_dir, paste0(name, ".csv")), header = FALSE)
  list(X = d[, -ncol(d), drop = FALSE], y = as.integer(factor(d[[ncol(d)]])) - 1L)
}
real <- list()  # name -> list(X, y, class, missing)
add <- function(name, d, class = FALSE, missing = FALSE) real[[name]] <<- list(X = d$X, y = d$y, class = class, missing = missing)
if (group == "small") {
  for (nm in c("r_boston", "r_concretedata", "r_ozone", "r_wine_red", "r_cpu", "r_baseballsalary", "r_triazine", "r_ankara")) add(nm, read_regression(nm))
  for (nm in c("c_breastcancer", "c_ionosphere")) add(nm, read_classification(nm), class = TRUE)
} else if (group == "large") { for (nm in c("r_compactiv", "r_pole")) add(nm, read_regression(nm))
} else if (group == "highdim") { for (nm in c("r_friedman_hd", "r_treemodel_high_p")) add(nm, read_regression(nm))
} else if (group == "missing") {
  for (nm in names(MISSING_SYNTHETIC)) { s <- MISSING_SYNTHETIC[[nm]]; d <- read_regression(s$data); d$X <- add_missingness(d$X, d$y, s$vars, s$mechanism, s$seed); add(nm, d, missing = TRUE) }
  for (nm in c("r_airquality", "r_pbc", "r_imports85")) add(nm, read_real_missing(nm), missing = TRUE)
  d <- read_real_missing("c_pima_tr2"); d$y <- as.integer(d$y) - 1L; add("c_pima_tr2", d, class = TRUE, missing = TRUE)
} else if (group == "letters") {
  d <- read.csv(file.path(datasets_dir, "c_letterrecognition.csv"), header = FALSE)
  set.seed(930000L); d <- d[sample.int(nrow(d), 2000L), ]
  for (l in c(0L, 4L, 12L, 25L)) add(paste0("c_letter_", LETTERS[l + 1], "_vs_rest"), list(X = d[, -ncol(d)], y = as.integer(d[[ncol(d)]] == l)), class = TRUE)
} else if (group %in% c("ctr23", "pmlb")) {
  for (f in list.files(data_dir, paste0("^", group, "_.*[.]rds$"), full.names = TRUE)) { d <- readRDS(f); add(d$name, d, class = group == "pmlb") }
}

# "<regression arms>/<classification arms>", or one list for both. nu and q belong to sigma^2, which a probit model does not have: for classification such an arm is the arm without them, and is run and stored as that
arms_of <- function(class) if (class) intersect(unique(sub("^nu10$", "base", sub("_nu10$", "", arms[[length(arms)]]))), CLASS_ARMS) else arms[[1]]
units <- list()
if (group == "sim") {
  cells <- expand.grid(sim = names(dgps), n = c(1000L, 250L), setting = c("regression", "classification", "classification-imbalanced"), stringsAsFactors = FALSE)
  for (r in seq_len(REPS)) for (i in seq_len(nrow(cells)))
    units[[length(units) + 1]] <- c(as.list(cells[i, ]), rep = r, id = paste(cells$sim[i], cells$setting[i], cells$n[i], r, sep = "_"))
  # replicates in blocks of 5, so that an interrupted run has complete replicates
  units <- units[order(vapply(units, function(u) (u$rep - 1) %/% 5, 1), -vapply(units, function(u) u$n, 1L))]
} else {
  for (k in seq_len(REPS)) for (nm in names(real))
    units[[length(units) + 1]] <- list(name = nm, fold = k, n = length(real[[nm]]$y), id = paste(nm, k, sep = "_"))
  units <- units[order(vapply(units, `[[`, 1L, "fold"), -vapply(units, function(u) u$n, 1L))]
}

long_format <- function(v, ...) data.frame(..., metric = names(v), value = unname(v))
one_arm <- function(u) {
  if (group == "sim") {
    seed <- 8000000L + 10000L * match(u$sim, names(dgps)) + u$n + u$rep
    d <- simulate(u$sim, u$n, seed, 1000L, u$setting)
    f <- if (u$setting == "regression") regression_metrics else classification_metrics
    return(do.call(rbind, lapply(u$burn_in, function(b)
      long_format(f(d$X, d$y, d$Xt, d$yt, d$ft, u$arm, b, seed), component = u$sim, setting = u$setting, n = u$n, rep = u$rep, arm = u$arm, burn_in = b))))
  }
  d <- real[[u$name]]
  base_seed <- if (d$class) 800000L else 700000L
  set.seed(base_seed); fold <- sample(rep_len(1:10, length(d$y)))
  tr <- fold != u$fold
  Xa <- d$X[tr, , drop = FALSE]; Xb <- d$X[!tr, , drop = FALSE]
  if (d$missing) { mm <- missing_design(d$X); im <- impute_means(mm[tr, , drop = FALSE], mm[!tr, , drop = FALSE]); Xa <- im$train; Xb <- im$new }
  f <- if (d$class) classification_metrics else regression_metrics
  do.call(rbind, lapply(u$burn_in, function(b) long_format(f(Xa, d$y[tr], Xb, d$y[!tr], NULL, u$arm, b, base_seed + u$fold),
    component = paste0("bench-", group), setting = u$name, n = length(d$y), rep = u$fold, arm = u$arm, burn_in = b)))
}
is_class <- function(u) if (group == "sim") u$setting != "regression" else real[[u$name]]$class
units <- do.call(c, lapply(units, function(u) do.call(c, lapply(arms_of(is_class(u)), function(a) lapply(unique(c(LONG, 250L)), function(b) {
  v <- u; v$arm <- a; v$burn_in <- b; v$id <- paste(u$id, a, b, sep = "_"); v })))))
run_units(units, one_arm, file.path(args[1], group))
