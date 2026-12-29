#!/usr/bin/env Rscript
# The chains of the study. One unit = one fit of 4 independent chains; its file holds what every rule and window needs, so analyze.R makes no fit.
# Usage: study.R <out dir> <repository root> <data sets per cell> <chains per data set> <reference chains> <reference iterations> [cells, comma-separated]
args <- commandArgs(trailingOnly = TRUE)
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
# The data-generating code and the resumable runner of the stationary_prior study (run_copy.sh runs this from a copy, so its place is given by the root)
source(file.path(args[2], "calibration", "stationary_prior", "common.R")); load_study_definitions(args[2])
source(file.path(here, "rules.R")); source(file.path(here, "cells.R"))
SETS <- as.integer(args[3]); POOL <- as.integer(args[4]); REF_CHAINS <- as.integer(args[5]); REF_ITER <- as.integer(args[6])
cells <- if (length(args) > 6) CELLS[strsplit(args[7], ",")[[1]]] else CELLS
to_int <- function(x) { x <- round(x * 1000); storage.mode(x) <- "integer"; x }   # three decimals: small files

fit <- function(u, d, burn, per_chain, thin, seed) {
  reg <- u$cell$setting == "regression"
  bartMachine(d$X, if (reg) d$y else factor(d$y, levels = 0:1), num_burn_in = burn, num_samples = 4L * per_chain, thin = thin, num_chains = 4L, seed = seed,
    sparse = u$cell$sparse, verbose = FALSE, run_in_sample = FALSE)
}
# draws x rows x chains; the latent (probit) scale for a classification
posterior <- function(m, X, reg) {
  p <- bart_machine_get_posterior(m, X)$y_hat_posterior_samples
  if (!reg) { if (m$y_levels[1] != "1") p <- 1 - p; p <- qnorm(pmin(pmax(p, 1e-9), 1 - 1e-9)) }
  array(t(p), c(ncol(p) / 4, 4, nrow(p)))
}
unit <- function(u) {
  d <- cell_data(u$cell, u$set); reg <- u$cell$setting == "regression"
  t0 <- proc.time()[["elapsed"]]
  if (u$kind == "default") {      # today's default as users run it, to check that checkpoint 250 of the pool stands for it
    m <- fit(u, d, 250L, 250L, 1L, u$seed)
    r <- list(test = to_int(posterior(m, d$Xt, reg)))
  } else if (u$kind == "pool") {
    per <- as.integer(ceiling((max(CHECKPOINTS) + 250 - FIRST) / THIN))
    m <- fit(u, d, FIRST, per, THIN, u$seed)
    it <- FIRST + THIN * seq_len(per)
    secs <- proc.time()[["elapsed"]] - t0
    f <- posterior(m, d$X[d$monitor, ], reg)
    seg <- lapply(CHECKPOINTS, function(t) which(it > t & it <= t + 250))
    test <- posterior(m, d$Xt, reg)
    r <- list(it = it, f = to_int(f), sigsq = if (reg) matrix(m$fit$kept_sigsqs, ncol = 4), test = to_int(test[unlist(seg), , ]), test_it = it[unlist(seg)],
      checkpoint = rep(CHECKPOINTS, lengths(seg)), fit_secs = secs, model_MB = as.numeric(object.size(m)) / 1e6)
  } else {                         # reference: the second half of long chains, 400 draws of each
    thin <- as.integer(REF_ITER / 2 / 400)
    m <- fit(u, d, FIRST, as.integer((REF_ITER - FIRST) %/% thin), thin, u$seed)
    f <- posterior(m, d$X[d$monitor, ], reg); keep <- FIRST + thin * seq_len(dim(f)[1])
    r <- list(it = keep, f = to_int(f), sigsq = if (reg) matrix(m$fit$kept_sigsqs, ncol = 4), test = to_int(posterior(m, d$Xt, reg)[keep > REF_ITER / 2, , ]))
  }
  r$secs <- proc.time()[["elapsed"]] - t0
  tmp <- file.path(args[1], paste0(u$id, ".tmp")); saveRDS(r, tmp); file.rename(tmp, file.path(args[1], paste0(u$id, ".rds")))
  data.frame(id = u$id, secs = r$secs)
}
units <- list()
add <- function(...) units[[length(units) + 1]] <<- list(...)
# in blocks that are complete studies by themselves, so that a run cut short loses replicates and not cells
for (s in seq_len(SETS)) for (b in seq_len(max(POOL, REF_CHAINS) / 4)) for (cn in names(cells)) {
  base <- 1000000L * match(cn, names(CELLS)) + 10000L * s + b
  if (b <= REF_CHAINS / 4) add(id = sprintf("%s_%d_ref_%02d", cn, s, b), cell = cells[[cn]], set = s, kind = "ref", seed = base + 2000L)
  if (b <= POOL / 4) add(id = sprintf("%s_%d_pool_%02d", cn, s, b), cell = cells[[cn]], set = s, kind = "pool", seed = base)
  if (b <= 6) add(id = sprintf("%s_%d_default_%02d", cn, s, b), cell = cells[[cn]], set = s, kind = "default", seed = base + 4000L)
}
if (WORKERS > 1) WORKERS <- min(WORKERS, as.integer(Sys.getenv("MAX_WORKERS", "6")))
run_units(units, unit, args[1])
