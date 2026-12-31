#!/usr/bin/env Rscript
# Chains with held-out predictions. One unit = one fit of 4 chains of 16,250 iterations (kind pool) or of a long reference (kind ref). For the simulated cells the seeds are those of ../auto_burn_in/study.R, so
# the chains are the saved ones (checked against them if their folder is given) and only the held-out predictions are new.
# Usage: chains.R <out dir> <repository root> sim <folder of the saved units> | chains.R <out dir> <repository root> real <folds> <chains> <reference chains> <reference iterations>
args <- commandArgs(trailingOnly = TRUE); ROOT <- args[2]
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
source(file.path(ROOT, "calibration", "stationary_prior", "common.R")); load_study_definitions(ROOT)
source(file.path(ROOT, "calibration", "auto_burn_in", "cells.R")); source(file.path(here, "stop_rules.R")); source(file.path(here, "problems.R"))
to_int <- function(x) { x <- round(x * 1000); storage.mode(x) <- "integer"; x }
unit <- function(u) {
  d <- problem(u$cell, u$set); reg <- !d$class; ref <- u$kind == "ref"; last <- if (ref) u$iter else 16250
  thin <- if (ref) as.integer(u$iter / 2 / 400) else THIN; per <- if (ref) (last - FIRST) %/% thin else ceiling((last - FIRST) / THIN)
  t0 <- proc.time()[["elapsed"]]
  m <- bartMachine(d$X, if (reg) d$y else factor(d$y, levels = 0:1), num_burn_in = FIRST, num_samples = 4L * as.integer(per), thin = thin, num_chains = 4L, seed = u$seed, sparse = d$sparse, verbose = FALSE, run_in_sample = FALSE)
  secs <- proc.time()[["elapsed"]] - t0; it <- FIRST + thin * seq_len(per)
  post <- function(X) { p <- bart_machine_get_posterior(m, X)$y_hat_posterior_samples; if (!reg && m$y_levels[1] != "1") p <- 1 - p; array(t(p), c(per, 4, nrow(p))) }
  latent <- function(p) if (reg) p else qnorm(pmin(pmax(p, 1e-9), 1 - 1e-9))
  f <- to_int(latent(post(d$X[d$monitor, , drop = FALSE])))
  r <- list(it = it, f = f, fit_secs = secs)
  if (!is.null(u$check)) { old <- readRDS(u$check); r$same_as_saved <- identical(old$f, f) && identical(old$it, it); if (r$same_as_saved) r$f <- NULL }   # not stored twice: analyze_chains.R reads it from the saved unit
  test <- post(d$Xt)
  if (ref) r$test_mean <- apply(test[it > last / 2, , ], 2:3, mean) else {
    cs <- apply(test, 2:3, cumsum); j <- findInterval(MARKS + 1e-6, it); r$marks <- MARKS; r$count <- j; r$sums <- array(0, c(length(j), 4, dim(test)[3])); r$sums[j > 0, , ] <- cs[j, , ]
    keep <- which((it <= 2250 & seq_along(it) %% 2 == 0) | seq_along(it) %% 5 == 0 | vapply(it, function(i) any(i > CHECKPOINTS & i <= CHECKPOINTS + 250), NA)); rows <- seq_len(min(60L, dim(test)[3]))
    r$draw_index <- keep; if (!is.null(d$ft)) r$draws <- to_int(test[keep, , rows])
  }
  path <- file.path(args[1], paste0(u$id, ".rds")); saveRDS(r, paste0(path, ".tmp")); file.rename(paste0(path, ".tmp"), path)
  data.frame(id = u$id, secs = secs, same = if (is.null(r$same_as_saved)) NA else r$same_as_saved)
}
units <- list(); add <- function(...) units[[length(units) + 1]] <<- list(...)
if (args[3] == "sim") { for (s in 1:4) for (b in 1:16) for (cn in names(CELLS)) { id <- sprintf("%s_%d_pool_%02d", cn, s, b); add(id = id, cell = cn, set = s, kind = "pool", seed = 1000000L * match(cn, names(CELLS)) + 10000L * s + b, check = file.path(args[4], paste0(id, ".rds"))) }
} else { v <- as.integer(args[4:7]); for (s in seq_len(v[1])) for (b in seq_len(max(v[2:3]) / 4)) for (cn in names(REAL)) { base <- 1000000L * (20L + match(cn, names(REAL))) + 10000L * s + b
  if (b <= v[3] / 4) add(id = sprintf("%s_%d_ref_%02d", cn, s, b), cell = cn, set = s, kind = "ref", seed = base + 2000L, iter = v[4])
  if (b <= v[2] / 4) add(id = sprintf("%s_%d_pool_%02d", cn, s, b), cell = cn, set = s, kind = "pool", seed = base) } }
if (Sys.getenv("ONLY") != "") units <- Filter(function(u) grepl(Sys.getenv("ONLY"), u$id), units)
WORKERS <- min(WORKERS, 6L); run_units(units, unit, args[1])
