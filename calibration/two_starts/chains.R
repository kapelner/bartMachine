#!/usr/bin/env Rscript
# The chains: one unit = one fit of 4 independent chains; only what the analysis needs is kept (window means, not draws).
# Usage: chains.R <out dir> <repository root> <data dir of ../stationary_prior/fetch_data.R> <plan.csv: cell,set,start,chains,ref_iter (0: a pool chain of 16,250)>
args <- commandArgs(trailingOnly = TRUE); ROOT <- args[2]; DATA <- args[3]
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
source(file.path(ROOT, "calibration", "stationary_prior", "common.R")); load_study_definitions(ROOT); source(file.path(here, "cells.R"))
unit <- function(u) {
  d <- cell_data(u$cell, u$set); ref <- u$ref_iter > 0; last <- if (ref) u$ref_iter else 16250L
  thin <- if (ref) as.integer(last / 800) else THIN; per <- as.integer(if (ref) (last - FIRST) %/% thin else (last - FIRST) %/% THIN)
  t0 <- proc.time()[["elapsed"]]
  m <- do.call(bartMachine, c(list(d$X, if (d$class) factor(d$y, levels = 0:1) else d$y, num_burn_in = FIRST, num_samples = 4L * per, thin = thin, num_chains = 4L, seed = u$seed,
    verbose = FALSE, run_in_sample = FALSE), STARTS[[u$start]]))
  secs <- proc.time()[["elapsed"]] - t0; it <- FIRST + thin * seq_len(per)
  post <- function(X) { p <- bart_machine_get_posterior(m, X)$y_hat_posterior_samples
    if (d$class) { if (m$y_levels[1] != "1") p <- 1 - p; p <- qnorm(pmin(pmax(p, 1e-9), 1 - 1e-9)) }     # the latent scale
    array(t(p), c(per, 4, nrow(p))) }
  f <- post(d$X[d$rows, , drop = FALSE]); test <- post(d$Xt)
  avg <- function(a, i) apply(a[i, , , drop = FALSE], 2:3, mean)
  lv <- m$fit$num_leaves; ss <- if (!d$class) m$fit$sigsqs
  r <- list(secs = secs, n_iter = nrow(lv))
  if (ref) { k <- it > last / 2; q <- it > last / 2 & it <= last * 3 / 4
    j <- seq_len(nrow(lv)) > last / 2 + 1
    r <- c(r, list(f = avg(f, k), f2 = avg(f^2, k), f_early = avg(f, q), test = avg(test, k), leaves = colMeans(lv[j, ]), leaves2 = colMeans(lv[j, ]^2), sigsq = if (!d$class) colMeans(ss[j, ]), sigsq2 = if (!d$class) colMeans(ss[j, ]^2)))
  } else {
    win <- lapply(CHECKPOINTS, function(t) which(it > t / 2 & it <= t)); aft <- lapply(CHECKPOINTS, function(t) which(it > t & it <= t + 250))
    stack <- function(l, a) simplify2array(lapply(l, function(i) avg(a, i)))          # chain x row x checkpoint
    r$win <- stack(win, f); r$win2 <- stack(win, f^2); r$aft <- stack(aft, f)
    r$test <- lapply(c(`4` = 250, `8` = 125, `16` = 62.5), function(w) stack(lapply(CHECKPOINTS, function(t) which(it > t & it <= t + w)), test))   # the 1,000 / C draws of each chain after a stop
    if (!is.null(d$ft)) { a <- test[unlist(aft), , seq_len(N_DRAWS_TEST)]; a[] <- round(1000 * a); storage.mode(a) <- "integer"; r$draws <- a; r$draw_check <- rep(seq_along(aft), lengths(aft)); r$draw_pos <- it[unlist(aft)] - rep(CHECKPOINTS, lengths(aft)) }
    b <- 10L; nb <- (nrow(lv) - 1L) %/% b; blocks <- function(x) apply(x[1 + seq_len(nb * b), ], 2, function(v) colMeans(matrix(v, b)))    # row 1 is the state before iteration 1
    r$leaves <- blocks(lv); r$leaves2 <- blocks(lv^2); if (!d$class) { r$sigsq <- blocks(ss); r$sigsq2 <- blocks(ss^2) }
  }
  path <- file.path(args[1], paste0(u$id, ".rds")); saveRDS(r, paste0(path, ".tmp")); file.rename(paste0(path, ".tmp"), path)
  data.frame(id = u$id, secs = secs, total = proc.time()[["elapsed"]] - t0)
}
plan <- read.csv(args[4]); units <- list()
for (i in seq_len(nrow(plan))) { p <- plan[i, ]; for (b in seq_len(p$chains / 4)) { ref <- p$ref_iter > 0
  units[[length(units) + 1]] <- list(id = sprintf("%s_%d_%s%s_%02d", p$cell, p$set, if (ref) "ref-" else "", p$start, b), cell = p$cell, set = p$set, start = p$start, ref_iter = as.integer(p$ref_iter), b = b,
    seed = 300000000L + 1000000L * match(p$cell, names(CELLS)) + 10000L * p$set + 1000L * match(p$start, names(STARTS)) + 500L * ref + b) } }
WORKERS <- min(WORKERS, 6L); run_units(units, unit, args[1])
