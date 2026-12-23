#!/usr/bin/env Rscript
# Screening: every arm at the default burn-in (250) and at a long one, on simulated data with a known f. One unit = one data set with all its fits.
# Three fits per arm: "short" (burn-in 250) and "long" (burn-in LONG) keep the same number of draws of the same number of chains without thinning, so that only
# the burn-in differs. "long_spread" keeps as many draws from the same long chains, but every 40th sweep: against "long" it shows the averaging error, that is
# how much of the long chains' error comes from averaging 250 consecutive, correlated draws per chain rather than from the posterior itself.
# In two stages (README, "Screening rule"): replicates 1 to 5 with every arm, "long_spread" in the first 3 only; then replicates 6 to 10 with the arms that are left.
# Usage: screen.R <out dir> <repository root> [last replicate] [long burn-in = 20000] [arms: the second stage]
args <- commandArgs(trailingOnly = TRUE)
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
source(file.path(here, "common.R")); load_study_definitions(args[2])
REPS <- if (length(args) > 2) as.integer(args[3]) else 15L
LONG <- if (length(args) > 3) as.integer(args[4]) else 20000L
second <- length(args) > 4
arms <- if (second) strsplit(args[5], ",")[[1]] else names(ARMS)
reps <- if (second) 6:REPS else seq_len(min(REPS, 5L))
cells <- expand.grid(sim = c("sim-friedman", "sim-linear", "sim-step", "sim-sparse"), n = c(1000L, 200L), stringsAsFactors = FALSE)
cells$setting <- "regression"
cells <- rbind(cells, expand.grid(sim = c("sim-friedman", "sim-step"), n = c(1000L, 200L), setting = "classification", stringsAsFactors = FALSE))
units <- list()
# "long_spread" is a unit of its own, so that no unit takes longer than a turn with the compute slot; the first replicates that were run have it in their main file
has_spread <- function(id) { f <- file.path(args[1], paste0(id, ".csv")); file.exists(f) && "long_spread" %in% read.csv(f)$fit }
for (r in reps) for (n in c(1000L, 200L)) for (part in c("main", if (r <= 3) "spread")) for (i in which(cells$n == n)) {
  id <- paste(cells$sim[i], cells$setting[i], n, r, sep = "_")
  if (part == "spread") { if (has_spread(id)) next; id <- paste0(id, "_spread") }
  units[[length(units) + 1]] <- c(as.list(cells[i, ]), rep = r, part = part, id = id)
}
CHUNK_SECONDS <- min(CHUNK_SECONDS, 420)
unit <- function(u) {
  seed <- 7000000L + 10000L * match(u$sim, names(dgps)) + u$n + u$rep
  d <- simulate(u$sim, u$n, seed, 1000L, u$setting)
  reg <- u$setting == "regression"
  rows <- list()
  for (a in if (reg) arms else intersect(arms, CLASS_ARMS)) for (fit in if (u$part == "spread") "long_spread" else c("short", "long")) {
    b <- if (fit == "short") 250L else LONG
    v <- (if (reg) regression_metrics else classification_metrics)(d$X, d$y, d$Xt, d$yt, d$ft, a, b, seed, thin = if (fit == "long_spread") 40L else 1L)
    rows[[length(rows) + 1]] <- data.frame(sim = u$sim, setting = u$setting, n = u$n, rep = u$rep, arm = a, fit = fit, metric = names(v), value = unname(v))
  }
  do.call(rbind, rows)
}
run_units(units, unit, args[1])
