# The arms, the data and the metrics, shared by study.R and timing.R. All settled before any result but the first look told in README.md.
suppressPackageStartupMessages({ library(parallel); library(bartMachine) })
HERE <- "calibration/warm_start_predictors"; SETS <- read.csv(file.path(HERE, "datasets.csv"))
# sweeps, per, m, weighted, the first sweeps that score all predictors
ARMS <- list(none = list(0L, "", "", "", ""), full5 = list(5L, "", "", "", ""), again5 = list(5L, "", "", "", ""), full2 = list(2L, "", "", "", ""),
  node_third = list(5L, "node", "third", "0", "0"), node_third_w = list(5L, "node", "third", "1", "0"), node_sqrt = list(5L, "node", "sqrt", "0", "0"), node_sqrt_w = list(5L, "node", "sqrt", "1", "0"),
  tree_third = list(5L, "tree", "third", "0", "0"), tree_third_w = list(5L, "tree", "third", "1", "0"), tree_sqrt = list(5L, "tree", "sqrt", "0", "0"), tree_sqrt_w = list(5L, "tree", "sqrt", "1", "0"),
  node_sqrt_w1 = list(5L, "node", "sqrt", "1", "1"), tree_sqrt_w1 = list(5L, "tree", "sqrt", "1", "1"))
CANDIDATES <- setdiff(names(ARMS), c("none", "full5", "again5", "full2"))
use_arm <- function(a) { a <- ARMS[[a]]; Sys.setenv(BARTMACHINE_WARM_PER = a[[2]], BARTMACHINE_WARM_M = a[[3]], BARTMACHINE_WARM_WEIGHTED = a[[4]], BARTMACHINE_WARM_ALL_UNTIL = a[[5]]); a[[1]] }
# Simulated: sim_<signal>_<type>_<p> with 1,000 records, or _n5000. sparse: Friedman's function of 5 of p independent uniform predictors. additive: all p independent predictors, linear with normal coefficients.
# factors: every predictor is one of 10 standard normal factors plus as much noise, and f is Friedman's function of 5 of the factors (as uniforms), so that all predictors tell something and none all.
sims <- function(ps) c(outer(outer(c("sim_sparse", "sim_additive", "sim_factors"), c("reg", "bin"), paste, sep = "_"), ps, paste, sep = "_"))
friedman <- function(u) 10 * sin(pi * u[, 1] * u[, 2]) + 20 * (u[, 3] - 0.5)^2 + 10 * u[, 4] + 5 * u[, 5]
simulate_data <- function(name, rep) {
  z <- strsplit(name, "_")[[1]]; p <- as.integer(z[4]); n <- if (length(z) > 4) 5000L else 1000L; N <- n + 1000L
  set.seed(700000L + sum(utf8ToInt(name) * seq_len(nchar(name))) %% 90000L * 100L + rep)
  if (z[2] == "factors") { l <- matrix(rnorm(N * 10), N); X <- (l[, (seq_len(p) - 1) %% 10 + 1, drop = FALSE] + matrix(rnorm(N * p), N)) / sqrt(2); f <- friedman(pnorm(l)) / 5 }
  else { X <- matrix(runif(N * p), N); f <- if (z[2] == "sparse") friedman(X) / 5 else { b <- rnorm(p); drop((X - 0.5) %*% b) / sqrt(sum(b^2) / 12) } }
  i <- seq_len(n); d <- list(X = X[i, , drop = FALSE], Xt = X[-i, , drop = FALSE], type = z[3])              # the standard deviation of f is about 1, that of the noise 0.4
  if (d$type == "reg") { y <- f + rnorm(N, 0, 0.4); truth <- f } else { truth <- pnorm(1.5 * (f - (if (z[2] == "additive") 0 else 14.4 / 5))); y <- as.numeric(runif(N) < truth) }
  c(d, list(y = y[i], yt = y[-i], truth = truth[-i]))
}
get_data <- function(name, rep) {
  if (startsWith(name, "sim_")) return(simulate_data(name, rep))
  d <- readRDS(file.path(DATA, paste0(name, ".rds"))); set.seed(810000L + rep); te <- sample(length(d$y), round(length(d$y) / 4))
  list(X = d$x[-te, , drop = FALSE], y = d$y[-te], Xt = d$x[te, , drop = FALSE], yt = d$y[te], truth = NULL, type = d$type)
}
as_frame <- function(x) { x <- as.data.frame(x); names(x) <- paste0("x", seq_along(x)); x }
fit <- function(d, warm, seed, chains, burn, draws) bartMachine(as_frame(d$X), if (d$type == "bin") factor(d$y, levels = 0:1) else d$y, num_chains = chains, num_burn_in = burn, num_samples = draws, seed = seed, num_warm_start = warm, run_in_sample = FALSE, verbose = FALSE)
metrics <- function(m, d) {
  T <- as_frame(d$Xt); first <- d$type == "bin" && m$y_levels[1] == "1"; ci <- calc_credible_intervals(m, T)
  if (d$type == "bin") { p <- predict(m, T, type = "prob", verbose = FALSE); if (!first) { p <- 1 - p; ci <- 1 - ci[, 2:1] }; q <- pmin(pmax(p, 1e-6), 1 - 1e-6)
    o <- c(error = sqrt(mean((p - (if (is.null(d$truth)) d$yt else d$truth))^2)), brier = mean((p - d$yt)^2), log_loss = -mean(d$yt * log(q) + (1 - d$yt) * log(1 - q)))
  } else { f <- predict(m, T, verbose = FALSE); pi <- calc_prediction_intervals(m, T)
    o <- c(error = sqrt(mean((f - (if (is.null(d$truth)) d$yt else d$truth))^2)), cover_y = mean(d$yt >= pi[, 1] & d$yt <= pi[, 2]), width_y = mean(pi[, 2] - pi[, 1])) }
  if (!is.null(d$truth)) o <- c(o, cover_f = mean(d$truth >= ci[, 1] & d$truth <= ci[, 2]))
  r <- bart_machine_convergence_diagnostics(m, verbose = FALSE)$diagnostics; f <- !is.na(r$row)
  c(o, rhat_f = median(r$rhat[f]), rhat_f_max = max(r$rhat[f]), rhat_rest = max(r$rhat[!f]))
}
units_of <- function(stage, reps) { real <- SETS$data[SETS$part %in% c(stage, "both")]; sim <- c(sims(if (stage == "screen") c(10, 100, 1000) else c(10, 30, 100, 300, 1000)), if (stage == "confirm") c("sim_sparse_reg_300_n5000", "sim_factors_reg_300_n5000"))
  expand.grid(data = c(real, sim), rep = (if (stage == "screen") 0L else 100L) + seq_len(reps), stringsAsFactors = FALSE) }
