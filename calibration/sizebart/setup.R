# Shared by the studies of calibration/sizebart/: the data sets, one fit and its metrics. Data and definitions are those of
# calibration/num_chains/ (12 simulated problems, here the regression ones and a weak signal) and the 35 real data sets of OpenML-CTR23 (at most 3,000 rows).
args <- commandArgs(trailingOnly = TRUE); ROOT <- args[2]; DATA <- args[3]
source(file.path(ROOT, "calibration", "stationary_prior", "common.R")); load_study_definitions(ROOT)
dgps[["sim-p100"]] <- list(f = friedman, sd = 1, p = 100L)
dgps[["sim-weak"]] <- list(f = friedman, sd = 10)
SIMS <- list(friedman200 = c("sim-friedman", 200), friedman1000 = c("sim-friedman", 1000), friedman5000 = c("sim-friedman", 5000), correlated1000 = c("sim-correlated", 1000),
  p100 = c("sim-p100", 1000), step200 = c("sim-step", 200), step1000 = c("sim-step", 1000), linear200 = c("sim-linear", 200), linear1000 = c("sim-linear", 1000),
  sparse1000 = c("sim-sparse", 1000), weak1000 = c("sim-weak", 1000))
CHAINS <- 4L; BURN <- 250L; DRAWS <- 1000L   # the final model; a fold's model has one chain, as in bartMachineCV
get_data <- function(name, r) {
  if (name %in% names(SIMS)) { s <- SIMS[[name]]; return(simulate(s[1], as.integer(s[2]), 7100000L + 1000L * match(name, names(SIMS)) + r, 1000L)) }
  x <- readRDS(file.path(DATA, paste0(name, ".rds"))); set.seed(7400000L + r); te <- sample(length(x$y), round(length(x$y) / 5))
  list(X = x$X[-te, , drop = FALSE], y = x$y[-te], Xt = x$X[te, , drop = FALSE], yt = x$y[te], ft = NULL)
}
cpu <- function(t0) { t <- proc.time() - t0; t[["user.self"]] + t[["sys.self"]] }
metrics <- function(m, d) {
  f <- predict(m, d$Xt, verbose = FALSE); pi <- calc_prediction_intervals(m, d$Xt)
  o <- c(error = sqrt(mean((f - (if (is.null(d$ft)) d$yt else d$ft))^2)), rmse_y = sqrt(mean((f - d$yt)^2)), pi_cover = mean(d$yt >= pi[, 1] & d$yt <= pi[, 2]),
    pi_width = mean(pi[, 2] - pi[, 1]), pi_score = interval_score(pi[, 1], pi[, 2], d$yt))
  if (!is.null(d$ft)) { ci <- calc_credible_intervals(m, d$Xt)
    o <- c(o, ci_cover = mean(d$ft >= ci[, 1] & d$ft <= ci[, 2]), ci_width = mean(ci[, 2] - ci[, 1]), ci_score = interval_score(ci[, 1], ci[, 2], d$ft)) }
  o
}
fit <- function(X, y, num_trees, seed, chains = CHAINS, burn = BURN, draws = DRAWS, ...) bartMachine(X, y, num_trees = num_trees, num_chains = chains, num_burn_in = burn, num_samples = draws,
  seed = as.integer(seed), run_in_sample = FALSE, verbose = FALSE, ...)
