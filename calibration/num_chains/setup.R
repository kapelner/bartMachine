# Shared by study.R, seeds.R and timing.R: the arms, the data and one fit with its metrics. All was settled before the pilot; what was changed later is said in REPORT.md.
args <- commandArgs(trailingOnly = TRUE); ROOT <- args[2]; DATA <- args[3]     # DATA: the folder written by ../stationary_prior/fetch_data.R (OpenML-CTR23 and PMLB)
source(file.path(ROOT, "calibration", "stationary_prior", "common.R")); load_study_definitions(ROOT)
dgps[["sim-p100"]] <- list(f = friedman, sd = 1, p = 100L)
WORKERS <- min(WORKERS, 6L)
# S is the default number of draws: 1,000, or 1,500 for a binary response (whose k is drawn). An arm is c(chains, burn-in, draws per chain)
arms_for <- function(S) { up <- function(v) as.integer(ceiling(v)); list(
  c1 = c(1, 250, S), c2 = c(2, 250, up(S / 2)), c4 = c(4, 250, up(S / 4)), c8 = c(8, 250, up(S / 8)), c12 = c(12, 250, up(S / 12)), c16 = c(16, 250, up(S / 16)),   # the same draws
  L1 = c(1, 250, S + 1750), B1 = c(1, 2000, S), L2 = c(2, 250, up((S + 1500) / 2)), L4 = c(4, 250, up((S + 1000) / 4)),        # the work of c8 (2,000 + S iterations) on fewer, longer chains; B1: with a longer burn-in
  e2 = c(2, 250, up((S - 250) / 2)), e4 = c(4, 100, up((S - 150) / 4)),                                                        # the work of c1, today's default on one core
  s100 = c(8, 100, up(S / 8)), s150 = c(8, 150, up(S / 8)), d8 = c(8, 250, up(S / 4))) }                                       # 8 chains with a shorter burn-in, or twice the draws

# name -> how to make replicate r of it
SIMS <- list(friedman200 = c("sim-friedman", 200, "regression"), friedman1000 = c("sim-friedman", 1000, "regression"), friedman5000 = c("sim-friedman", 5000, "regression"), correlated1000 = c("sim-correlated", 1000, "regression"),
  p100 = c("sim-p100", 1000, "regression"), step200 = c("sim-step", 200, "regression"), step1000 = c("sim-step", 1000, "regression"), linear200 = c("sim-linear", 200, "regression"), linear1000 = c("sim-linear", 1000, "regression"),
  sparse1000 = c("sim-sparse", 1000, "regression"), binfriedman1000 = c("sim-friedman", 1000, "classification"), binstep1000 = c("sim-step", 1000, "classification"))
split_data <- function(X, y, r, seed) { set.seed(seed + r); te <- sample(length(y), round(length(y) / 5)); list(X = X[-te, , drop = FALSE], y = y[-te], Xt = X[te, , drop = FALSE], yt = y[te], ft = NULL) }
real_names <- function() { f <- list.files(DATA, "[.]rds$"); n <- vapply(f, function(g) if (startsWith(g, "ctr23")) 1e6 else length(readRDS(file.path(DATA, g))$y), 0); sub("[.]rds$", "", f[n >= 250]) }   # all 35 of CTR23, and those of PMLB with at least 250 records
get_data <- function(name, r) {
  if (name %in% names(SIMS)) { s <- SIMS[[name]]; d <- simulate(s[1], as.integer(s[2]), 9100000L + 1000L * match(name, names(SIMS)) + r, 500L, s[3]); d$type <- if (s[3] == "regression") "reg" else "bin"; return(d) }
  if (name == "hetero1000") { d <- simulate("sim-hetero", 1000L, 9200000L + r, 500L); d$type <- "het"; return(d) }
  if (startsWith(name, "het_")) { d <- get_data(sub("^het_", "", name), r); d$type <- "het"; return(d) }
  if (startsWith(name, "multi_")) { x <- read.csv(file.path(ROOT, "datasets", paste0(sub("multi_", "r_", name), ".csv"))); if (nrow(x) > 1500) { set.seed(1); x <- x[sample(nrow(x), 1250), ] }
    d <- split_data(x[, -1], factor(x[[1]]), r, 9300000L); d$type <- "multi"; return(d) }
  x <- readRDS(file.path(DATA, paste0(name, ".rds"))); d <- split_data(x$X, x$y, r, 9400000L); d$type <- if (startsWith(name, "pmlb")) "bin" else "reg"; d
}
draws_of <- function(type) if (type == "bin") 1500 else 1000
fit_model <- function(d, a, seed, ...) bartMachine(d$X, if (d$type == "bin") factor(d$y, levels = 0:1) else d$y, num_chains = as.integer(a[1]), num_burn_in = as.integer(a[2]), num_samples = as.integer(a[1] * a[3]), seed = as.integer(seed),
  heteroskedastic = d$type == "het", run_in_sample = FALSE, verbose = FALSE, ...)
p_one <- function(m, X) { p <- predict(m, X, type = "prob", verbose = FALSE); if (m$y_levels[1] == "1") p else 1 - p }
metrics <- function(m, d) {
  if (d$type == "multi") { p <- predict(m, d$Xt, type = "prob", verbose = FALSE); p <- pmax(as.matrix(p)[, levels(d$y)], 1e-6); hit <- outer(as.character(d$yt), levels(d$y), "==")
    return(c(error = sqrt(mean(rowSums((p - hit)^2))), log_loss = -mean(log(p[hit])))) }
  if (d$type == "bin") { p <- p_one(m, d$Xt); pc <- pmin(pmax(p, 1e-6), 1 - 1e-6); b <- mean((p - d$yt)^2); o <- c(error = sqrt(b), log_loss = -mean(d$yt * log(pc) + (1 - d$yt) * log(1 - pc)), brier = b, brier_const = mean((mean(d$y) - d$yt)^2))
    if (!is.null(d$ft)) { ci <- calc_credible_intervals(m, d$Xt); if (m$y_levels[1] != "1") ci <- 1 - ci[, 2:1]; o["error"] <- sqrt(mean((p - d$ft)^2)); o <- c(o, ci_of(ci, d$ft)) }
    return(o) }
  f <- predict(m, d$Xt, verbose = FALSE); pi <- calc_prediction_intervals(m, d$Xt)
  o <- c(error = sqrt(mean((f - (if (is.null(d$ft)) d$yt else d$ft))^2)), rmse_y = sqrt(mean((f - d$yt)^2)), pi_cover = mean(d$yt >= pi[, 1] & d$yt <= pi[, 2]), pi_width = mean(pi[, 2] - pi[, 1]), pi_score = interval_score(pi[, 1], pi[, 2], d$yt))
  if (!is.null(d$ft)) o <- c(o, ci_of(calc_credible_intervals(m, d$Xt), d$ft))
  o
}
ci_of <- function(ci, f) c(ci_cover = mean(f >= ci[, 1] & f <= ci[, 2]), ci_width = mean(ci[, 2] - ci[, 1]), ci_score = interval_score(ci[, 1], ci[, 2], f))
