#!/usr/bin/env Rscript
# Calibration of linearity_test(): its size on linear responses and its power on non-linear ones, run as users run it
# (the package's defaults: num_permutations = 100, 50 trees, 250 burn-in, 1000 draws), so that the p-value is
# (b + 1) / 101 with b the permuted models at least as good as the model.
#
# Usage:
#   Rscript calibration/inference/linearity_study.R run --scenario <name> [--reps-null 200] [--reps-alt 100]
#           [--cores 4] [--out results.csv]
#   Rscript calibration/inference/linearity_study.R report --in <dir of csv> [--report report.md]
# report exits with status 1 when the gate fails: a null scenario rejects significantly more often than the level
# (one-sided binomial test at alpha 0.05 and 0.10, Bonferroni over the null cells at 0.01).
#
# Every data set has 5 predictors, U[0, 1] (independent, or AR(1)-correlated with rho 0.7 in the -correlated scenarios),
# n in {100, 500}, and N(0, 1) noise. The response is a linear part plus delta times a non-linear part scaled to sd 1 over
# the predictors' distribution after taking out its linear part (its residual on the predictors), so delta is the size of the departure from
# linearity in units of the noise sd:
#   null (delta = 0): linear, linear-correlated, linear-hetero (noise sd from 0.5 to 1.5 along x1: linear in mean, so
#        still the null, but the residuals are not exchangeable)
#   alternatives, delta in {0.25, 0.5, 1}: quadratic (x1^2), interaction (x1 x2), step (a jump in x1 at 0.5),
#        friedman (the non-linear terms of Friedman's function, sin(pi x1 x2) + (x3 - 0.5)^2), quadratic-correlated
args <- commandArgs(TRUE)
mode <- args[1]
arg <- function(name, default = NULL) {
  i <- match(paste0("--", name), args)
  if (is.na(i)) default else args[i + 1]
}
ALPHAS <- c(0.05, 0.10)
P <- 5L
NS <- c(100L, 500L)
DELTAS <- c(0.25, 0.5, 1)

linear_part <- function(X) 2 * X[, 1] - X[, 2] + 0.5 * X[, 3]
nonlinear <- list(
  quadratic = function(X) X[, 1]^2,
  interaction = function(X) X[, 1] * X[, 2],
  step = function(X) as.numeric(X[, 1] > 0.5),
  friedman = function(X) sin(pi * X[, 1] * X[, 2]) + (X[, 3] - 0.5)^2)
gen_X <- function(n, correlated) {
  if (!correlated) return(matrix(runif(n * P), n))
  Z <- matrix(rnorm(n * P), n)
  for (j in 2:P) Z[, j] <- 0.7 * Z[, j - 1] + sqrt(1 - 0.7^2) * Z[, j]
  pnorm(Z)  # AR(1) Gaussian copula with U[0, 1] margins
}
# scenario name -> list(nonlinear part or NULL, correlated, heteroskedastic)
SCENARIOS <- list(
  "linear" = list(g = NULL, correlated = FALSE),
  "linear-correlated" = list(g = NULL, correlated = TRUE),
  "linear-hetero" = list(g = NULL, correlated = FALSE, hetero = TRUE),
  "quadratic" = list(g = "quadratic", correlated = FALSE),
  "quadratic-correlated" = list(g = "quadratic", correlated = TRUE),
  "interaction" = list(g = "interaction", correlated = FALSE),
  "step" = list(g = "step", correlated = FALSE),
  "friedman" = list(g = "friedman", correlated = FALSE))
# The part of a non-linear term that a linear fit cannot capture: its residual on (1, X) over the predictors' distribution, scaled to sd 1, from
# a large draw (fixed seed). delta times it is then the departure from linearity in noise sds. (Scaling the term itself overstated it: on
# [0, 1], x1^2 is almost linear in x1, correlation 0.97, so only about a quarter of its sd was non-linear, and the linear fit absorbed the rest.)
orthogonal_part <- function(g, correlated) {
  set.seed(1)
  Xb <- gen_X(2e5, correlated)
  fit <- lm.fit(cbind(1, Xb), nonlinear[[g]](Xb))
  list(beta = fit$coefficients, sd = sd(fit$residuals))
}

run <- function() {
  suppressMessages(library(bartMachine))
  name <- arg("scenario")
  sc <- SCENARIOS[[name]]
  if (is.null(sc)) stop("unknown scenario ", name, "; one of ", paste(names(SCENARIOS), collapse = ", "))
  cores <- as.integer(arg("cores", "4"))
  set_bart_machine_num_cores(cores, verbose = FALSE)
  out <- arg("out", paste0("linearity-", name, ".csv"))
  is_null <- is.null(sc$g)
  reps <- as.integer(if (is_null) arg("reps-null", "200") else arg("reps-alt", "100"))
  deltas <- if (is_null) 0 else DELTAS
  orth <- if (is_null) NULL else orthogonal_part(sc$g, sc$correlated)
  rows <- list()
  t_start <- proc.time()[["elapsed"]]
  for (n in NS) for (delta in deltas) for (r in seq_len(reps)) {
    seed <- 1e6L * match(name, names(SCENARIOS)) + 1e5L * match(n, NS) + 1e4L * match(delta, c(0, DELTAS)) + r
    set.seed(seed)
    X <- gen_X(n, sc$correlated)
    noise_sd <- if (isTRUE(sc$hetero)) 0.5 + X[, 1] else 1
    f <- linear_part(X) + if (is_null) 0 else delta * as.vector(nonlinear[[sc$g]](X) - cbind(1, X) %*% orth$beta) / orth$sd
    y <- f + noise_sd * rnorm(n)
    t0 <- proc.time()[["elapsed"]]
    pval <- tryCatch(linearity_test(X = data.frame(X), y = y, plot = FALSE, verbose = FALSE, seed = seed)$pval,
      error = function(e) { message(sprintf("%s n %d delta %g rep %d failed: %s", name, n, delta, r, conditionMessage(e))); NA_real_ })
    rows[[length(rows) + 1]] <- data.frame(scenario = name, null = is_null, n = n, delta = delta, rep = r, pval = pval,
      secs = proc.time()[["elapsed"]] - t0)
  }
  d <- do.call(rbind, rows)
  write.csv(d, out, row.names = FALSE)
  cat(sprintf("%s: %d tests in %.1f min -> %s\n", name, nrow(d), (proc.time()[["elapsed"]] - t_start) / 60, out))
}

report <- function() {
  files <- list.files(arg("in"), "\\.csv$", recursive = TRUE, full.names = TRUE)
  if (!length(files)) stop("no csv files in ", arg("in"))
  d <- do.call(rbind, lapply(files, read.csv))
  d <- d[!duplicated(d[, c("scenario", "n", "delta", "rep")]), ]
  failed <- sum(is.na(d$pval))
  d <- d[is.finite(d$pval), ]
  lines <- character()
  emit <- function(...) lines <<- c(lines, paste0(...))
  fmt <- function(x, k = 3) formatC(x, format = "f", digits = k)
  cells <- unique(d[, c("scenario", "null", "n", "delta")])
  cells <- cells[order(!cells$null, cells$scenario, cells$n, cells$delta), ]
  emit("# Calibration of linearity_test()")
  emit("")
  emit("Size on linear responses (the null) and power on non-linear ones, at the package's defaults (`num_permutations = 100`,",
    " 50 trees, 250 burn-in, 1000 draws). Five U[0, 1] predictors, N(0, 1) noise; the response is 2 x1 - x2 + 0.5 x3 plus",
    " delta times the part of a non-linear term that a linear fit cannot capture, scaled to sd 1, so delta is the departure from linearity in noise sds. `linear-hetero`",
    " is linear with noise sd from 0.5 to 1.5 along x1 (still the null). Cells: share of p-values at or below the level,",
    " ± its binomial standard error; `ks_p` is the Kolmogorov-Smirnov p-value of the null p-values against U(0, 1) (with",
    " 101 possible values it is approximate).")
  emit("")
  emit("| scenario | n | delta | tests | reject at 0.05 | reject at 0.10 | median p | ks_p | median secs |")
  emit("|---|---|---|---|---|---|---|---|---|")
  gate <- list()
  for (i in seq_len(nrow(cells))) {
    c <- cells[i, ]
    p <- d$pval[d$scenario == c$scenario & d$n == c$n & d$delta == c$delta]
    secs <- d$secs[d$scenario == c$scenario & d$n == c$n & d$delta == c$delta]
    rate <- function(a) { k <- mean(p <= a); paste(fmt(k), "±", fmt(sqrt(k * (1 - k) / length(p)))) }
    ks <- if (c$null) fmt(suppressWarnings(ks.test(p, "punif"))$p.value) else ""
    emit("| ", c$scenario, " | ", c$n, " | ", c$delta, " | ", length(p), " | ", rate(0.05), " | ", rate(0.10), " | ",
      fmt(median(p)), " | ", ks, " | ", fmt(median(secs), 1), " |")
    if (c$null) for (a in ALPHAS) gate[[length(gate) + 1]] <- data.frame(cell = paste(c$scenario, "n", c$n), alpha = a,
      rejects = sum(p <= a), tests = length(p),
      p_one_sided = binom.test(sum(p <= a), length(p), a, alternative = "greater")$p.value)
  }
  emit("")
  if (failed) emit("Tests that failed with an error: ", failed, ".", "")
  g <- do.call(rbind, gate)
  bonf <- 0.01 / nrow(g)
  emit("## Gate: size on the linear responses")
  emit("")
  emit("| cell | level | rejected | one-sided p | verdict |")
  emit("|---|---|---|---|---|")
  for (i in seq_len(nrow(g))) emit("| ", g$cell[i], " | ", g$alpha[i], " | ", g$rejects[i], " of ", g$tests[i], " | ",
    formatC(g$p_one_sided[i], format = "g", digits = 3), " | ", if (g$p_one_sided[i] < bonf) "**too many**" else "ok", " |")
  emit("")
  ok <- all(g$p_one_sided >= bonf)
  emit(if (ok) "Gate passed" else "**Gate failed**", " (Bonferroni alpha ", formatC(bonf, format = "g", digits = 3), ").")
  out <- arg("report", "linearity-report.md")
  writeLines(lines, out)
  cat(lines, sep = "\n")
  if (!ok) quit(status = 1)
}

switch(mode, run = run(), report = report(), stop("mode is run or report"))
