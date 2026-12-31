#!/usr/bin/env Rscript
# Priors of the variance between groups on the same data: InvGamma(1, s0), the package's; InvGamma(0.5, 0.05 s0) (small); tau ~ half-Cauchy(0, sqrt(s0)), without the step
# that rescales tau and the intercepts together (half-cauchy, part 2 of README.md) and with it (interwoven, part 3). PRIORS (environment): which of them, separated by commas.
# s0 = sig_sq_est for a regression, 1 for two classes and ordinal responses. Usage: Rscript compare.R OUT_DIR KIND-N-G-TAU2 FROM TO [long]
#   KIND regression, binary, ordinal, unequal (a regression with groups of 1 to 17 records, N = 500 and G = 100) or quantile (a regression for the median). long: thin = 20 and a burn-in of 5,000. A row per replicate and prior is appended to OUT_DIR/<design>[_long].csv.
suppressPackageStartupMessages(library(bartMachine))
args <- commandArgs(trailingOnly = TRUE)
design <- strsplit(args[2], "-")[[1]]; kind <- design[1]; n <- as.integer(design[2]); G <- as.integer(design[3]); TAU2 <- as.numeric(design[4]); long <- "long" %in% args[-(1:4)]
WORKERS <- as.integer(Sys.getenv("BARTMACHINE_THREADS", "4")); set_bart_machine_num_cores(1); N_TEST <- 1000L
file <- file.path(args[1], paste0(args[2], if (long) "_long", ".csv"))
PRIORS <- strsplit(Sys.getenv("PRIORS", "package,small,half-cauchy"), ",")[[1]]
REGRESSION <- kind %in% c("regression", "unequal", "quantile"); SIZES <- if (kind == "unequal") c(rep(1, 40), rep(3, 30), rep(10, 20), rep(17, 10))
change <- NULL; original <- bartMachine:::additions_for_engine
assignInNamespace("additions_for_engine", function(...) c(original(...), change), "bartMachine")
rhat <- function(m, draws) { l <- bartMachine:::kept_draws_chain_layout(m); bartMachine:::convergence_stats(bartMachine:::kept_draws_to_chains(draws, l)) }
CUTS <- c(-0.9, 0, 0.9)  # of the ordinal response

one <- function(r) {
  seed <- 60000000L + 100000L * match(kind, c("regression", "binary", "ordinal", "unequal", "quantile")) + 10000L * (n > 500) + r
  set.seed(seed)
  b <- rnorm(G) * sqrt(TAU2); labels <- sprintf("g%03d", seq_len(G))
  X <- as.data.frame(matrix(runif((n + N_TEST) * 5), ncol = 5)); names(X) <- paste0("X", 1 : 5)
  # every group has a record in the training data, so that every intercept is estimated
  X$g <- factor(c(if (kind == "unequal") sample(rep(labels, SIZES)) else sample(c(labels, sample(labels, n - G, TRUE))), sample(labels, N_TEST, TRUE)), levels = labels)
  g <- as.integer(X$g); tr <- seq_len(n); te <- n + seq_len(N_TEST); e <- rnorm(n + N_TEST)
  if (REGRESSION) { f <- 10 * sin(pi * X$X1 * X$X2) + 5 * X$X3 + b[g]; y <- f + e; truth <- f[te]
  } else { f <- 2 * sin(pi * X$X1 * X$X2) + X$X3 - 1.5 + b[g]
    if (kind == "binary") { y <- factor(ifelse(f + e > 0, "yes", "no"), levels = c("yes", "no")); truth <- pnorm(f[te])
    } else { y <- factor(findInterval(f + e, CUTS) + 1L, levels = 1 : 4, ordered = TRUE)
      cdf <- cbind(vapply(CUTS, function(cut) pnorm(cut - f[te]), numeric(N_TEST)), 1); truth <- cdf - cbind(0, cdf[, 1 : 3]) } }
  s0 <- if (REGRESSION) var(resid(lm(y ~ X1 + X2 + X3 + X4 + X5, data.frame(X, y)[tr, ]))) else 1
  do.call(rbind, lapply(PRIORS, function(prior) {
    change <<- if (prior == "small") list(group_var_shape = 0.5, group_var_rate = 0.05 * s0 / (if (REGRESSION) diff(range(y[tr]))^2 else 1))
    if (prior == "known") { t2 <- max(TAU2, 0.01); change <<- list(group_var_shape = 1e6, group_var_rate = 1e6 * t2 / diff(range(y[tr]))^2) }  # a regression with tau^2 all but fixed at its true value (0.01 for 0)
    options(bartMachine.experimental_group_prior = switch(prior, "half-cauchy" = "half-cauchy-plain", interwoven = "half-cauchy"))
    seconds <- system.time(m <- bartMachine(X[tr, ], y[tr], num_trees = 200, num_burn_in = if (long) 5000 else 250, num_samples = 1000, num_chains = 4, thin = if (long) 20 else 1,
      seed = seed, verbose = FALSE, random_intercepts = "g", quantile = if (kind == "quantile") 0.5))[["elapsed"]]
    lp <- get_linear_part(m); t2 <- lp$tau_sq; B <- lp$random_intercepts; ci <- quantile(t2, c(0.025, 0.975), names = FALSE)
    mixing <- rhat(m, t2); of_log <- rhat(m, log(t2)); chains <- bartMachine:::kept_draws_to_chains(sqrt(t2), bartMachine:::kept_draws_chain_layout(m))
    b_rhat <- apply(B, 2, function(v) rhat(m, v)[["rhat"]])
    row <- data.frame(r, prior, s0, realized = mean(b^2), tau_mean = mean(t2), tau_median = median(t2), lo = ci[1], hi = ci[2], rhat_tau_sq = mixing[["rhat"]], rhat_log = of_log[["rhat"]],
      ess_bulk = mixing[["ess_bulk"]], ess_tail = mixing[["ess_tail"]], ess_mean_tau = posterior::ess_mean(chains), rhat_b_max = max(b_rhat), rmse_b = sqrt(mean((colMeans(B)[labels] - b)^2)),
      b_coverage = mean(vapply(seq_len(G), function(j) { q <- quantile(B[, labels[j]], c(0.025, 0.975)); q[1] <= b[j] & b[j] <= q[2] }, NA)), seconds)
    if (kind == "ordinal") {
      p <- predict(m, X[te, ], type = "prob"); at <- p[cbind(seq_len(N_TEST), as.integer(y[te]))]
      return(cbind(row, rhat_f_median = NA, rhat_f_max = NA, rmse = sqrt(mean((p - truth)^2)), log_loss = -mean(log(at)), ci_coverage = NA, ci_width = NA, pi_coverage = NA, pi_width = NA))
    }
    post <- bart_machine_get_posterior(m, X[te, ]); draws <- post$y_hat_posterior_samples; q <- t(apply(draws, 1, quantile, c(0.025, 0.975)))
    f_rhat <- apply(draws[1 : 100, ], 1, function(v) rhat(m, v)[["rhat"]])
    pint <- if (REGRESSION && kind != "quantile") calc_prediction_intervals(m, X[te, ])
    cbind(row, rhat_f_median = median(f_rhat), rhat_f_max = max(f_rhat), rmse = sqrt(mean((post$y_hat - truth)^2)),
      log_loss = if (kind == "binary") -mean(log(ifelse(y[te] == "yes", post$y_hat, 1 - post$y_hat))) else NA,
      ci_coverage = mean(q[, 1] <= truth & truth <= q[, 2]), ci_width = mean(q[, 2] - q[, 1]),
      pi_coverage = if (is.null(pint)) NA else mean(pint[, 1] <= y[te] & y[te] <= pint[, 2]), pi_width = if (is.null(pint)) NA else mean(pint[, 2] - pint[, 1]))
  }))
}
todo <- as.integer(args[3]) : as.integer(args[4]); if (file.exists(file)) todo <- setdiff(todo, read.csv(file)$r)
start <- proc.time()[["elapsed"]]
for (batch in split(todo, ceiling(seq_along(todo) / (2 * WORKERS)))) {
  if (proc.time()[["elapsed"]] - start > 1000) { cat("time is up, run it again: "); break }  # a chunk stays under 20 minutes
  rows <- parallel::mclapply(batch, one, mc.cores = WORKERS, mc.preschedule = FALSE)
  bad <- vapply(rows, inherits, NA, "try-error"); if (any(bad)) stop(rows[[which(bad)[1]]])
  write.table(do.call(rbind, rows), file, append = file.exists(file), sep = ",", row.names = FALSE, col.names = !file.exists(file))
}
cat(basename(file), length(unique(read.csv(file)$r)), "replicates,", round(proc.time()[["elapsed"]] - start), "s\n")
