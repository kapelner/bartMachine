# Can the treatment be exempt from the sparse prior of the covariates in bart_machine_causal()? See README.md.
# Usage: Rscript run_study.R <first replicate> <last replicate> <out dir> [processes = 6] [minutes = 18] [propensity = TRUE]
# Appends to <out dir>/part_<setting>_<replicate>.csv, one file per data set, written when all its arms are done: run it again to resume. It stops
# starting new data sets after the given minutes. The first 36 settings and their seeds are those of ../small_effects/run_study.R, so the data are
# the same bit for bit; 37 to 54, with 100 covariates, are added. All arms see the same data and the same seed.
suppressPackageStartupMessages(library(bartMachine))
a <- commandArgs(TRUE); reps <- as.integer(a[1]):as.integer(a[2]); out <- a[3]
processes <- if (length(a) > 3) as.integer(a[4]) else 6L; until <- Sys.time() + 60 * (if (length(a) > 4) as.numeric(a[5]) else 18)
ps <- length(a) < 6 || as.logical(a[6])   # FALSE: without the propensity score, 4 arms, the 36 settings only
dir.create(out, showWarnings = FALSE, recursive = TRUE)
settings <- function(p) expand.grid(setting = c("randomized", "confounded", "targeted"), effect = c("0", "0.5", "1.5"), n = c(200, 500), p = p, stringsAsFactors = FALSE)
grid <- rbind(settings(c(5, 20)), settings(100))
simulate <- function(g) {   # as in ../small_effects/run_study.R
  n <- g$n; noise <- as.data.frame(matrix(runif(n * (g$p - 5)), n)); if (g$p > 5) names(noise) <- paste0("u", seq_len(g$p - 5))
  if (g$setting == "randomized") {
    X <- as.data.frame(matrix(runif(n * 5), n)); names(X) <- paste0("x", 1:5)
    mu <- 10 * sin(pi * X$x1 * X$x2) + 20 * (X$x3 - 0.5)^2 + 10 * X$x4 + 5 * X$x5; e <- rep(0.5, n)
  } else {
    X <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = runif(n), x4 = rbinom(n, 1, 0.5), x5 = runif(n))
    mu <- 1 + 2 * sin(X$x1) + X$x2^2 / 2 + 2 * X$x3 * X$x4
    e <- if (g$setting == "confounded") pnorm(-0.2 + 0.6 * X$x1 - 0.4 * X$x2) else 0.8 * pnorm(3 * (mu - mean(mu)) / sd(mu) - 0.5 * X$x1) + 0.05 + runif(n) / 10
  }
  tau <- if (g$effect == "1.5") 1 + X$x5 else rep(as.numeric(g$effect), n)
  z <- rbinom(n, 1, e); if (g$p > 5) X <- cbind(X, noise)
  list(X = X, z = z, y = mu + tau * z + rnorm(n), truth = mean(tau), tau = tau)
}
arms <- function(p) { u <- 1 / (p + 2)   # p + 2 columns: the covariates, the treatment and the propensity score
  list(sparse = list(sparse = TRUE), uniform = list(sparse = FALSE),
    exempt_u = list(sparse = TRUE, .fixed_split_shares = c(treatment = u)),
    exempt_0.2 = list(sparse = TRUE, .fixed_split_shares = c(treatment = 0.2)),
    exempt_u_ps = list(sparse = TRUE, .fixed_split_shares = c(treatment = u, propensity_score = u))) }
one <- function(i, r) {
  file <- file.path(out, sprintf("part_%02d_%03d.csv", i, r))
  if (file.exists(file) || Sys.time() > until) return(NULL)
  set_bart_machine_num_cores(1, verbose = FALSE)
  g <- grid[i, ]; set.seed(100000 * i + r); d <- simulate(g); all <- arms(g$p); if (!ps) all$exempt_u_ps <- NULL
  rows <- do.call(rbind, lapply(names(all), function(arm) {
    t <- system.time(f <- do.call(bart_machine_causal, c(list(d$X, d$z, d$y, propensity = ps, num_chains = 4, seed = r), all[[arm]])))[[3]]
    ate <- colMeans(f$cate_draws); q <- quantile(ate, c(0.025, 0.975), names = FALSE)
    data.frame(g, rep = r, arm = arm, est = mean(ate), truth = d$truth, lower = q[1], upper = q[2],
      pehe = sqrt(mean((rowMeans(f$cate_draws) - d$tau)^2)), secs = t)
  }))
  write.csv(rows, paste0(file, ".tmp"), row.names = FALSE); file.rename(paste0(file, ".tmp"), file)
}
jobs <- expand.grid(i = seq_len(if (ps) nrow(grid) else 36), r = reps)   # replicate by replicate, so that whatever is done is balanced
done <- parallel::mclapply(seq_len(nrow(jobs)), function(k) one(jobs$i[k], jobs$r[k]), mc.cores = processes, mc.preschedule = FALSE)
failed <- vapply(done, inherits, NA, "try-error"); if (any(failed)) print(done[failed][[1]])
cat(length(list.files(out, "^part_.*csv$")), "data sets in", out, " failed now:", sum(failed), "\n")
