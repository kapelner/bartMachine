#!/usr/bin/env Rscript
# Start the chains with sweeps that draw every tree from the root down (grow-from-root, He & Hahn 2023)? Held-out RMSE, R-hat of f at held-out records and time for several numbers
# of such sweeps (in the burn-in) and lengths of the burn-in. Usage: Rscript warm_start.R <library> <out.csv> [reps = 3] [problems, separated by commas]
args <- commandArgs(trailingOnly = TRUE)
engine <- loadNamespace("bartMachine", lib.loc = c(args[1], .libPaths())); reps <- if (length(args) > 2) as.integer(args[3]) else 3L
friedman <- function(x) 10 * sin(pi * x[, 1] * x[, 2]) + 20 * (x[, 3] - 0.5)^2 + 10 * x[, 4] + 5 * x[, 5]
sim <- function(n, p) function() { x <- matrix(runif((n + 1000) * p), ncol = p); list(x = x, y = friedman(x) + rnorm(n + 1000), train = 1:n) }
source(file.path("datasets", "download_data.R"))
real <- function(name, most = 3000) function() { ensure_datasets(name); d <- read.csv(file.path("datasets", paste0(name, ".csv")), stringsAsFactors = TRUE); if (!"y" %in% names(d)) names(d)[ncol(d)] <- "y"; d <- d[!is.na(d$y), ]
  x <- unname(engine$pre_process_training_data(d[setdiff(names(d), "y")])$data); keep <- sample(nrow(x), min(nrow(x), most)); list(x = x[keep, ], y = as.numeric(d$y[keep]), train = seq_len(round(0.75 * length(keep)))) }
problems <- list(r_pole = real("r_pole"), r_treemodel_high_p = real("r_treemodel_high_p"), highdim = sim(250, 200), highdim_1000 = sim(1000, 500), all_matter = function() { x <- matrix(runif(2000 * 10), 2000); list(x = x, y = drop(x %*% rep(4, 10)) + rnorm(2000), train = 1:1000) }, friedman_1000 = sim(1000, 10), friedman_10000 = sim(10000, 10),
  r_concretedata = real("r_concretedata"), r_wine_red = real("r_wine_red"))
if (length(args) > 3) problems <- problems[strsplit(args[4], ",")[[1]]]
arms <- expand.grid(warm = c(0, 2, 5, 15), burn = c(50, 250, 2000), draws = 1000); arms <- arms[!(arms$warm > 0 & arms$burn == 2000), ]
if (nzchar(Sys.getenv("ARMS"))) arms <- eval(parse(text = Sys.getenv("ARMS")))  # a data frame with these columns
rhat <- function(v, chains) { m <- matrix(v, ncol = chains); h <- nrow(m) / 2; s <- cbind(m[1:h, ], m[h + 1:h, ]); W <- mean(apply(s, 2, var)); sqrt((h - 1) / h + var(colMeans(s)) / W) }
for (name in names(problems)) for (rep in seq_len(reps)) {
  set.seed(rep); d <- problems[[name]](); x <- d$x[d$train, ]; y <- d$y[d$train]; xt <- d$x[-d$train, ]; yt <- d$y[-d$train]
  v <- engine$bart_prior_variance_cpp(x, y, list(s_sq_y = "mse", impute = TRUE), 4L)
  for (a in sample(nrow(arms))) {
    s <- list(classification = FALSE, num_trees = 50L, num_burn_in = as.integer(arms$burn[a]), thin = 1L, num_cuts = 0L, alpha = 0.95, beta = 2, k = 2, nu = 3, chisq_quantile = qchisq(0.1, 3),
      sample_var_y = v, prob_grow = 2.5 / 9, prob_prune = 2.5 / 9, dispersed_starts = FALSE, mem_cache_for_speed = TRUE, num_chains = 4L, num_samples = as.integer(arms$draws[a]), seed = rep, num_warm_start = as.integer(arms$warm[a]), sparse = isTRUE(arms$sparse[a]))
    time <- system.time(f <- engine$bart_build_cpp(x, y, s, 4L, FALSE, FALSE))[3]
    keep <- if (max(arms$draws) > 4000) 1:500 else seq_along(yt); xt <- xt[keep[keep <= nrow(xt)], ]; yt <- yt[keep[keep <= length(yt)]]; post <- engine$bart_posterior_cpp(f$forest, xt, 4L); if (ncol(post) != arms$draws[a]) post <- t(post)
    row <- data.frame(problem = name, rep, arms[a, ], time, rmse = sqrt(mean((rowMeans(post) - yt)^2)), rhat_f = median(apply(post[seq_len(min(200, nrow(post))), ], 1, rhat, 4)),
      sigma = sqrt(mean(f$kept_sigsqs)), cover = { s <- rep(sqrt(f$kept_sigsqs), each = nrow(post)); q <- apply(post + rnorm(length(post)) * s, 1, quantile, c(.025, .975)); mean(q[1, ] < yt & yt < q[2, ]) }, leaves = mean(f$num_leaves[-(1:(arms$burn[a] + 1)), ]) / 50)
    write.table(row, args[2], sep = ",", append = file.exists(args[2]), col.names = !file.exists(args[2]), row.names = FALSE)
  }
}
