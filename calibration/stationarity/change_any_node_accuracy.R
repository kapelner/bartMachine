#!/usr/bin/env Rscript
# Out-of-sample error and time of the change step at any split node (change_any_node) against the one above two leaves
# only, by 10-fold cross-validation on the repository's datasets and Friedman data. Four chains, 250 + 1000 draws.
# Usage: Rscript change_any_node_accuracy.R <library> <package> <out.csv> [num_trees = 200] [seeds = 3]
args <- commandArgs(trailingOnly = TRUE)
engine <- loadNamespace(args[2], lib.loc = c(args[1], .libPaths()))
num_trees <- if (length(args) > 3) as.integer(args[4]) else 200L
seeds <- if (length(args) > 4) as.integer(args[5]) else 3L
cores <- as.integer(Sys.getenv("CORES", "10"))
data <- list()
d <- read.csv("datasets/r_treemodel_high_p.csv")
data$treemodel_high_p <- list(x = as.matrix(d[setdiff(names(d), "y")]), y = d$y)
set.seed(1)
for (p in c(10, 100, 1000)) {
  x <- matrix(runif(300 * p), 300)
  data[[paste0("friedman_p", p)]] <- list(x = x, y = 10 * sin(pi * x[, 1] * x[, 2]) + 20 * (x[, 3] - 0.5)^2 + 10 * x[, 4] + 5 * x[, 5] + rnorm(300))
}
e <- new.env(); load("bartMachine/data/benchmark_datasets.RData", envir = e)
if (is.null(e$pole)) { source("datasets/benchmark_datasets_removed.R"); list2env(benchmark_datasets_removed(), e) }  # they left the package in 2.3.0
for (name in setdiff(ls(e), c("compactiv", "pole", "wine.white"))) {
  Xy <- e[[name]]; response <- if ("y" %in% names(Xy)) "y" else names(Xy)[ncol(Xy)]
  data[[name]] <- list(x = data.matrix(Xy[setdiff(names(Xy), response)]), y = as.numeric(Xy[[response]]))
}
configs <- list(old = list(), any = list(change_any_node = TRUE),
  any_more_change = list(change_any_node = TRUE, prob_grow = 0.15, prob_prune = 0.15),
  old_more_change = list(prob_grow = 0.15, prob_prune = 0.15))
out <- NULL
if (nzchar(Sys.getenv("ONLY"))) data <- data[grepl(Sys.getenv("ONLY"), names(data))]
for (name in names(data)) {
  x <- unname(data[[name]]$x); y <- data[[name]]$y; n <- length(y)
  set.seed(7); fold <- sample(rep_len(1:10, n))
  grid <- expand.grid(fold = 1:10, seed = seq_len(seeds), config = names(configs), stringsAsFactors = FALSE)
  res <- parallel::mclapply(seq_len(nrow(grid)), function(i) {
    train <- fold != grid$fold[i]
    s <- modifyList(list(classification = FALSE, num_trees = num_trees, num_burn_in = 250L, thin = 1L, num_cuts = 0L, alpha = 0.95,
      beta = 2, k = 2, nu = 3, chisq_quantile = qchisq(0.1, 3), sample_var_y = engine$bart_ols_residual_variance_cpp(x[train, ], y[train], TRUE),
      prob_grow = 2.5 / 9, prob_prune = 2.5 / 9, dispersed_starts = FALSE, mem_cache_for_speed = TRUE, num_chains = 4L,
      num_samples = 1000L, seed = 100L * grid$seed[i] + grid$fold[i]), configs[[grid$config[i]]])
    secs <- system.time(f <- engine$bart_build_cpp(x[train, ], y[train], s, 1L, FALSE, FALSE))[["elapsed"]]
    r <- array(as.integer(f$mh_record), dim(f$mh_record)); change <- r %/% 2L == 3L
    c(rmse = sqrt(mean((engine$bart_posterior_mean_cpp(f$forest, x[!train, , drop = FALSE], 1L) - y[!train])^2)), secs = secs,
      accept_change = mean(r[change] %% 2L))
  }, mc.cores = cores)
  failed <- vapply(res, inherits, NA, "try-error")
  if (any(failed)) {
    cat(name, "failed:", res[[which(failed)[1]]])
    next
  }
  grid <- cbind(data = name, grid, do.call(rbind, res))
  out <- rbind(out, grid)
  m <- aggregate(cbind(rmse, secs, accept_change) ~ config, grid, mean)
  by_fold <- function(cfg) { a <- tapply(grid$rmse, list(grid$fold, grid$config), mean); a[, cfg] / a[, "old"] }
  cat(sprintf("%-18s", name), vapply(names(configs)[-1], function(cfg) { q <- by_fold(cfg)
    sprintf("%s %.3f (SE %.3f)", cfg, mean(q), sd(q) / sqrt(10)) }, ""), sprintf("secs old %.2f any %.2f  accept old %.3f any %.3f\n",
    m$secs[m$config == "old"], m$secs[m$config == "any"], m$accept_change[m$config == "old"], m$accept_change[m$config == "any"]), sep = "  ")
}
write.csv(out, args[3], row.names = FALSE)
