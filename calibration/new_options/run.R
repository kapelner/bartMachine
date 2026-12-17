#!/usr/bin/env Rscript
# Would num_warm_start = 5, sample_k = TRUE or sparse = TRUE (2.2.0), or all of them, be better defaults? Held-out error, coverage and width of 95% intervals and time, on the 35 problems of
# calibration/sample_k/run.R (its data code is used), 50 and 200 trees, 4 chains of 250 burn-in and 250 kept iterations. Usage: Rscript calibration/new_options/run.R <library> <out.csv> [processes = 6] [problems: regular expression]
args <- commandArgs(trailingOnly = TRUE); out_file <- args[2]; processes <- if (length(args) > 2) as.integer(args[3]) else 6L; only <- if (length(args) > 3) args[4] else ""
engine <- loadNamespace("bartMachine", lib.loc = c(args[1], .libPaths()))
src <- readLines("calibration/cv_grid_study/run.R"); eval(parse(text = src[(grep("^f_of <-", src)):(grep("^design <-", src) - 1)]))
src <- readLines("calibration/sample_k/run.R"); eval(parse(text = src[(grep("^for \\(letter in", src)):(grep("^one <-", src) - 1)]))
arms <- list(default = list(), warm = list(num_warm_start = 5L), sample_k = list(sample_k = TRUE), sparse = list(sparse = TRUE), all = list(num_warm_start = 5L, sample_k = TRUE, sparse = TRUE))
one <- function(name, rep) {
  p <- problems[[name]]; d <- data_of(p, rep); cl <- p$type == "classification"; x <- d$x[d$train, , drop = FALSE]; y <- as.numeric(d$y[d$train]); xt <- d$x[-d$train, , drop = FALSE]; yt <- d$y[-d$train]
  v <- if (cl) NA_real_ else engine$bart_prior_variance_cpp(x, y, list(s_sq_y = "mse", impute = TRUE), 1L)
  do.call(rbind, lapply(c(50, 200), function(m) do.call(rbind, lapply(names(arms), function(arm) {
    s <- c(list(classification = cl, num_trees = as.integer(m), num_burn_in = 250L, thin = 1L, num_cuts = 0L, alpha = 0.95, beta = 2, k = 2, nu = 3, chisq_quantile = qchisq(0.1, 3), sample_var_y = v,
      prob_grow = 2.5 / 9, prob_prune = 2.5 / 9, dispersed_starts = FALSE, mem_cache_for_speed = TRUE, num_chains = 4L, num_samples = 1000L, seed = rep), arms[[arm]])
    time <- system.time(f <- engine$bart_build_cpp(x, y, s, 1L, FALSE, FALSE))[3]
    post <- engine$bart_posterior_cpp(f$forest, xt, 1L); if (ncol(post) != 1000) post <- t(post)
    hat <- rowMeans(post); ci <- apply(post, 1, quantile, c(.025, .975)); pi <- if (!cl) engine$bart_prediction_intervals_cpp(NULL, f$forest, xt, f$kept_sigsqs, .95, 0L, 1L, 1L)
    data.frame(problem = name, type = p$type, rep, m, arm, time = unname(time), error = if (cl) mean((hat - yt)^2) else sqrt(mean((hat - yt)^2)),
      cover_f = if (is.null(d$truth)) NA else mean(ci[1, ] <= d$truth[-d$train] & d$truth[-d$train] <= ci[2, ]), cover_y = if (cl) NA else mean(pi[, 1] <= yt & yt <= pi[, 2]), width_y = if (cl) NA else mean(pi[, 2] - pi[, 1])) }))))
}
jobs <- do.call(rbind, lapply(names(problems), function(n) data.frame(n, rep = seq_len(problems[[n]]$reps))))
r <- parallel::mclapply(seq_len(nrow(jobs)), function(i) try(one(jobs$n[i], jobs$rep[i])), mc.cores = processes, mc.preschedule = FALSE)
ok <- vapply(r, is.data.frame, NA); if (!all(ok)) print(jobs[!ok, ]); d <- do.call(rbind, r[ok]); write.csv(d, out_file, row.names = FALSE)
d$source <- ifelse(grepl("^sim", d$problem), "simulated", "real"); options(width = 160)
for (type in unique(d$type)) for (src in c("real", "simulated")) for (m in c(50, 200)) { e <- d[d$type == type & d$source == src & d$m == m, ]; if (nrow(e) == 0) next; a <- tapply(e$error, list(e$problem, e$arm), mean); l <- log(a / a[, "default"])
  cat(sprintf("%s, %s, %d trees (%d problems)\n", type, src, m, nrow(l)))
  for (arm in setdiff(names(arms), "default")) { v <- l[, arm]; se <- sd(v) / sqrt(length(v)); cat(sprintf("  %-9s %.3f (%.3f-%.3f), best %.2f, worst %.2f\n", arm, exp(mean(v)), exp(mean(v) - 2 * se), exp(mean(v) + 2 * se), exp(min(v)), exp(max(v)))) } }
print(aggregate(cbind(cover_f) ~ arm + m + type, d, mean), digits = 3); print(aggregate(cbind(cover_y, width_y) ~ arm + m + source, d, mean), digits = 3); print(aggregate(time ~ arm + m, d, mean), digits = 2)
