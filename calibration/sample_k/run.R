#!/usr/bin/env Rscript
# Is it better to sample k (sample_k = TRUE) than to fix it at 2 or to cross-validate it? Held-out error, coverage of 95% intervals and time, on the problems of calibration/cv_grid_study
# and the letter tasks of calibration/investigate_classification.
# Usage: Rscript calibration/sample_k/run.R <library> <out directory> [problems: regular expression] [processes = 6] [with cross-validation: TRUE]
args <- commandArgs(trailingOnly = TRUE)
lib <- args[1]; out_dir <- args[2]; only <- if (length(args) > 2) args[3] else ""; processes <- if (length(args) > 3) as.integer(args[4]) else 6L
with_cv <- length(args) < 5 || as.logical(args[5])
src <- readLines("calibration/cv_grid_study/run.R"); src <- src[(grep("^f_of <-", src)):(grep("^design <-", src) - 1)]
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
engine <- loadNamespace("bartMachine", lib.loc = c(lib, .libPaths()))
eval(parse(text = src))
for (letter in c(0L, 4L, 12L, 25L)) problems[[paste0("real-letter-", LETTERS[letter + 1])]] <- list(file = "c_letterrecognition", letter = letter, type = "classification", reps = 3)
problems <- problems[grepl(only, names(problems))]
data_of <- function(p, rep) {
  if (is.null(p$letter)) return(make_data(p, rep))
  d <- read.csv("datasets/c_letterrecognition.csv", header = FALSE); set.seed(930000L + rep); d <- d[sample.int(nrow(d), 2000L), ]
  list(x = unname(as.matrix(d[, -ncol(d)])), y = as.integer(as.integer(factor(d[[ncol(d)]])) - 1L == letter_code(d, p$letter)), truth = NULL, train = 1:1500)
}
letter_code <- function(d, letter) if (is.numeric(d[[ncol(d)]])) match(letter, sort(unique(d[[ncol(d)]]))) - 1L else letter
one <- function(name, rep) {
  file <- file.path(out_dir, sprintf("%s-%d.rds", name, rep)); if (file.exists(file)) return(invisible())
  p <- problems[[name]]; d <- data_of(p, rep); cl <- p$type == "classification"
  x <- d$x[d$train, , drop = FALSE]; y <- as.numeric(d$y[d$train]); xt <- d$x[-d$train, , drop = FALSE]; yt <- d$y[-d$train]
  v <- if (cl) NA_real_ else engine$bart_prior_variance_cpp(x, y, list(s_sq_y = "mse", impute = TRUE), 1L)
  spread <- if (cl) NA else var(y / diff(range(y)))
  fit <- function(arm, m, k = 2, nu = 3, q = 0.9, more = list(), extra_time = 0) {
    s <- c(list(classification = cl, num_trees = as.integer(m), num_burn_in = 250L, thin = 1L, num_cuts = 0L, alpha = 0.95, beta = 2, k = k, nu = nu, chisq_quantile = qchisq(1 - q, nu),
      sample_var_y = v, prob_grow = 2.5 / 9, prob_prune = 2.5 / 9, dispersed_starts = FALSE, mem_cache_for_speed = TRUE, num_chains = 4L, num_samples = 1000L, seed = rep), more)
    time <- system.time(f <- engine$bart_build_cpp(x, y, s, 1L, FALSE, FALSE))[3]
    post <- engine$bart_posterior_cpp(f$forest, xt, 1L); if (ncol(post) != 1000) post <- t(post)
    hat <- rowMeans(post); ci <- apply(post, 1, quantile, c(.025, .975))
    pi <- if (cl) NULL else apply(post + matrix(rnorm(length(post)), nrow(post)) * rep(sqrt(f$kept_sigsqs), each = nrow(post)), 1, quantile, c(.025, .975))
    ks <- if (is.null(f$ks)) k else f$ks[-(1:251), ]
    data.frame(problem = name, type = p$type, rep, arm, m, time = time + extra_time, error = if (cl) mean((hat - yt)^2) else sqrt(mean((hat - yt)^2)),
      log_loss = if (cl) -mean(ifelse(yt == 1, log(hat), log(1 - hat))) else NA, cover_f = if (is.null(d$truth)) NA else mean(ci[1, ] <= d$truth[-d$train] & d$truth[-d$train] <= ci[2, ]),
      width_f = mean(ci[2, ] - ci[1, ]), cover_y = if (cl) NA else mean(pi[1, ] <= yt & yt <= pi[2, ]), k = mean(ks), k_low = quantile(ks, .025), k_high = quantile(ks, .975), row.names = NULL)
  }
  out <- NULL
  for (m in c(50, 200)) out <- rbind(out, fit("k = 2", m), fit("sampled", m, more = list(sample_k = TRUE)),
    fit("sampled, prior centred on k = 2", m, more = list(sample_k = TRUE, leaf_var_rate = (if (cl) 4.5 else 0.125) / m)))
  if (with_cv) {
    engine$set_bart_machine_num_cores(1)
    X <- as.data.frame(x); Y <- if (cl) factor(y, levels = 1:0) else y
    time <- system.time(cv <- engine$bartMachineCV(X, Y, seed = rep, num_chains = 1, verbose = FALSE))[3]
    out <- rbind(out, fit("cross-validated", cv$num_trees, cv$k, cv$nu, cv$q, extra_time = time))
    time <- system.time(cv <- engine$bartMachineCV(X, Y, seed = rep, num_chains = 1, verbose = FALSE, sample_k = TRUE))[3]
    out <- rbind(out, fit("sampled, the rest cross-validated", cv$num_trees, 2, cv$nu, cv$q, more = list(sample_k = TRUE), extra_time = time))
  }
  saveRDS(out, file)
}
jobs <- do.call(rbind, lapply(names(problems), function(n) data.frame(n, rep = seq_len(problems[[n]]$reps))))
r <- parallel::mclapply(seq_len(nrow(jobs)), function(i) try(one(jobs$n[i], jobs$rep[i])), mc.cores = processes, mc.preschedule = FALSE)
bad <- vapply(r, inherits, NA, "try-error"); if (any(bad)) { print(jobs[bad, ]); cat(unlist(r[bad])[1]) }
