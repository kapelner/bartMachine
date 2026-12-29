# Shared by the scripts of this directory: the data, chains followed iteration by iteration, and what is measured
suppressMessages(library(bartMachine)); options(bartMachine.verbose = FALSE)
set_bart_machine_num_cores(1, verbose = FALSE)  # a thread per worker; results do not depend on it
f_few <- function(X) 4 * X[, 1] * X[, 2] + 2 * cos(2 * pi * X[, 3])
friedman <- function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
simulate <- function(seed, n = 1000, p = 200, f = f_few, noise = 1, num_test = 400) {
  set.seed(seed); X <- matrix(runif((n + num_test) * p), ncol = p); fx <- f(X); y <- fx + noise * rnorm(n + num_test); i <- seq_len(n)
  list(X = as.data.frame(X)[i, ], y = y[i], test = as.data.frame(X)[-i, ], f = fx[-i], n = n)
}
chunks_of <- function(d, K, by) split(if (is.null(by)) seq_len(d$n) else order(d$X[[by]]), ceiling(seq_len(d$n) * K / d$n))
# the model of the first K - 1 chunks, updated as in the benchmark
before_last <- function(d, chunk, burn = 50, seed = 1, ...) {
  m <- bartMachine(d$X[chunk[[1]], ], d$y[chunk[[1]]], num_chains = 4, seed = seed, ...)
  for (i in seq_len(length(chunk) - 2) + 1) m <- bart_machine_update(m, d$X[chunk[[i]], ], d$y[chunk[[i]]], num_burn_in = burn, seed = seed + i)
  m
}
# an update that keeps every iteration but the first: `iterations` per chain
follow <- function(m, d, rows, iterations, seed, burn = 1) { m$num_iterations_after_burn_in <- 4 * iterations; bart_machine_update(m, d$X[rows, ], d$y[rows], num_burn_in = burn, seed = seed) }
rhat <- function(m) { h <- nrow(m) %/% 2; s <- cbind(m[1:h, ], m[h + 1:h, ]); W <- mean(apply(s, 2, var)); if (W == 0) 1 else sqrt((h - 1) / h + var(colMeans(s)) / W) }
# of a model with every iteration kept: the error of f and the splits in windows of `width` iterations after each of the burn-ins
measure <- function(m, d, burns, width = 250, by = "V1", relevant = 1:3) {
  draws <- bart_machine_get_posterior(m, d$test)$y_hat_posterior_samples
  per <- ncol(draws) / 4; counts <- get_var_counts_over_chain(m, "splits"); all_splits <- rowSums(counts); on1 <- counts[, by]
  onrel <- rowSums(counts[, relevant, drop = FALSE])
  part <- cut(d$test[[by]], c(0, .2, .4, .6, .8, 1), labels = FALSE, include.lowest = TRUE)
  do.call(rbind, lapply(burns[burns + width <= per], function(b) {
    at <- outer(b + seq_len(width), (0:3) * per, "+"); chain <- sapply(1:4, function(c) rowMeans(draws[, at[, c]])); fit <- rowMeans(chain); e <- fit - d$f
    q <- tapply(e^2, factor(part, 1:5), mean); bias <- tapply(e, factor(part, 1:5), mean)
    s1 <- colMeans(matrix(on1[at], ncol = 4)); sa <- colMeans(matrix(all_splits[at], ncol = 4))
    data.frame(burn = b, error_f = sqrt(mean(e^2)), chain_error_f = mean(sqrt(colMeans((chain - d$f)^2))),
      rhat = median(apply(draws[1:100, ], 1, function(v) rhat(matrix(v[at], ncol = 4)))), splits = mean(sa), splits_by = mean(s1), min_splits_by = min(s1), chains_without = sum(s1 < 1),
      relevant_share = sum(onrel[at]) / sum(all_splits[at]), sigma = sqrt(mean(m$fit$kept_sigsqs[at])), t(setNames(q, paste0("mse", 1:5))), t(setNames(bias, paste0("bias", 1:5))))
  }))
}
# Every finished task is saved at once in parts/, so that a stopped run can go on: RESUME=<its RUN_DIR>. WORKERS: fewer than the slot's threads, to save memory
run_tasks <- function(tasks, one) {
  dir <- Sys.getenv("RUN_DIR", "."); parts <- file.path(dir, "parts"); dir.create(parts, showWarnings = FALSE)
  if (nzchar(Sys.getenv("RESUME"))) file.copy(list.files(file.path(Sys.getenv("RESUME"), "parts"), full.names = TRUE), parts)
  file <- function(i) file.path(parts, sprintf("%05d.csv", i)); todo <- which(!file.exists(file(seq_len(nrow(tasks)))))
  threads <- as.integer(Sys.getenv("BARTMACHINE_THREADS", "2"))
  done <- parallel::mclapply(todo, function(i) tryCatch({ write.csv(cbind(tasks[i, , drop = FALSE], one(tasks[i, ]), row.names = NULL), paste0(file(i), "~"), row.names = FALSE); file.rename(paste0(file(i), "~"), file(i)) },
    error = function(e) conditionMessage(e)), mc.cores = min(threads, as.integer(Sys.getenv("WORKERS", threads))), mc.preschedule = FALSE)
  failed <- done[!vapply(done, isTRUE, NA)]; if (length(failed)) print(unique(failed))
  write.csv(do.call(rbind, lapply(sort(list.files(parts, "csv$", full.names = TRUE)), read.csv)), file.path(dir, "results.csv"), row.names = FALSE); if (length(failed)) quit(status = 1)
}
