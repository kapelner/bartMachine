#!/usr/bin/env Rscript
# Which held-out responses of auction_verification make the error of the heteroskedastic model: the 15 worst rows of two splits, at a burn-in of 250 and 20000, beside the constant variance
# (burn-in 2500), the error by product, and the mean of f of each chain at five of these rows. Output: results_rows.txt. Usage, from the root: rows.R <library>
lib <- commandArgs(TRUE)[1]; suppressPackageStartupMessages(library(bartMachine, lib.loc = c(lib, .libPaths()))); set_bart_machine_num_cores(as.integer(Sys.getenv("BARTMACHINE_THREADS", "4")), verbose = FALSE); e <- asNamespace("bartMachine")
for (x in as.list(parse("calibration/run_study.R"))) if (is.call(x) && identical(x[[1]], as.name("<-")) && is.name(x[[2]]) && as.character(x[[2]]) %in% c("with_retries", "download_to_temp", "read_arff", "openml", "openml_source")) eval(x, globalenv())
source_of <- openml_source(openml("task", 361236)$task); d <- read_arff(download_to_temp(openml("data", source_of$data_set_id)$data_set_description$url, ".arff"))
d <- d[c("process.b1.capacity", "process.b2.capacity", "process.b3.capacity", "process.b4.capacity", "property.price", "property.product", "property.winner", "verification.time")]; X <- d[1:7]; y <- d$verification.time
draws <- function(m, rows, hetero) { at <- e$prepare_prediction_data(m, X[rows, ]); if (hetero) { p <- e$additions_posterior(m, at); list(f = p$draws, s = sqrt(p$noise_variance)) } else list(f = e$posterior_draws(m, at)) }
for (rep in c(1, 3)) for (burn in c(250, 20000)) {
  set.seed(rep); tr <- sort(sample(nrow(d), 1500)); te <- setdiff(seq_len(nrow(d)), tr); fit <- function(...) bartMachine(X[tr, ], y[tr], num_chains = 4, seed = rep, run_in_sample = FALSE, verbose = FALSE, ...)
  m <- fit(heteroskedastic = TRUE, num_burn_in = burn); q <- draws(m, te, TRUE); constant <- rowMeans(draws(fit(num_burn_in = 2500), te, FALSE)$f); r <- rowMeans(q$f) - y[te]
  z <- data.frame(d[te, ], hetero = round(rowMeans(q$f)), const = round(constant), s = round(apply(q$s, 1, median)), smax = round(apply(q$s, 1, max))); names(z)[1:8] <- c("b1", "b2", "b3", "b4", "price", "prod", "win", "y"); worst <- order(-abs(r))
  cat("rep", rep, "burn", burn, "share of the squared error in the worst 20/50 rows", cumsum(sort(r^2, decreasing = TRUE))[c(20, 50)] / sum(r^2), "\n"); print(head(z[worst, ], 15)); cat("train rmse", sqrt(mean((rowMeans(draws(m, tr, TRUE)$f) - y[tr])^2)), "\n")
  cat("mean by product: rmse hetero / const\n"); p <- X$property.product[te]; print(rbind(tapply(r^2, p, function(v) sqrt(mean(v))), tapply((constant - y[te])^2, p, function(v) sqrt(mean(v))))); print(round(sapply(1:4, function(c) rowMeans(q$f[sort(worst[1:5]), rep(1:4, each = 250) == c]))))
}
