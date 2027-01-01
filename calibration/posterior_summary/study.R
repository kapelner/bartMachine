# Which summary of the posterior draws of E(y | x) should predict() give for a model of log(y)?
#   Rscript calibration/posterior_summary/study.R <repository> <splits> <out.rds>     (the working directory is not changed; BARTMACHINE_THREADS: R processes at once)
# Of every problem and split a model with a constant and one with a varying noise: RMSE and bias of the mean, the median and the mode (summarize_posterior_via), of the geometric mean, and of
# exp(the median of f), which estimates the median of y.
args <- commandArgs(TRUE)
root <- normalizePath(args[1]); splits <- as.integer(args[2]); out <- args[3]
source(file.path(root, "calibration", "posterior_summary", "common.R"))
set_bart_machine_num_cores(1)

one <- function(id, d, rep) {
  s <- split_of(d, rep, 800, 400)
  do.call(rbind, lapply(c(FALSE, TRUE), function(varying) {
    m <- fit(s, rep, response_transform = "log", heteroskedastic = varying)
    num_warned <- 0
    p <- lapply(c(mean = "mean", median = "median", mode = "mode"), function(via) withCallingHandlers(predict(m, s$X_test, summarize_posterior_via = via), warning = function(w) {
      counted <- "^The predictions? of ([0-9]+) of .*"  # other warnings: of levels of a factor that the rows to fit do not have
      if (grepl(counted, conditionMessage(w))) num_warned <<- as.integer(sub(counted, "\\1", conditionMessage(w)))
      invokeRestart("muffleWarning")
    }))
    draws <- bart_machine_get_posterior(m, s$X_test)$y_hat_posterior_samples
    variance <- if (varying) bart_machine_get_sd_posterior(m, s$X_test)$sd_posterior_samples^2 else matrix(rep(get_sigsqs(m), each = nrow(draws)), nrow(draws))
    p$geometric <- exp(rowMeans(log(draws)))
    p$median_of_y <- exp(apply(log(draws) - variance / 2, 1, median))
    interval <- calc_credible_intervals(m, s$X_test)
    do.call(rbind, lapply(names(p), function(k) data.frame(id, rep, varying, summary = k, rmse = sqrt(mean((p[[k]] - s$target)^2)), level = mean(p[[k]]) / mean(s$target),
      outside = mean(p[[k]] < interval[, 1] | p[[k]] > interval[, 2]), largest = max(p[[k]]) / max(d$y), warned = num_warned / nrow(draws))))
  }))
}
data <- parallel::mclapply(PROBLEMS, function(read) tryCatch(read(), error = conditionMessage), mc.cores = WORKERS)
for (id in names(data)) if (is.character(data[[id]])) cat("NO DATA", id, data[[id]], "\n")
jobs <- expand.grid(rep = seq_len(splits), id = names(data)[!vapply(data, is.character, NA)], stringsAsFactors = FALSE)
r <- parallel::mclapply(seq_len(nrow(jobs)), function(j) tryCatch(one(jobs$id[j], data[[jobs$id[j]]], jobs$rep[j]), error = function(e) paste(jobs$id[j], conditionMessage(e))),
  mc.cores = WORKERS, mc.preschedule = FALSE)
failed <- vapply(r, is.character, NA)
if (any(failed)) cat("FAILED", unique(unlist(r[failed])), sep = "\n")
r <- do.call(rbind, r[!failed])
saveRDS(r, out)

base <- r[!r$varying & r$summary == "mean", ]
r$relative <- r$rmse / base$rmse[match(paste(r$id, r$rep), paste(base$id, base$rep))]
r$summary <- factor(r$summary, c("mean", "median", "mode", "geometric", "median_of_y"))
options(width = 200)
cat(nrow(jobs), "splits,", sum(failed), "failed\n")
what <- c(relative = "RMSE relative to the mean of the model with a constant noise (geometric mean over the splits)", level = "mean prediction / mean target",
  outside = "share of the predictions outside their 95% credible interval", largest = "largest prediction / largest response", warned = "share of the rows that the warning of predict() counts")
for (varying in c(FALSE, TRUE)) for (v in names(what)) {
  q <- r[r$varying == varying & (v != "warned" | r$summary == "mean"), ]
  cat("\n", if (varying) "VARYING NOISE" else "CONSTANT NOISE", ": ", what[[v]], "\n", sep = "")
  print(signif(tapply(q[[v]], list(q$id, q$summary), if (v == "relative") geometric_mean else if (v == "largest") max else mean), 3)[, if (v == "warned") "mean" else levels(r$summary), drop = FALSE])
}
