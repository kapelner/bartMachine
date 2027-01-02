# Two estimates of the posterior mode, the half-sample mode and the peak of a kernel density, against the median and the mean. Usage: Rscript calibration/posterior_summary/mode.R <repository>
# (BARTMACHINE_THREADS: R processes at once.) Models of log(y) with and without a varying noise and models of y; 700 rows to fit, 300 to predict, 3 splits.
args <- commandArgs(TRUE)
root <- normalizePath(args[1])
source(file.path(root, "calibration", "posterior_summary", "common.R"))
set_bart_machine_num_cores(1)
half_sample <- function(x) {  # Bickel and Fruehwirth (2006): the densest half of the draws, of that the densest half, and so on
  x <- sort(x)
  while ((n <- length(x)) > 3) {
    h <- ceiling(n / 2)
    width <- x[h:n] - x[1:(n - h + 1)]
    i <- which(width == min(width))
    i <- i[ceiling(length(i) / 2)]
    x <- x[i:(i + h - 1)]
  }
  if (length(x) < 3) return(mean(x))
  below <- x[2] - x[1]; above <- x[3] - x[2]
  if (below < above) mean(x[1:2]) else if (above < below) mean(x[2:3]) else x[2]
}
kernel <- function(x) {  # the recipe of the engine's mode_of_draws(), by density(), which interpolates
  bandwidth <- 0.9 * min(sd(x), IQR(x) / 1.34) * length(x)^-0.2
  if (!(bandwidth > 0)) return(median(x))
  ends <- quantile(x, c(0.01, 0.99))
  d <- density(x, bw = bandwidth, from = ends[1], to = ends[2], n = 512)
  d$x[which.max(d$y)]
}
SUMMARIES <- list(mean = mean, median = median, half_sample = half_sample, kernel = kernel)
one <- function(id, of_log, varying, rep) {
  s <- split_of(PROBLEMS[[id]](), rep, 700, 300)
  m <- fit(s, rep, response_transform = if (of_log) "log" else "none", heteroskedastic = varying)
  draws <- bart_machine_get_posterior(m, s$X_test)$y_hat_posterior_samples
  first <- rep(1:4, each = ncol(draws) / 4) <= 2
  spread <- apply(draws, 1, IQR) / 1.349
  p <- lapply(SUMMARIES, function(f) apply(draws, 1, f))
  data.frame(id, model = paste0(if (of_log) "log" else "y", if (varying) "+het" else ""), summary = names(SUMMARIES), rmse = vapply(p, function(q) sqrt(mean((q - s$target)^2)), 0),
    level = vapply(p, function(q) mean(q) / mean(s$target), 0),
    noise = vapply(SUMMARIES, function(f) median(abs(apply(draws[, first], 1, f) - apply(draws[, !first], 1, f)) / spread), 0),
    seconds = vapply(SUMMARIES, function(f) system.time(apply(draws, 1, f))[["elapsed"]], 0))
}
jobs <- rbind(expand.grid(id = c("sim_vary", "sim_const", "concrete", "superconductivity", "fps", "health"), of_log = TRUE, varying = c(TRUE, FALSE), rep = 1:3, stringsAsFactors = FALSE),
  expand.grid(id = c("concrete", "superconductivity", "health"), of_log = FALSE, varying = FALSE, rep = 1:3, stringsAsFactors = FALSE))
r <- parallel::mclapply(seq_len(nrow(jobs)), function(i) tryCatch(one(jobs$id[i], jobs$of_log[i], jobs$varying[i], jobs$rep[i]), error = conditionMessage), mc.cores = WORKERS, mc.preschedule = FALSE)
failed <- vapply(r, is.character, NA)
if (any(failed)) print(unlist(r[failed]))
r <- do.call(rbind, r[!failed])
r$relative <- r$rmse / rep(r$rmse[r$summary == "median"], each = length(SUMMARIES))
options(width = 200)
what <- c(relative = "RMSE relative to the median", level = "mean prediction / mean target", noise = "difference between two pairs of chains, in posterior sds")
for (v in names(what)) {
  cat("\n", what[[v]], "\n")
  print(signif(tapply(r[[v]], list(paste(r$model, r$id), r$summary), geometric_mean), 3))
}
cat("\nseconds for 300 rows, in R\n")
print(tapply(r$seconds, r$summary, median))
