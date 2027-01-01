# Does the check behind the warning find the rows where a few draws rule the posterior mean of E(y | x), and only those? Usage: Rscript calibration/posterior_summary/warning.R <repository>
# A row is bad if its mean is more than twice its median. Compared: the share of the largest draw in the sum, and the effective number of draws, (sum of D)^2 / sum of D^2, as a share of them;
# predict() warns where that is below 10%. Models of log(y) with a varying noise, 700 rows to fit.
args <- commandArgs(TRUE)
root <- normalizePath(args[1])
source(file.path(root, "calibration", "posterior_summary", "common.R"))
set_bart_machine_num_cores(1)
seconds <- function(f) median(replicate(5, system.time(f())[["elapsed"]]))
for (id in c("sim_vary", "sim_const", "concrete", "auction", "superconductivity", "fps")) for (rep in 1:2) {
  d <- tryCatch(PROBLEMS[[id]](), error = function(e) NULL)
  if (is.null(d)) { cat("no data", id, "\n"); next }
  s <- split_of(d, rep, 700, 1000)
  m <- fit(s, rep, response_transform = "log", heteroskedastic = TRUE)
  draws <- bart_machine_get_posterior(m, s$X_test)$y_hat_posterior_samples
  scaled <- draws / apply(draws, 1, max)
  effective <- rowSums(scaled)^2 / rowSums(scaled^2) / ncol(draws)
  bad <- rowMeans(draws) > 2 * apply(draws, 1, median)
  largest <- apply(draws, 1, max) / rowSums(draws)
  cat(sprintf("%-18s rows %d, draws %d, bad rows %d | largest draw over 10%% of the sum: %d rows, %d of them bad | effective draws below 10%%: %d, %d of them bad (the engine counts %d); below 25%%: %d, %d | predict() %.3fs, the count %.4fs\n",
    id, nrow(draws), ncol(draws), sum(bad), sum(largest > 0.1), sum(largest > 0.1 & bad), sum(effective < 0.1), sum(effective < 0.1 & bad), bartMachine:::bart_unreliable_means_cpp(draws, 1L),
    sum(effective < 0.25), sum(effective < 0.25 & bad), seconds(function() suppressWarnings(predict(m, s$X_test, keep_in_memory = FALSE))),
    seconds(function() bartMachine:::bart_unreliable_means_cpp(draws, 1L))))
}
