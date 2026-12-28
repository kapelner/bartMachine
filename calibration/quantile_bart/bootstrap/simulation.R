# What pilot.R and study.R share: the simulation of ../interval_correction/study.R, the fits and the resampling. Sourced from the directory of the script that runs.
suppressMessages(library(bartMachine))
library(parallel)
workers <- as.integer(Sys.getenv("BARTMACHINE_THREADS", "2"))  # processes with one thread each; compute_slot.sh sets the variable
invisible(capture.output(set_bart_machine_num_cores(1)))

errors <- list(skewed = list(draw = function(n) rexp(n) - 1, quantile = function(p) -log(1 - p) - 1), normal = list(draw = rnorm, quantile = qnorm))
center <- function(X) 2 * X[[1]] + sin(2 * pi * X[[2]])
predictors <- function(n) as.data.frame(matrix(runif(5 * n), n))
set.seed(2380000L); test <- predictors(500)  # the test rows of the earlier study
true_quantile <- function(noise, p) center(test) + (0.5 + test[[3]]) * errors[[noise]]$quantile(p)
simulate <- function(noise, n, seed) {
  set.seed(seed)
  X <- predictors(n)
  list(X = X, y = center(X) + (0.5 + X[[3]]) * errors[[noise]]$draw(n), n = n)
}

# A setting is c(burn-in iterations, draws in all, chains). ORDINARY is the fit whose estimate is reported
ORDINARY <- c(250, 1000, 2)
fit <- function(d, rows, p, setting, seed)
  bartMachine(d$X[rows, , drop = FALSE], d$y[rows], num_trees = 50, num_burn_in = setting[1], num_samples = setting[2], num_chains = setting[3], seed = seed,
    run_in_sample = FALSE, verbose = FALSE, quantile = p)
estimate <- function(...) predict(fit(...), test, verbose = FALSE)

# The rows of a refit, and the factor that turns the variance of the refits into that of the estimate if it falls with 1 / n
RESAMPLING <- list(
  bootstrap = list(rows = function(n) sample.int(n, n, TRUE), factor = 1),
  half = list(rows = function(n) sample.int(n, n / 2), factor = 1),                    # without replacement: m / (n - m)
  distinct = list(rows = function(n) sample.int(n, round(0.632 * n)), factor = 0.632 / 0.368))  # as many different records as a bootstrap sample has

# f(task) for every row of `tasks` on the workers, as a matrix of test rows x tasks; a worker that fails stops the run
over <- function(tasks, f) {
  out <- mclapply(seq_len(nrow(tasks)), function(i) f(tasks[i, , drop = FALSE]), mc.cores = workers, mc.preschedule = nrow(tasks) > 50)
  bad <- vapply(out, function(v) !is.numeric(v) || length(v) != nrow(test) || anyNA(v), TRUE)
  if (any(bad)) stop("a refit failed: ", format(out[[which(bad)[1]]]))
  do.call(cbind, out)
}
row_vars <- function(m) rowSums((m - rowMeans(m))^2) / (ncol(m) - 1)
