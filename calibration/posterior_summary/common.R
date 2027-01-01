# The data of study.R, warning.R and mode.R: twelve real data sets with a response above 0 (eight of OpenML-CTR23, which are downloaded, and four of datasets/, of which GitHub lacks boston) and three simulated ones, whose
# E(y | x) is known. root: the repository. The definitions that read the real ones are those of ../run_study.R
suppressPackageStartupMessages(library(bartMachine))
options(bartMachine.verbose = FALSE, timeout = 300)
source(file.path(root, "calibration", "stationary_prior", "common.R"))
load_study_definitions(root)
datasets_dir <- file.path(root, "datasets")
ensure_datasets <- function(names, dir) {  # read_regression() calls it
  missing <- names[!file.exists(file.path(dir, paste0(names, ".csv")))]
  if (length(missing)) stop("no ", missing[1], ".csv in ", dir, ": datasets/download_data.R gets it")
}

positive <- function(read) function() {
  d <- read()
  keep <- d$y > 0 & is.finite(d$y)
  list(X = as.data.frame(d$X)[keep, , drop = FALSE], y = d$y[keep])
}
ctr23 <- function(task) positive(function() read_ctr23(task))
of_file <- function(name) positive(function() read_regression(name))
# log(y) = f(x) + noise whose standard deviation is noise_sd(X); truth: E(y | x)
simulated <- function(noise_sd, scale = 1) function() {
  set.seed(9)
  n <- 1600
  X <- as.data.frame(matrix(runif(n * 6), n))
  f <- scale * (sin(pi * X$V1 * X$V2) + 2 * (X$V3 - 0.5)^2 + X$V4)
  s <- noise_sd(X)
  list(X = X, y = exp(f + s * rnorm(n)), truth = exp(f + s^2 / 2))
}
PROBLEMS <- list(
  auction = ctr23(361236), superconductivity = ctr23(361242), video = ctr23(361252), fps = ctr23(361268), cars = ctr23(361622), kings = ctr23(361266), health = ctr23(361269), cps88 = ctr23(361261),
  concrete = of_file("r_concretedata"), boston = of_file("r_boston"), cpu = of_file("r_cpu"), parkinsons = of_file("r_parkinsonstotal"),
  sim_const = simulated(function(X) rep(0.5, nrow(X))), sim_vary = simulated(function(X) 0.1 + 1.1 * X$V5), sim_small = simulated(function(X) 0.05 + 0.3 * X$V5, 2))

# A random split: at most num_train rows to fit, at most num_test others; predictors that do not vary in the first are left out
split_of <- function(d, rep, num_train, num_test) {
  set.seed(100 * rep + 7)
  n <- length(d$y)
  rows <- sample(n)
  n_train <- min(num_train, floor(0.75 * n))
  train <- rows[seq_len(n_train)]
  test <- rows[(n_train + 1):min(n, n_train + num_test)]
  X <- d$X[vapply(d$X, function(v) length(unique(v[train])) > 1, NA)]
  X[] <- lapply(X, function(v) if (is.character(v)) factor(v) else v)
  list(X = X[train, , drop = FALSE], y = d$y[train], X_test = X[test, , drop = FALSE], target = if (is.null(d$truth)) d$y[test] else d$truth[test])
}
# Models have 4 chains of one thread each, and otherwise the defaults
fit <- function(s, rep, ...) bartMachine(s$X, s$y, num_chains = 4, seed = rep, run_in_sample = FALSE, ...)
geometric_mean <- function(x) exp(mean(log(x)))
