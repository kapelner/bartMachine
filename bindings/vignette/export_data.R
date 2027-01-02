#!/usr/bin/env Rscript
# Writes the data of R's vignette (R/vignettes/bartMachine.Rnw) as CSV files, for the vignettes of the other languages, which must
# reproduce its numbers. The simulated data are drawn here with R's random numbers exactly as the vignette draws them (the same seeds, in the same
# order), since no other language has R's generator. Numbers are written with 17 significant digits, so that every language reads the same doubles.
#
# What comes from rexp() is rounded to 6 decimals, as in the vignette: its last bit differs between builds of R (fused multiply-add).
#
#   Rscript bindings/vignette/export_data.R [library]      (writes bindings/vignette/data/)
a <- commandArgs(TRUE); if (length(a)) .libPaths(c(a[1], .libPaths()))
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
out <- file.path(here, "data")
dir.create(out, showWarnings = FALSE)
write <- function(d, name) {
  d <- as.data.frame(d)
  text <- !vapply(d, is.numeric, TRUE)  # only these are quoted, so that a quote means text
  for (j in names(d)) if (is.double(d[[j]])) d[[j]] <- ifelse(is.na(d[[j]]), NA, sprintf("%.17g", d[[j]]))
  utils::write.csv(d, file.path(out, name), row.names = FALSE, na = "", quote = which(text))
}
data("automobile", package = "bartMachine")
write(automobile, "automobile.csv")                        # all 201 rows, with the missing values; Sections 4.1 and 4.10 use na.omit() of it
# Pima.te of the R package MASS (GPL) is not copied into this repository (MIT): each vignette downloads it when it runs (README.md)

# Section 4.3.3, independence of the rows: scores of students of 30 schools; noise that is autocorrelated; plots of land in space. R's vignette fits
# and checks models in between, whose seeds leave R's random numbers alone. The schools are labels here (s01, ..., s30), so that they are read as text and
# sort as R's numbers 1, ..., 30 do: the order of the groups decides which permutations the tests draw.
set.seed(7)
school <- rep(1 : 30, each = 10)
X_students <- data.frame(hours = runif(300), prior = runif(300))
score <- 10 * X_students$hours + 5 * X_students$prior + rnorm(30, 0, 2)[school] + rnorm(300)
write(cbind(X_students, school = sprintf("s%02d", school), score = score), "independence_groups.csv")
set.seed(8)
X_days <- data.frame(temperature = runif(200), wind = runif(200))
ozone <- 10 * X_days$temperature + 5 * X_days$wind + as.numeric(arima.sim(list(ar = 0.6), 200))
write(cbind(X_days, ozone = ozone), "independence_order.csv")
place <- data.frame(east = runif(200), north = runif(200))
X_land <- data.frame(rain = runif(200), slope = runif(200))
yield <- 10 * X_land$rain + 5 * X_land$slope + 2 * sin(2 * pi * place$east) * cos(2 * pi * place$north) + rnorm(200)
write(cbind(X_land, place, yield = yield), "independence_coordinates.csv")

# Section 4.3, multiple chains
set.seed(12)
X_fr <- data.frame(matrix(runif(500 * 10), ncol = 10))
y_fr <- 10 * sin(pi * X_fr$X1 * X_fr$X2) + 20 * (X_fr$X3 - .5)^2 + 10 * X_fr$X4 + 5 * X_fr$X5 + rnorm(500)
write(cbind(y = y_fr, X_fr), "friedman_chains.csv")
# the burn-in compared by cross-validation: a smooth response and one with jumps, rounded as in the vignette (the last bit of rnorm() and sin() differs between machines)
set.seed(1)
X_burn <- data.frame(matrix(runif(1000 * 10), ncol = 10))
smooth <- with(X_burn, round(10 * sin(pi * X1 * X2) + 20 * (X3 - 0.5)^2 + 10 * X4 + 5 * X5 + rnorm(1000), 6))
jumps <- with(X_burn, round(10 * (X1 > 0.5) * (X2 > 0.3) + 5 * (X3 > 0.7) + 5 * (X4 > X5) + rnorm(1000, sd = 0.1), 6))
write(cbind(smooth = smooth, jumps = jumps, X_burn), "burn_in.csv")
# Section 4.4, intervals: the test set
set.seed(13)
X_test <- data.frame(matrix(runif(10000 * 10), ncol = 10))
f_test <- 10 * sin(pi * X_test$X1 * X_test$X2) + 20 * (X_test$X3 - .5)^2 + 10 * X_test$X4 + 5 * X_test$X5
y_test <- f_test + rnorm(10000)
write(cbind(y = y_test, f = f_test, X_test), "friedman_intervals_test.csv")
# Section "Checking the Predictions" (subsec:checking_predictions), calibration: counts that vary more than a Poisson distribution allows. The
# vignette fits models before and in between, whose seeds leave R's random numbers alone.
set.seed(1)
n <- 400
X_count <- data.frame(x1 = runif(n), x2 = runif(n))
y_count <- rnbinom(n, mu = exp(1 + X_count$x1), size = 1)
write(cbind(X_count, y = y_count), "counts.csv")
# regions of systematic error: the vignette fits a model of x1 alone, and searches x1, x2 and x3 for the regions
set.seed(1)
n <- 500
X_region <- data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
y_region <- 2 * X_region$x1 + 3 * (X_region$x2 > 0.8 & X_region$x3 > 0.7) + rnorm(n)
write(cbind(X_region, y = y_region), "error_regions.csv")

gen_friedman_data <- function(n, p, sigma) {
  X <- matrix(runif(n * p), nrow = n, ncol = p)
  y <- 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - .5)^2 + 10 * X[, 4] + 5 * X[, 5] + rnorm(n, 0, sigma)
  data.frame(y, X)
}
# Section 4.12, informed priors: p = 5 useful and p0 = 95 useless predictors
set.seed(11)
write(gen_friedman_data(500, 100, 1), "friedman_informed_train.csv")
write(gen_friedman_data(500, 100, 1), "friedman_informed_test.csv")
# Sections 4.13 and 4.14, interactions and their constraints (the vignette fits models in between, which draw no numbers of R's)
set.seed(12)
write(gen_friedman_data(500, 10, 1), "friedman_interactions_train.csv")
write(gen_friedman_data(1000, 10, 1), "friedman_interactions_test.csv")
# Section 4.15, split values from a grid
set.seed(2)
gen_heavy_tailed_data <- function(n) {
  X <- data.frame(matrix(exp(2 * rnorm(n * 3)), ncol = 3))
  cbind(y = X$X1 + X$X2 + rnorm(n), X)
}
write(gen_heavy_tailed_data(300), "heavy_tailed_train.csv")
write(gen_heavy_tailed_data(1000), "heavy_tailed_test.csv")
# Section 5 (the models built on the existing fits; lung of the R package survival (LGPL) is downloaded by each vignette, README.md)
# causal effects
set.seed(1)
n <- 500
X <- data.frame(x1 = rnorm(n), x2 = runif(n))
z <- rbinom(n, 1, pnorm(0.5 * X$x1))
y <- X$x1 + 2 * X$x2 + z * (1 + X$x2) + rnorm(n)
write(cbind(X, z = z, y = y), "causal.csv")
# competing risks
set.seed(2)
n <- 400
X <- data.frame(x1 = runif(n), x2 = runif(n))
t1 <- round(rexp(n, 0.1 * exp(2 * X$x1)), 6)
t2 <- round(rexp(n, 0.1 * exp(2 * X$x2)), 6)
t_censor <- runif(n, 0, 15)
time <- pmin(t1, t2, t_censor)
cause <- ifelse(time == t_censor, 0, ifelse(t1 < t2, 1, 2))
write(cbind(X, time = time, cause = cause), "competing_risks.csv")
# recurrent events: the subjects, and their event times (one row per event, subject from 1)
set.seed(3)
n <- 200
X <- data.frame(x = runif(n))
end_time <- sample(20:60, n, replace = TRUE)
event_times <- lapply(seq_len(n), function(i) which(runif(end_time[i]) < pnorm(-2 + X$x[i])))
write(cbind(X, end_time = end_time), "recurrent.csv")
write(data.frame(subject = rep(seq_len(n), lengths(event_times)), time = unlist(event_times)), "recurrent_events.csv")
# hurdle
set.seed(4)
n <- 500
X <- data.frame(x1 = runif(n), x2 = runif(n))
y <- ifelse(runif(n) < pnorm(2 * X$x1 - 1), exp(1 + X$x2 + rnorm(n, sd = 0.5)), 0)
write(cbind(X, y = y), "hurdle.csv")
# prior weights, constraints and missing values: x2 has missing values (empty fields)
set.seed(5)
n <- 500
X <- data.frame(x1 = rnorm(n), x2 = runif(n))
z <- rbinom(n, 1, pnorm(0.5 * X$x1))
y <- X$x1 + 2 * X$x2 + 1.5 * z + rnorm(n)
X$x2[sample(n, n / 4)] <- NA
write(cbind(X, z = z, y = y), "wrapper_options.csv")
# Section "Extensions of the Model": a linear part and random intercepts (y, and the true intercept of each group)
set.seed(1)
n <- 300
X_sim <- data.frame(x1 = runif(n), x2 = runif(n), g = factor(sample(letters[1:8], n, TRUE)))
b <- setNames(rnorm(8), letters[1:8])
y_sim <- 3 * X_sim$x1 + sin(2 * pi * X_sim$x2) + b[as.character(X_sim$g)] + rnorm(n, 0, 0.3)
write(cbind(X_sim, y = y_sim), "random_intercepts.csv")
write(data.frame(g = names(b), intercept = b), "random_intercepts_groups.csv")
# censored responses: the smaller of the log survival time and the log censoring time, and 1 where it is the latter
set.seed(2)
n <- 400
X_sim <- data.frame(x1 = runif(n), x2 = runif(n))
log_t <- 1 + 2 * X_sim$x1 + rnorm(n, 0, 0.3)
log_c <- runif(n, 1, 4)
write(cbind(X_sim, y = pmin(log_t, log_c), censored = as.integer(log_t > log_c)), "censored.csv")
# heteroskedastic BART: the first example; then training and test data whose noise grows with x1, with a response of constant noise (y_flat) and, of
# Section "Transforming the Response", one with multiplicative effects (y_mult) at the same training rows. The vignette fits and checks models in
# between, whose seeds leave R's random numbers alone.
set.seed(4)
n <- 500
X_sim <- data.frame(x1 = runif(n), x2 = runif(n))
write(cbind(X_sim, y = 4 * X_sim$x1 + rnorm(n, 0, 0.1 + X_sim$x2)), "heteroskedastic.csv")
set.seed(6)
f <- function(X) 5 * X$x1 + 3 * X$x2
s <- function(X) 0.05 + 2.5 * X$x1^2
X_train <- data.frame(x1 = runif(500), x2 = runif(500), x3 = runif(500))
X_test <- data.frame(x1 = runif(2000), x2 = runif(2000), x3 = runif(2000))
y_train <- f(X_train) + rnorm(500, 0, s(X_train))
y_test <- f(X_test) + rnorm(2000, 0, s(X_test))
y_flat <- f(X_train) + rnorm(500, 0, 1)
set.seed(8)
y_mult <- exp(1 + 2 * X_train$x1 + X_train$x2 + rnorm(500, 0, 0.5))
write(cbind(X_train, y = y_train, y_flat = y_flat, y_mult = y_mult), "growing_noise_train.csv")
write(cbind(X_test, y = y_test), "growing_noise_test.csv")
# Section "Quantiles, Errors of Any Shape and Counts": a response with skewed noise whose spread grows (y_skew) and one with exponential noise (y_exp),
# 500 rows to fit and 5,000 new ones; then visits over different hours. The vignette fits models in between, which leave R's random numbers alone.
set.seed(11)
X_skew <- data.frame(x1 = runif(500), x2 = runif(500))
y_skew <- round(4 * X_skew$x1 + (0.5 + X_skew$x1) * rexp(500), 6)
X_fresh <- data.frame(x1 = runif(5000), x2 = runif(5000))
y_fresh <- round(4 * X_fresh$x1 + (0.5 + X_fresh$x1) * rexp(5000), 6)
set.seed(12)
y_exp <- round(4 * X_skew$x1 + rexp(500), 6)
y_exp_fresh <- round(4 * X_fresh$x1 + rexp(5000), 6)
write(cbind(X_skew, y_skew = y_skew, y_exp = y_exp), "skewed_train.csv")
write(cbind(X_fresh, y_skew = y_fresh, y_exp = y_exp_fresh), "skewed_test.csv")
set.seed(13)
X_visits <- data.frame(x1 = runif(500), x2 = runif(500))
hours <- runif(500, 1, 5)
visits <- rnbinom(500, mu = hours * exp(1 + X_visits$x1), size = 2)
write(cbind(X_visits, hours = hours, visits = visits), "visits.csv")
# Section "More than Two Classes": iris (Fisher 1936; Anderson 1935), split as the vignette splits it, in its order of the rows
set.seed(1)
train <- sample(150, 100)
write(datasets::iris[train, ], "iris_train.csv")
write(datasets::iris[-train, ], "iris_test.csv")
# Section "Ordinal Responses"
set.seed(3)
n <- 500
X_sim <- data.frame(x1 = runif(n), x2 = runif(n))
z <- 3 * X_sim$x1 + rnorm(n)
y_sim <- cut(z, c(-Inf, 0.5, 1.5, 2.5, Inf), ordered_result = TRUE, labels = c("poor", "fair", "good", "excellent"))
write(cbind(X_sim, y = as.character(y_sim)), "ordinal.csv")
# Section "Bayesian Causal Forests", with the true propensity scores
set.seed(5)
n <- 500
X_sim <- data.frame(x1 = runif(n), x2 = runif(n))
pi_x <- pnorm(X_sim$x1 - 0.5)
z <- rbinom(n, 1, pi_x)
write(cbind(X_sim, propensity = pi_x, z = z, y = 3 * X_sim$x1 + (1 + 2 * X_sim$x2) * z + rnorm(n, 0, 0.5)), "bcf.csv")
cat("written to", out, "\n")
