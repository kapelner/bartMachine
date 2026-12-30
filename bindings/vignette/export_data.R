#!/usr/bin/env Rscript
# Writes the data of R's vignette (R/vignettes/bartMachine.Rnw) as CSV files, for the vignettes of the other languages, which must
# reproduce its numbers. The simulated data are drawn here with R's random numbers exactly as the vignette draws them (the same seeds, in the same
# order), since no other language has R's generator. Numbers are written with 17 significant digits, so that every language reads the same doubles.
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
t1 <- rexp(n, 0.1 * exp(2 * X$x1)); t2 <- rexp(n, 0.1 * exp(2 * X$x2))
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
cat("written to", out, "\n")
