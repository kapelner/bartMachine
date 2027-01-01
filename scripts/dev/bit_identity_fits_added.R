# The seeded fits of the models added since 2.0.0 for scripts/dev/run bit-identity, which bit_identity_fits.R does not have:
#   scripts/dev/run bit-identity HEAD tree scripts/dev/bit_identity_fits_added.R
# Each entry is what predict() and the summaries of a model give. A call that fails stops the script, as two equal errors would look identical.
suppressMessages(library(bartMachine))
out <- commandArgs(TRUE)[1]
set_bart_machine_num_cores(2, verbose = FALSE)
options(bartMachine.verbose = FALSE)
set.seed(11)
n <- 700  # more than the 512 records from which the sampler sums in one pass
X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = rnorm(n), x4 = factor(sample(c("a", "b", "c"), n, TRUE)))
f <- 6 * sin(pi * X$x1 * X$x2) + 2 * X$x3 + (X$x4 == "b")
y <- f + exp(X$x1 - 0.5) * rnorm(n)
group <- factor(sample(letters[1:12], n, TRUE))
X_group <- cbind(X, group = group)
new <- X[1:150, ]
z <- as.integer(runif(n) < plogis(2 * X$x1 - 1))
few <- list(num_trees = 20, num_burn_in = 60, num_samples = 300, num_chains = 2, seed = 7)
with_few <- function(f, ...) do.call(f, c(list(...), few))
res <- list()
add <- function(name, value) res[[name]] <<- value
everything <- function(m, x) list(predict(m, x), bart_machine_get_posterior(m, x), calc_credible_intervals(m, x))

m <- with_few(bartMachine, X, y)
add("regression, the defaults", c(everything(m, new), list(calc_prediction_intervals(m, new), get_sigsqs(m))))
add("projection weights", list(get_projection_weights(m), get_projection_weights(m, new)))
add("large trees", with_few(bartMachine, X, y, alpha = 0.99, beta = 0.3) |> (\(m) list(predict(m, new), get_projection_weights(m, new)))())
add("classification, the defaults", everything(with_few(bartMachine, X, factor(ifelse(y > 4, "yes", "no"))), new))
add("dispersed starts", predict(with_few(bartMachine, X, y, dispersed_starts = TRUE), new))
add("log response", { m <- with_few(bartMachine, X, exp(y / 5), response_transform = "log"); list(predict(m, new), calc_prediction_intervals(m, new)) })
add("log response, heteroskedastic", { m2 <- with_few(bartMachine, X, exp(y / 5), response_transform = "log", heteroskedastic = TRUE); list(predict(m2, new), calc_credible_intervals(m2, new)) })

folds <- rep(1:3, length.out = n)
of_folds <- function(y, ...) with_few(k_fold_cv, X, y, folds_vec = folds, ...)
add("cross-validation of every kind of regression", list(of_folds(y), of_folds(y, loss_function = "log_density"), of_folds(y, heteroskedastic = TRUE), of_folds(y, quantile = 0.8),
  of_folds(exp(y / 5), response_transform = "log"), of_folds(exp(y / 5), response_transform = "log", heteroskedastic = TRUE)))

m <- with_few(bartMachine, X, y, heteroskedastic = TRUE)
add("heteroskedastic", list(predict(m, new), calc_prediction_intervals(m, new), calc_credible_intervals(m, new)))
m <- with_few(bartMachine, X_group, y, random_intercepts = "group", linear_covariates = c("x1", "x3"))
add("linear part and random intercepts", list(predict(m, X_group[1:150, ]), calc_prediction_intervals(m, X_group[1:150, ]), get_linear_part(m)))
wide <- as.data.frame(matrix(rnorm(n * 11), n, dimnames = list(NULL, paste0("w", 1:11))))
m <- with_few(bartMachine, cbind(X, wide), y + wide$w1, linear_covariates = names(wide))
add("11 linear covariates", list(predict(m, cbind(X, wide)[1:150, ]), get_linear_part(m)))

time <- rexp(n, exp(-1 + X$x1))
censored <- runif(n) < 0.3
m <- with_few(bartMachine, X, log(time), censored = censored)
add("censored", list(predict(m, new), calc_prediction_intervals(m, new)))
for (log_scale in c(TRUE, FALSE)) for (horizon in list(NULL, 1.3)) {
  add(paste("AFT curves", log_scale, is.null(horizon)),
      bart_machine_aft_survival(m, new, times = if (log_scale) c(0.2, 0.5, 1, 2, 4) else c(0, 0.5, 1, 2, 4), log_scale = log_scale, rmst_horizon = horizon, keep_draws = TRUE))
}
level <- cut(y, c(-Inf, 0, 3, 6, Inf), labels = 1:4, ordered_result = TRUE)
for (link in c("probit", "cloglog")) {
  m <- with_few(bartMachine, X, level, ordinal_link = link)
  add(paste("ordinal", link), list(predict(m, new), get_cutpoints(m)))
}
class <- factor(c("lo", "mid", "hi", "top")[findInterval(y, c(0, 3, 6)) + 1])
for (method in c("sequential", "probit_independent", "probit")) {
  m <- with_few(bartMachine, X, class, multiclass_method = method)
  add(paste("multiclass", method), list(predict(m, new), bart_machine_get_posterior(m, new), calc_credible_intervals(m, new)))
}
for (score in c(TRUE, FALSE)) {
  m <- with_few(bart_machine_causal, X, z, y + z, propensity = score)
  add(paste("causal", score), list(bartMachine:::tidy.bartMachineCausal(m), bartMachine:::augment.bartMachineCausal(m), predict(m, new)))
}
m <- bart_machine_bcf(X, z, y + z, num_trees = 20, num_effect_trees = 10, num_burn_in = 60, num_samples = 300, num_chains = 2, seed = 7)
add("Bayesian causal forest", list(bcf_effects(m), bcf_effects(m, new)))
event <- rbinom(n, 2, 0.4)
rounded <- ceiling(4 * time) / 4
add("survival", predict(with_few(bart_machine_survival, X, rounded, as.integer(event > 0), num_time_points = 8), new, keep_draws = TRUE))
add("competing risks", predict(with_few(bart_machine_competing_risks, X, rounded, event, num_time_points = 8), new, keep_draws = TRUE))
# distinct whole times: the engine refuses two events of a subject in one interval of the grid
events <- lapply(seq_len(200), function(i) as.numeric(sort(sample.int(5, min(5, rpois(1, 2))))))
m <- with_few(bart_machine_recurrent, X[1:200, ], events, rep(6, 200), num_time_points = 8)
add("recurrent events", predict(m, X[1:40, ], events[1:40], rep(6, 40)))
m <- with_few(bart_machine_hurdle, X, pmax(0, y))
add("hurdle", predict(m, new))
saveRDS(res, out)
cat("saved", length(res), "results to", out, "\n")
