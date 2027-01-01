# The models of the crash corpus (crash_corpus.R): how each is fitted to a data set (data.R), which options it takes, and how it predicts

SMALL <- list(num_trees = 10L, num_burn_in = 20L, num_samples = 30L)

# The options, the default first. NULL leaves the argument out; use_missing_data is always TRUE for data with missing values
OPTIONS <- list(
  use_missing_data = list(NULL, TRUE),
  missing_indicators = list(NULL, TRUE),
  factor_orders = list(NULL, 5L),
  num_cuts = list(NULL, 1L, 20L),
  sparse = list(NULL, FALSE),
  sample_k = list(NULL, TRUE, FALSE),
  num_chains = list(2L, 1L, 3L),
  thin = list(NULL, 3L),
  dispersed_starts = list(NULL, TRUE),
  num_warm_start = list(NULL, 5L),
  change_any_node = list(NULL, TRUE),
  s_sq_y = list(NULL, "var"),
  mem_cache_for_speed = list(NULL, FALSE),
  flush_indices_to_save_RAM = list(NULL, FALSE),
  use_xoshiro = list(NULL, TRUE),
  keep_leaf_y_avg = list(NULL, TRUE),
  interaction_constraints = list(NULL, "additive"),
  num_trees = list(10L, 1L, 60L),
  num_burn_in = list(20L, 0L, 1L),
  num_samples = list(30L, 1L, 2L),
  alpha = list(NULL, 0.01, 0.999),
  beta = list(NULL, 0, 12),
  k = list(NULL, 0.01, 200),
  q = list(NULL, 0.01, 0.999),
  nu = list(NULL, 0.5, 500),
  mh_prob_steps = list(NULL, c(1, 1e-6, 1e-6), c(1e-6, 1e-6, 1)),
  sig_sq_est = list(NULL, 1e-12, 1e12),
  cov_prior_vec = list(NULL, "uneven"),
  impute_for_lm = list(NULL, FALSE),
  run_in_sample = list(NULL, FALSE)
)

# Responses made of the numeric response y. Every one of them has what the model asks for (both classes, an event, ...)
classes_of <- function(y, k) cut(rank(y, ties.method = "first"), k, labels = LETTERS[1:k])
rare_class_of <- function(y) factor(ifelse(rank(-y, ties.method = "first") <= max(1, length(y) %/% 50), "rare", "common"))
flag_of <- function(y) as.integer(rank(y, ties.method = "first") > length(y) / 2)
noisy_flag_of <- function(y) { z <- as.integer(stats::runif(length(y)) < 0.5); if (length(unique(z)) < 2) z[1:2] <- 0:1; z }
times_of <- function(y) as.numeric(ceiling(6 * rank(y, ties.method = "first") / length(y)))
counts_of <- function(y) stats::rpois(length(y), 3 * rank(y) / length(y))
first_numeric <- function(X) Find(function(name) is.numeric(X[[name]]) && is.null(dim(X[[name]])) && !anyNA(X[[name]]) && all(is.finite(X[[name]])), names(X))
first_factor <- function(X) Find(function(name) is.factor(X[[name]]) && !anyNA(X[[name]]), names(X))

fit_bart <- function(response, ...) {
  fixed <- list(...)
  structure(function(X, y, args) do.call(bartMachine, c(list(X = X, y = response(y)), fixed, args)), response = response)
}
as_is <- function(y) y
predict_plain <- function(m, X, rows) predict(m, X)
quiet_predict <- function(m, X, rows) predict(m, X, verbose = FALSE)

# no: the options that the model refuses, so that they are not tried in vain. verbose, missing_values, save: FALSE if it has no such argument, takes
# no missing values, or cannot be saved. kind "bart": an object of class bartMachine
NO_FOREST_EXTRAS <- c("sample_k", "num_warm_start", "dispersed_starts")
NO_WRAPPER <- c("factor_orders", "use_xoshiro", "flush_indices_to_save_RAM", "run_in_sample") # what bart_machine_survival() and the like do not take, nor verbose
MODELS <- list(
  regression = list(kind = "bart", fit = fit_bart(as_is), scales = TRUE),
  log_response = list(kind = "bart", fit = fit_bart(function(y) (y - min(y)) / max(diff(range(y)), 1e-300) + 0.01, response_transform = "log"), no = c("sig_sq_est", "k")), # an enormous variance of the logarithm has an infinite mean
  quantile = list(kind = "bart", fit = fit_bart(as_is, quantile = 0.9), scales = TRUE, no = "num_warm_start"),
  heteroskedastic = list(kind = "bart", fit = fit_bart(as_is, heteroskedastic = TRUE), scales = TRUE, no = "num_warm_start"),
  nonparametric_errors = list(kind = "bart", fit = fit_bart(as_is, nonparametric_errors = TRUE), no = "num_warm_start"),
  soft_splits = list(kind = "bart", fit = fit_bart(as_is, soft_splits = TRUE),
    no = c("use_missing_data", "missing_indicators", "interaction_constraints", "num_cuts", "change_any_node", "dispersed_starts", "num_warm_start", "keep_leaf_y_avg"), save = FALSE),
  censored = list(kind = "bart", fit = function(X, y, args) do.call(bartMachine, c(list(X = X, y = y, censored = flag_of(-seq_along(y)) == 1), args))),
  linear_and_groups = list(kind = "bart", linear = first_numeric, fit = function(X, y, args) {
    args$linear_covariates <- first_numeric(X)
    args$random_intercepts <- first_factor(X)
    args$interaction_constraints <- NULL
    do.call(bartMachine, c(list(X = X, y = y), args))
  }),
  binary = list(kind = "bart", fit = fit_bart(function(y) classes_of(y, 2))),
  rare_class = list(kind = "bart", fit = fit_bart(rare_class_of)),
  ordinal = list(kind = "bart", fit = fit_bart(function(y) factor(classes_of(y, 3), ordered = TRUE))),
  ordinal_cloglog = list(kind = "bart", fit = fit_bart(function(y) factor(classes_of(y, 3), ordered = TRUE), ordinal_link = "cloglog"), no = NO_FOREST_EXTRAS),
  multiclass = list(kind = "bart", fit = fit_bart(function(y) classes_of(y, 3))),
  multiclass_probit = list(kind = "bart", fit = fit_bart(function(y) classes_of(y, 3), multiclass_method = "probit")),
  multiclass_logit = list(kind = "bart", fit = fit_bart(function(y) classes_of(y, 3), multiclass_method = "logit"), no = NO_FOREST_EXTRAS),
  multiclass_sequential = list(kind = "bart", fit = fit_bart(function(y) classes_of(y, 3), multiclass_method = "sequential")),
  cv = list(kind = "bart", fit = function(X, y, args) {
    args[c("num_trees", "sample_k", "sparse", "num_cuts", "k", "q", "nu", "run_in_sample")] <- NULL
    do.call(bartMachineCV, c(list(X = X, y = y, num_trees_cvs = c(5, 10), k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), k_folds = 2), args))
  }),
  poisson = list(fit = function(X, y, args) do.call(bart_machine_count, c(list(X = X, y = counts_of(y)), args)), no = c(NO_WRAPPER, NO_FOREST_EXTRAS, "s_sq_y", "q", "nu", "sig_sq_est", "impute_for_lm"), verbose = FALSE),
  negative_binomial = list(fit = function(X, y, args)
    do.call(bart_machine_count, c(list(X = X, y = counts_of(y), family = "negative_binomial", exposure = seq_along(y) / length(y)), args)), no = c(NO_WRAPPER, NO_FOREST_EXTRAS, "s_sq_y", "q", "nu", "sig_sq_est", "impute_for_lm"), verbose = FALSE,
    predict = function(m, X, rows) predict(m, X, exposure = rep(1, nrow(X)))),
  hurdle = list(fit = function(X, y, args) do.call(bart_machine_hurdle, c(list(X = X, y = flag_of(y) * (1 + rank(y) / length(y))), args)), no = c(NO_WRAPPER, "sig_sq_est"), verbose = FALSE),
  survival = list(fit = function(X, y, args) do.call(bart_machine_survival, c(list(X = X, time = times_of(y), event = noisy_flag_of(y) == 1), args)), no = NO_WRAPPER, verbose = FALSE),
  competing_risks = list(fit = function(X, y, args)
    do.call(bart_machine_competing_risks, c(list(X = X, time = times_of(y), event = rep(c(1, 2, 0), length.out = length(y))), args)), no = NO_WRAPPER, verbose = FALSE),
  recurrent = list(fit = function(X, y, args)
    do.call(bart_machine_recurrent, c(list(X = X, event_times = lapply(times_of(y), function(t) which(stats::runif(t) < 0.4)), end_time = times_of(y)), args)), no = NO_WRAPPER, verbose = FALSE,
    predict = function(m, X, rows) predict(m, X, event_times = m$event_times[rows], end_time = m$end_time[rows])),
  causal = list(fit = function(X, y, args) do.call(bart_machine_causal, c(list(X = X, treatment = noisy_flag_of(y), y = y), args)), no = NO_WRAPPER, verbose = FALSE),
  causal_binary = list(fit = function(X, y, args) do.call(bart_machine_causal, c(list(X = X, treatment = noisy_flag_of(y), y = classes_of(y, 2)), args)), no = NO_WRAPPER, verbose = FALSE),
  bcf = list(fit = function(X, y, args) {
    args$num_effect_trees <- 5L
    do.call(bart_machine_bcf, c(list(X = X, treatment = noisy_flag_of(y), y = y), args))
  }, no = setdiff(names(OPTIONS), c("num_chains", "num_trees", "keep_leaf_y_avg", "num_burn_in", "num_samples", "alpha", "beta", "k", "q", "nu")), missing_values = FALSE, predict = function(m, X, rows) bcf_effects(m, X))
)
MODELS <- lapply(MODELS, function(m) {
  if (is.null(m$predict)) m$predict <- if (identical(m$kind, "bart")) quiet_predict else predict_plain
  m
})
