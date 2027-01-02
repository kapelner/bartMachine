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
  s_sq_y = list(NULL, "var", "mse_df"),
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
# the classes that the data have (OpenML's), up to 50, or a class for every few rows
own_classes_of <- function(y) if (length(unique(y)) <= 50) factor(y) else classes_of(y, min(12, length(y)))
rare_class_of <- function(y) factor(ifelse(rank(-y, ties.method = "first") <= max(1, length(y) %/% 50), "rare", "common"))
flag_of <- function(y) as.integer(rank(y, ties.method = "first") > length(y) / 2)
noisy_flag_of <- function(y) { z <- as.integer(stats::runif(length(y)) < 0.5); if (length(unique(z)) < 2) z[1:2] <- 0:1; z }
times_of <- function(y) as.numeric(ceiling(6 * rank(y, ties.method = "first") / length(y)))
# a time on a continuous scale: grows exponentially with the response, whatever its sign
continuous_times_of <- function(y) exp(3 * (y / 2 - min(y) / 2) / max(max(y) / 2 - min(y) / 2, 1e-300))
# A treatment that depends on a covariate, so that the groups differ and some rows are (almost) never treated: the first column with two values, else the first one
# split at its median, and a tenth of the rows the other way
treatment_from <- function(X, y) {
  usable <- Filter(function(v) is.atomic(v) && is.null(dim(v)) && !is.complex(v) && !is.raw(v) && length(unique(v[!is.na(v)])) > 1, as.list(X))
  if (length(usable) == 0) return(noisy_flag_of(y))
  two <- Filter(function(v) length(unique(v[!is.na(v)])) == 2, usable)
  v <- if (length(two)) match(two[[1]], unique(two[[1]][!is.na(two[[1]])])) == 1 else { r <- rank(xtfrm(usable[[1]]), na.last = "keep"); r > stats::median(r, na.rm = TRUE) }
  v[is.na(v)] <- FALSE
  z <- as.integer(xor(v, stats::runif(length(y)) < 0.1))
  if (length(unique(z)) < 2) z <- rep_len(0:1, length(z))
  z
}
counts_of <- function(y) stats::rpois(length(y), 3 * rank(y) / length(y))
first_numeric <- function(X) Find(function(name) is.numeric(X[[name]]) && is.null(dim(X[[name]])) && !anyNA(X[[name]]) && all(is.finite(X[[name]])), names(X))
first_factor <- function(X) Find(function(name) is.factor(X[[name]]) && !anyNA(X[[name]]), names(X))

# bartMachine() or bartMachineCV() of X and y, or (GIVEN_AS_XY, the step "xy") of one data frame with the response as its first column
GIVEN_AS_XY <- FALSE
fit_as_given <- function(X, y, ..., CV = FALSE) {
  fun <- if (CV) bartMachineCV else bartMachine
  if (GIVEN_AS_XY) fun(Xy = cbind(data.frame(y = y), X), ...) else fun(X, y, ...)
}
fit_bart <- function(response, ...) {
  fixed <- list(...)
  structure(function(X, y, args) do.call(fit_as_given, c(list(X = X, y = response(y)), fixed, args)), response = response)
}
as_is <- function(y) y
# Values of own that depend on the data
folds_of_odd_sizes <- function(X, y) sample(c(1:3, rep(5L, max(0L, length(y) - 3L))))[seq_along(y)]
folds_in_order <- function(X, y) rep_len(1:3, length(y))
scores_between <- function(X, y) seq(0.02, 0.98, length.out = length(y))
scores_at_the_ends <- function(X, y) rep_len(c(0, 1, 0.5), length(y))
# The effects at new rows: a model that was given propensity scores needs theirs too
given_scores <- function(m, X) if (is.null(m$propensity_model) && (inherits(m, "bartMachineBCF") || !is.null(m$propensity))) rep_len(c(0.3, 0.9), nrow(X))
predict_causal <- function(m, X, rows) predict(m, X, new_propensity = given_scores(m, X))
predict_bcf <- function(m, X, rows) bcf_effects(m, X, propensity = given_scores(m, X))
predict_plain <- function(m, X, rows) predict(m, X)
quiet_predict <- function(m, X, rows) predict(m, X, verbose = FALSE)

# own: arguments that only this kind of model has, each with values other than its default (crash_corpus.R, own_arguments())
# no: the options that the model refuses, so that they are not tried in vain. verbose, missing_values, save: FALSE if it has no such argument, takes
# no missing values, or cannot be saved. kind "bart": an object of class bartMachine
NO_FOREST_EXTRAS <- c("sample_k", "num_warm_start", "dispersed_starts")
NO_WRAPPER <- c("factor_orders", "use_xoshiro", "flush_indices_to_save_RAM", "run_in_sample") # what bart_machine_survival() and the like do not take, nor verbose
MODELS <- list(
  regression = list(kind = "bart", fit = fit_bart(as_is), scales = TRUE),
  log_response = list(kind = "bart", fit = fit_bart(function(y) (y - min(y)) / max(diff(range(y)), 1e-300) + 0.01, response_transform = "log"), no = c("sig_sq_est", "nu", "q", "k")), # an enormous variance of the logarithm has an infinite mean, and so has a wild prior
  quantile = list(kind = "bart", fit = fit_bart(as_is, quantile = 0.9), scales = TRUE, no = "num_warm_start"),
  heteroskedastic = list(kind = "bart", fit = fit_bart(as_is, heteroskedastic = TRUE), scales = TRUE, no = "num_warm_start",
    own = list(num_variance_trees = list(1L, 100L), variance_prior_sd = list(0.1, 5))),
  nonparametric_errors = list(kind = "bart", fit = fit_bart(as_is, nonparametric_errors = TRUE), no = "num_warm_start",
    own = list(error_prior = list(list(max_clusters = 2), list(nu = 3, q = 0.5, mean_scale = 2), list(power = 0), list(concentration = 1)))),
  soft_splits = list(kind = "bart", fit = fit_bart(as_is, soft_splits = TRUE),
    no = c("use_missing_data", "missing_indicators", "interaction_constraints", "num_cuts", "change_any_node", "dispersed_starts", "num_warm_start", "keep_leaf_y_avg"), save = FALSE),
  censored = list(kind = "bart", fit = function(X, y, args) do.call(fit_as_given, c(list(X = X, y = y, censored = flag_of(-seq_along(y)) == 1), args))),
  interval_censored = list(kind = "bart", fit = function(X, y, args) { # a third observed, a third in an interval, a third only known to be above y
    width <- rep(c(0, 1, Inf), length.out = length(y)) * max(stats::sd(y), 1e-300)
    width[is.nan(width)] <- 0
    width <- signif(width, 6) # sd() has other last bits on other systems
    do.call(fit_as_given, c(list(X = X, y = y, y_upper = y + width), args))
  }),
  linear_and_groups = list(kind = "bart", linear = first_numeric, fit = function(X, y, args) {
    args$linear_covariates <- first_numeric(X)
    args$random_intercepts <- first_factor(X)
    args$interaction_constraints <- NULL
    do.call(fit_as_given, c(list(X = X, y = y), args))
  }),
  binary = list(kind = "bart", fit = fit_bart(function(y) classes_of(y, 2)), own = list(prob_rule_class = list(0.1, 0.9))),
  rare_class = list(kind = "bart", fit = fit_bart(rare_class_of), own = list(prob_rule_class = list(0.02, 0.9))),
  ordinal = list(kind = "bart", fit = fit_bart(function(y) factor(classes_of(y, 3), ordered = TRUE))),
  ordinal_cloglog = list(kind = "bart", fit = fit_bart(function(y) factor(classes_of(y, 3), ordered = TRUE), ordinal_link = "cloglog"), no = NO_FOREST_EXTRAS),
  multiclass = list(kind = "bart", fit = fit_bart(function(y) classes_of(y, 3))),
  own_classes = list(kind = "bart", fit = fit_bart(own_classes_of)),
  multiclass_probit = list(kind = "bart", fit = fit_bart(function(y) classes_of(y, 3), multiclass_method = "probit"), own = list(reference_class = list("A", "B"))),
  multiclass_logit = list(kind = "bart", fit = fit_bart(function(y) classes_of(y, 3), multiclass_method = "logit"), own = list(reference_class = list("A")), no = NO_FOREST_EXTRAS),
  multiclass_sequential = list(kind = "bart", fit = fit_bart(function(y) classes_of(y, 3), multiclass_method = "sequential"), own = list(class_order = list(c("C", "A", "B")))),
  cv = list(kind = "bart", fit = function(X, y, args) {
    args[c("num_trees", "sample_k", "sparse", "num_cuts", "k", "q", "nu", "alpha")] <- NULL
    do.call(fit_as_given, c(CV = TRUE, list(X = X, y = y, num_trees_cvs = c(5, 10), k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), k_folds = 2), args))
  }, own = list(folds_vec = list(folds_of_odd_sizes, folds_in_order), loss_function = list("log_density"), alpha_cvs = list(c(0.5, 0.95)), search = list("random", "halving", "bayesopt"), search_budget = list(3), cv_chain_share = list(0.5),
    share_models = list(FALSE), num_cuts_cvs = list(list(NULL, 10)), sample_k_cvs = list(c(FALSE, TRUE)), sparse_cvs = list(c(TRUE, FALSE)), heteroskedastic_cvs = list(c(FALSE, TRUE), TRUE))),
  cv_binary = list(kind = "bart", fit = function(X, y, args) {
    args[c("num_trees", "sample_k", "sparse", "num_cuts", "k", "q", "nu", "alpha", "s_sq_y", "sig_sq_est")] <- NULL
    do.call(fit_as_given, c(CV = TRUE, list(X = X, y = classes_of(y, 2), num_trees_cvs = c(5, 10), k_cvs = c(1, 2), k_folds = 2), args))
  }, own = list(folds_vec = list(folds_of_odd_sizes, folds_in_order), loss_function = list("Log", "misclassification"), search = list("random", "halving", "bayesopt"), search_budget = list(3), sample_k_cvs = list(c(FALSE, TRUE)), sparse_cvs = list(c(TRUE, FALSE)))),
  cv_multiclass = list(kind = "bart", fit = function(X, y, args) {
    args[c("num_trees", "sample_k", "sparse", "num_cuts", "k", "q", "nu", "alpha", "s_sq_y", "sig_sq_est")] <- NULL
    do.call(fit_as_given, c(CV = TRUE, list(X = X, y = classes_of(y, 3), num_trees_cvs = c(5, 10), k_cvs = 2, k_folds = 2), args))
  }, own = list(folds_vec = list(folds_of_odd_sizes, folds_in_order), loss_function = list("Log", "misclassification"), alpha_cvs = list(c(0.5, 0.95)), multiclass_method = list("sequential", "logit", "probit"))),
  poisson = list(own = list(prior_sd = list(0.1, 5), conf_level = list(0.5)), fit = function(X, y, args) do.call(bart_machine_count, c(list(X = X, y = counts_of(y)), args)), no = c(NO_WRAPPER, NO_FOREST_EXTRAS, "s_sq_y", "q", "nu", "sig_sq_est", "impute_for_lm"), verbose = FALSE),
  negative_binomial = list(own = list(prior_sd = list(0.1, 5), dispersion_prior = list(c(1, 1), c(50, 0.1)), conf_level = list(0.5)), fit = function(X, y, args)
    do.call(bart_machine_count, c(list(X = X, y = counts_of(y), family = "negative_binomial", exposure = seq_along(y) / length(y)), args)), no = c(NO_WRAPPER, NO_FOREST_EXTRAS, "s_sq_y", "q", "nu", "sig_sq_est", "impute_for_lm"), verbose = FALSE,
    predict = function(m, X, rows) predict(m, X, exposure = rep(1, nrow(X)))),
  hurdle = list(own = list(log_transform = list(FALSE), conf_level = list(0.5)), fit = function(X, y, args) do.call(bart_machine_hurdle, c(list(X = X, y = flag_of(y) * (1 + rank(y) / length(y))), args)), no = c(NO_WRAPPER, "sig_sq_est"), verbose = FALSE),
  survival_continuous = list(own = list(conf_level = list(0.5)), fit = function(X, y, args)
    do.call(bart_machine_survival, c(list(X = X, time = continuous_times_of(y), event = noisy_flag_of(y) == 1, num_time_points = 20L), args)), no = NO_WRAPPER, verbose = FALSE),
  survival = list(own = list(num_time_points = list(2L, 4L), conf_level = list(0.5)), fit = function(X, y, args) do.call(bart_machine_survival, c(list(X = X, time = times_of(y), event = noisy_flag_of(y) == 1), args)), no = NO_WRAPPER, verbose = FALSE),
  competing_risks = list(own = list(num_time_points = list(2L, 4L), conf_level = list(0.5)), fit = function(X, y, args)
    do.call(bart_machine_competing_risks, c(list(X = X, time = times_of(y), event = rep(c(1, 2, 0), length.out = length(y))), args)), no = NO_WRAPPER, verbose = FALSE),
  recurrent = list(own = list(num_time_points = list(2L, 4L), conf_level = list(0.5)), fit = function(X, y, args)
    do.call(bart_machine_recurrent, c(list(X = X, event_times = lapply(times_of(y), function(t) which(stats::runif(t) < 0.4)), end_time = times_of(y)), args)), no = NO_WRAPPER, verbose = FALSE,
    predict = function(m, X, rows) predict(m, X, event_times = m$event_times[rows], end_time = m$end_time[rows])),
  causal_confounded = list(own = list(propensity = list(FALSE, scores_between, scores_at_the_ends), overlap_rule = list("chisq"), overlap_cut = list(0.01, 3), exclude_flagged = list(TRUE), method = list("bcf"), conf_level = list(0.5)),
    fit = function(X, y, args) do.call(bart_machine_causal, c(list(X = X, treatment = treatment_from(X, y), y = y), args)), no = NO_WRAPPER, verbose = FALSE, predict = predict_causal),
  causal = list(own = list(propensity = list(FALSE, scores_between, scores_at_the_ends), sparse_covariates_only = list(TRUE), conf_level = list(0.5)), fit = function(X, y, args) do.call(bart_machine_causal, c(list(X = X, treatment = noisy_flag_of(y), y = y), args)), no = NO_WRAPPER, verbose = FALSE, predict = predict_causal),
  causal_binary = list(own = list(propensity = list(FALSE, scores_between, scores_at_the_ends), event_level = list("A", "B"), overlap_rule = list("chisq"), exclude_flagged = list(TRUE)), fit = function(X, y, args) do.call(bart_machine_causal, c(list(X = X, treatment = noisy_flag_of(y), y = classes_of(y, 2)), args)), no = NO_WRAPPER, verbose = FALSE, predict = predict_causal),
  bcf_confounded = list(own = list(effect_alpha = list(0.95), effect_beta = list(0, 8), effect_k = list(0.1, 20), propensity = list(scores_between, scores_at_the_ends)), fit = function(X, y, args) {
    args$num_effect_trees <- 5L
    do.call(bart_machine_bcf, c(list(X = X, treatment = treatment_from(X, y), y = y), args))
  }, no = setdiff(names(OPTIONS), c("num_chains", "num_trees", "keep_leaf_y_avg", "num_burn_in", "num_samples", "alpha", "beta", "k", "q", "nu")), missing_values = FALSE, predict = predict_bcf),
  bcf = list(own = list(effect_alpha = list(0.95), effect_beta = list(0, 8), effect_k = list(0.1, 20), propensity = list(scores_between, scores_at_the_ends)), fit = function(X, y, args) {
    args$num_effect_trees <- 5L
    do.call(bart_machine_bcf, c(list(X = X, treatment = noisy_flag_of(y), y = y), args))
  }, no = setdiff(names(OPTIONS), c("num_chains", "num_trees", "keep_leaf_y_avg", "num_burn_in", "num_samples", "alpha", "beta", "k", "q", "nu")), missing_values = FALSE, predict = predict_bcf)
)
MODELS <- lapply(MODELS, function(m) {
  if (is.null(m$predict)) m$predict <- if (identical(m$kind, "bart")) quiet_predict else predict_plain
  m
})
