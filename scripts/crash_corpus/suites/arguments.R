# Wrong arguments: every argument of every exported function gets every kind of wrong value. A case is an argument of a function, a step a value. Each must be refused by a message of the
# package, or be one that the argument takes (DOMAINS): a wrong value that is accepted without a word is a failure, as is an error of R's own. The functions are called as in CALLS.

# ---- the values --------------------------------------------------------------------------------------------------------------------------------

VALUES <- list(text = "a", empty_text = "", negative = -1, minus_half = -0.5, zero = 0, half = 0.5, one_and_a_half = 1.5, two = 2, hundred = 100, beyond_integer = 1e10, infinite = Inf, minus_infinite = -Inf,
  nan = NaN, missing = NA, missing_number = NA_real_, missing_integer = NA_integer_, missing_text = NA_character_, null = NULL, no_number = numeric(0), no_text = character(0), two_numbers = c(1, 2),
  with_missing = c(1, NA), true = TRUE, two_flags = c(TRUE, FALSE), texts = c("a", "b"), no_list = list(), list_of_number = list(1), list_of_text = list("a"), list_of_null = list(NULL), factor = factor("a"),
  date = as.Date("2020-01-01"), complex = 1i, a_function = mean, formula = y ~ x, a_matrix = matrix(1:4, 2), empty_frame = data.frame(), frame = data.frame(a = 1:3))

# Wrong versions of a value v that the argument takes, if it has one value for each row
versions_of <- function(v) {
  if (is.data.frame(v)) return(list(as_matrix = as.matrix(v), as_list = as.list(v), no_rows = v[0, , drop = FALSE], no_columns = v[0], first_lacking = v[-1], with_missing = replace(v, 1, replace(v[[1]], 2, NA)),
    with_list = replace(v, 1, list(as.list(v[[1]]))), first_as_text = replace(v, 1, as.character(v[[1]])), factor_as_number = { f <- which(vapply(v, is.factor, NA)); replace(v, f, lapply(v[f], as.integer)) }))
  if (length(v) < 5) return(list())
  c(list(one_less = v[-1], one_more = v[c(seq_along(v), 1)], twice = v[rep(seq_along(v), 2)], as_text = as.character(v), as_list = as.list(v), one_missing = replace(v, 3, NA), all_the_same = v[rep(1, length(v))]),
    if (is.numeric(v)) list(one_infinite = replace(v, 3, Inf), one_negative = replace(v, 3, -1), fractions = v + 0.25, huge = v + 1e10, as_factor = factor(v)))
}

# ---- what an argument takes ---------------------------------------------------------------------------------------------------------------------

# numbers with a class or a dimension are numbers, as for checkmate
one_number <- function(v) (is.numeric(v) || inherits(v, "Date")) && length(v) == 1 && !is.na(v)
number <- function(low = -Inf, high = Inf) { force(low); force(high); function(v) one_number(v) && v >= low && v <= high }
positive <- function(v) one_number(v) && v > 0 && v < Inf # a number without an upper end, which is no infinite one
below_one <- function(v) one_number(v) && v > 0 && v < 1
whole <- function(low, high = .Machine$integer.max) { force(low); force(high); function(v) one_number(v) && v == round(v) && v >= low && v <= high }
numbers <- function(one) { force(one); function(v) (is.numeric(v) || inherits(v, "Date")) && length(v) > 0 && all(vapply(v, one, NA)) }
flag <- function(v) is.logical(v) && length(v) == 1 && !is.na(v)
or_null <- function(takes) { force(takes); function(v) is.null(v) || takes(v) }
among <- function(...) { all <- c(...); function(v) is.character(v) && length(v) == 1 && v %in% all }
some_of <- function(...) { all <- c(...); function(v) is.character(v) && length(v) > 0 && all(v %in% all) }
none <- function(v) FALSE
without_effect <- function(v) TRUE # documented as an argument for other models or settings than those of CALLS
ROWS <- 60L
CORPUS_X <- NULL # the data of CALLS, made by corpus_models()
of_rows <- function(one) { force(one); function(v) is.atomic(v) && !is.null(v) && length(v) == ROWS && one(v) }
new_rows_ok <- function(v) is.data.frame(v) && nrow(v) > 0 && all(names(CORPUS_X) %in% names(v)) && !any(vapply(v, is.list, NA))
conf_level <- number(0, 1)
folds <- or_null(function(v) is.integer(v) && length(v) == ROWS && !anyNA(v) && length(unique(v)) > 1)

# By the name of the argument, or as function$argument. The functions are so consistent that few need the second
DOMAINS <- list(
  num_trees = whole(1), num_burn_in = whole(0), num_samples = or_null(whole(1)), num_iterations_after_burn_in = whole(1), alpha = number(0, 1), beta = function(v) one_number(v) && v >= 0 && v < Inf, k = positive, q = below_one, nu = positive,
  prob_rule_class = or_null(number(0, 1)), mh_prob_steps = function(v) numbers(positive)(v) && length(v) == 3, debug_log = flag, run_in_sample = flag, s_sq_y = among("mse", "mse_df", "var"), summarize_posterior_via = among("mean", "median", "mode"), sig_sq_est = or_null(positive),
  print_tree_illustrations = flag, cov_prior_vec = or_null(function(v) numbers(positive)(v) && length(v) == 6), interaction_constraints = or_null(function(v) is.list(v) && length(v) > 0 && all(unlist(v) %in% 1:4)), use_missing_data = flag,
  missing_indicators = flag, impute_for_lm = flag, mem_cache_for_speed = flag, flush_indices_to_save_RAM = flag, serialize = flag, seed = or_null(whole(-.Machine$integer.max)), use_xoshiro = flag, verbose = flag,
  num_chains = or_null(whole(1)), dispersed_starts = flag, thin = whole(1), num_cuts = or_null(whole(1, 1e6)), change_any_node = flag, sample_k = or_null(flag), num_warm_start = whole(0, 10), sparse = flag,
  factor_orders = whole(0), linear_covariates = or_null(some_of("x1", "x2", "x3")), random_intercepts = or_null(among("g")), censored = or_null(of_rows(function(v) is.logical(v) && !anyNA(v) && !all(v))),
  y_upper = or_null(none), heteroskedastic = flag, num_variance_trees = whole(1), variance_prior_sd = positive, ordinal_link = among("probit", "cloglog"),
  multiclass_method = among("probit_independent", "probit", "logit", "sequential"), class_order = without_effect, reference_class = without_effect, keep_leaf_y_avg = flag, response_transform = among("none", "log"),
  quantile = or_null(below_one), nonparametric_errors = flag, error_prior = or_null(function(v) identical(v, list())), soft_splits = flag, wait = flag,
  X = function(v) is.data.frame(v) && nrow(v) == ROWS && ncol(v) > 0 && !anyNA(v) && !any(vapply(v, is.list, NA)), Xy = or_null(none),
  y = of_rows(function(v) is.numeric(v) && all(is.finite(v)) && length(unique(v)) > 1 || is.factor(v) && !anyNA(v) && nlevels(v) > 1),
  num_trees_cvs = numbers(whole(1)), k_cvs = or_null(numbers(positive)), nu_q_cvs = or_null(none), k_folds = function(v) whole(2, ROWS)(v) || identical(v, Inf), folds_vec = folds, loss_function = among("rmse", "log_density", "Brier", "Log", "misclassification"),
  alpha_cvs = or_null(numbers(below_one)), search = among("grid", "random", "halving", "bayesopt"), search_budget = or_null(whole(1)), cv_chain_share = function(v) one_number(v) && v > 0 && v <= 1, share_models = flag,
  num_cuts_cvs = or_null(function(v) { v <- as.list(v); length(v) > 0 && all(vapply(v, or_null(whole(1, 1e6)), NA)) }), sample_k_cvs = or_null(function(v) is.logical(v) && length(v) > 0 && !anyNA(v)),
  sparse_cvs = or_null(function(v) is.logical(v) && length(v) > 0 && !anyNA(v)), heteroskedastic_cvs = or_null(function(v) is.logical(v) && length(v) > 0 && !anyNA(v)),
  new_data = new_rows_ok, type = among("prob", "class"), keep_in_memory = flag, conf_level = conf_level, num_draws_per_row = or_null(whole(1)),
  new_y = function(v) is.numeric(v) && length(v) == ROWS && !anyNA(v) && all(is.finite(v)), plot = flag, R = whole(1), times = or_null(numbers(function(v) v >= 0 && v < Inf)), log_scale = flag,
  rmst_horizon = or_null(number(0)), keep_draws = flag, treatment = of_rows(function(v) (is.numeric(v) || is.logical(v)) && all(v %in% 0:1) && length(unique(v)) == 2), propensity = or_null(of_rows(function(v) is.numeric(v) && all(v > 0 & v < 1))),
  new_propensity = or_null(of_rows(function(v) is.numeric(v) && all(v > 0 & v < 1))), num_effect_trees = whole(1), effect_alpha = number(0, 1), effect_beta = function(v) one_number(v) && v >= 0 && v < Inf, effect_k = positive, impute = flag, event_level = or_null(none),
  overlap_rule = among("sd", "chisq", "none"), overlap_cut = or_null(number(0)), exclude_flagged = flag, method = among("s_learner", "t_learner", "x_learner", "dr_learner"), sparse_covariates_only = flag,
  time = of_rows(function(v) is.numeric(v) && all(v > 0 & v < Inf)), event = of_rows(function(v) (is.numeric(v) || is.logical(v)) && all(v %in% 0:1) && any(v == 1)), num_time_points = or_null(whole(1)),
  num_rows = whole(0), rows = or_null(numbers(whole(1, ROWS))), rhat_threshold = function(v) one_number(v) && v >= 1, geweke_frac1 = below_one, geweke_frac2 = below_one, geweke_z_threshold = function(v) one_number(v) && v >= 0 && v < Inf,
  family = among("poisson", "negative_binomial"), exposure = or_null(of_rows(function(v) is.numeric(v) && all(v > 0 & v < Inf))), prior_sd = or_null(positive), dispersion_prior = function(v) numbers(positive)(v) && length(v) == 2,
  new_data_1 = new_rows_ok, new_data_0 = new_rows_ok, log_transform = flag, file = function(v) identical(v, "a"), y_levels = without_effect,
  convergence = flag, draws = flag, time_delay_in_seconds = or_null(function(v) one_number(v) && v >= 0.1 && v < Inf),
  tests = none, residuals = among("in_sample", "out_of_fold", "cross_validated"), num_permutations = whole(1), hetero_plot = among("yhats", "ys"), order = or_null(of_rows(function(v) is.numeric(v) && !anyNA(v))), groups = or_null(none), coordinates = or_null(none),
  max_lag = or_null(whole(1, ROWS - 1)), k_neighbors = whole(1, ROWS - 1), bart_permutations = whole(0), new_exposure = without_effect, new_y_upper = without_effect, num_bins = whole(2), estimand = among("ATE", "ATT", "ATC"),
  statistics = or_null(is.function), predictions = among("in_sample", "out_of_fold"), num_draws = whole(1), new_time = or_null(none), new_event = or_null(none), num_groups = whole(1), search_in = or_null(none),
  max_depth = whole(1), min_size = or_null(whole(1)), num_sign_flips = whole(1), covariates = or_null(function(v) numbers(whole(1, 4))(v)), stop_alpha = or_null(number(0, 1)), data = function(v) is.data.frame(v) && !any(vapply(v, is.list, NA)),
  g = whole(1, 30), grid = or_null(numbers(is.finite)), regression_kludge = flag, after_burn_in = flag, plot_hist = flag, plot_sigma = flag, num_replicates = whole(1),
  num_var_plot = function(v) one_number(v) && v >= 1, cut_bottom = or_null(number(0)), bottom_margin = number(0), lin_mod = or_null(none), j = function(v) whole(1, 4)(v) || among("x1", "x2", "x3", "g")(v),
  levs = function(v) numbers(number(0, 1))(v), prop_data = function(v) one_number(v) && v > 0 && v <= 1, plots = none, credible_intervals = flag, prediction_intervals = flag, in_sample = flag, holdout_share = below_one, num_trees_final = whole(1),
  end_time = of_rows(function(v) is.numeric(v) && all(v > 0 & v < Inf)), event_times = none,
  "get_var_counts_over_chain$type" = among("splits", "trees"), "get_var_props_over_chain$type" = among("splits", "trees"), "investigate_var_importance$type" = among("splits", "trees"),
  "bart_machine_causal$treatment" = of_rows(function(v) length(unique(v)) == 2 && (is.factor(v) || all(v %in% 0:1))),
  "bart_machine_causal$propensity" = function(v) flag(v) || of_rows(function(v) is.numeric(v) && all(v > 0 & v < 1))(v), "bart_machine_hazard_ratio$event" = function(v) identical(v, 1) || identical(v, 1L),
  "bart_machine_count$y" = of_rows(function(v) is.numeric(v) && all(v >= 0 & v < Inf & v == round(v)) && any(v > 0)), "bart_machine_hurdle$y" = of_rows(function(v) is.numeric(v) && all(v >= 0 & v < Inf) && any(v == 0) && any(v > 0)),
  "bart_machine_bcf$y" = of_rows(function(v) is.numeric(v) && all(is.finite(v)) && length(unique(v)) > 1), "check_assumption_independence$tests" = is.null, "k_fold_cv$loss_function" = or_null(among("rmse", "log_density")), "rmse_by_num_trees$num_trees" = numbers(whole(1)),
  "bcf_effects$new_data" = or_null(new_rows_ok), "get_projection_weights$new_data" = or_null(new_rows_ok), "node_prediction_training_data_indices$new_data" = or_null(new_rows_ok),
  "bart_machine_competing_risks$event" = of_rows(function(v) is.numeric(v) && all(v %in% 0:2) && any(v == 1)), "bart_machine_load$prob_rule_class" = number(0, 1),
  "bartMachine$prob_rule_class" = number(0, 1), "bartMachineCV$prob_rule_class" = number(0, 1), "k_fold_cv$prob_rule_class" = number(0, 1), "k_fold_cv$wait" = function(v) !isFALSE(v),
  "predict.bartMachineCount$exposure" = or_null(function(v) numbers(positive)(v) && length(v) %in% c(1, ROWS)), "predict.bartMachineRecurrent$event_times" = is.list, "bart_machine_recurrent$event_times" = is.list,
  "bart_machine_aft_survival$times" = numbers(function(v) v >= 0 && v < Inf), "predict.bartMachineCausal$new_propensity" = without_effect,
  "check_posterior_predictive$k_folds" = without_effect, "check_posterior_predictive$folds_vec" = without_effect, "check_assumption_homoskedasticity$k_folds" = without_effect,
  "check_calibration$new_data" = is.null, "check_survival_predictions$new_data" = is.null, "check_systematic_error_regions$new_data" = is.null, "log_predictive_density$new_data" = is.null,
  "plot_y_vs_yhat$new_data" = is.null, "check_calibration$new_y" = is.null, "check_systematic_error_regions$new_y" = is.null, "log_predictive_density$new_y" = is.null, "plot_y_vs_yhat$new_y" = is.null)
# model arguments take only their model
for (name in c("bart_machine", "object", "build")) DOMAINS[[name]] <- none

# ---- the calls ---------------------------------------------------------------------------------------------------------------------------------

LITTLE_FIT <- list(num_trees = 5, num_burn_in = 10, num_samples = 20, num_chains = 1, seed = 1)
corpus_models <- local({
  made <- new.env()
  function(name) { # fitted once in a process
    if (is.null(made$X)) {
      set.seed(1)
      made$X <- CORPUS_X <<- plain_X(ROWS)
      made$y <- signal_of(made$X)
    }
    X <- made$X
    y <- made$y
    if (name %in% c("X", "y")) return(made[[name]])
    if (is.null(made[[name]])) made[[name]] <- switch(name,
      bart = do.call(bartMachine, c(list(X = X, y = y, verbose = FALSE), LITTLE_FIT)),
      binary = do.call(bartMachine, c(list(X = X, y = classes_of(y, 2), verbose = FALSE), LITTLE_FIT)),
      hetero = do.call(bartMachine, c(list(X = X, y = y, heteroskedastic = TRUE, verbose = FALSE), LITTLE_FIT)),
      ordinal = do.call(bartMachine, c(list(X = X, y = factor(classes_of(y, 3), ordered = TRUE), verbose = FALSE), LITTLE_FIT)),
      dpm = do.call(bartMachine, c(list(X = X, y = y, nonparametric_errors = TRUE, verbose = FALSE), LITTLE_FIT)),
      linear = do.call(bartMachine, c(list(X = X, y = y, linear_covariates = "x1", verbose = FALSE), LITTLE_FIT)),
      censored = do.call(bartMachine, c(list(X = X, y = y, censored = rep(c(TRUE, FALSE, FALSE), 20), verbose = FALSE), LITTLE_FIT)),
      survival = do.call(bart_machine_survival, c(list(X = X, time = times_of(y), event = rep(c(1, 1, 0), 20)), LITTLE_FIT)),
      recurrent = do.call(bart_machine_recurrent, c(list(X = X, event_times = lapply(times_of(y), function(t) seq_len(t %/% 2)), end_time = times_of(y)), LITTLE_FIT)),
      count = do.call(bart_machine_count, c(list(X = X, y = round(3 * rank(y) / ROWS), exposure = rep(1:2, 30)), LITTLE_FIT)),
      hurdle = do.call(bart_machine_hurdle, c(list(X = X, y = flag_of(y) * rank(y)), LITTLE_FIT)),
      causal = do.call(bart_machine_causal, c(list(X = X, treatment = rep(0:1, 30), y = y), LITTLE_FIT)),
      bcf = do.call(bart_machine_bcf, c(list(X = X, treatment = rep(0:1, 30), y = y, num_effect_trees = 5, verbose = FALSE), LITTLE_FIT)),
      array = bartMachineArr(corpus_models("bart"), R = 2),
      build = { b <- do.call(bartMachine, c(list(X = X, y = y, verbose = FALSE, wait = FALSE), LITTLE_FIT)); bart_machine_wait(b); b },
      file = { f <- tempfile(); bart_machine_save(corpus_models("bart"), f); f },
      export = { f <- tempfile(); bart_machine_export(corpus_models("bart"), f); f })
    made[[name]]
  }
})

QUIET <- list(verbose = FALSE)
with_data <- function(...) function(M) c(list(X = M("X")), list(...), LITTLE_FIT)
fitted_call <- function(...) { more <- list(...); function(M) c(list(M("X"), M("y")), more) }
of_model <- function(model = "bart", new_data = FALSE, ...) { more <- list(...); function(M) c(list(M(model)), if (new_data) list(new_data = M("X")), more) }
# The arguments with which each function works. A first argument without a name is the model
CALLS <- list(
  bartMachine = function(M) c(list(X = M("X"), y = M("y"), verbose = FALSE), LITTLE_FIT),
  bartMachineCV = function(M) c(list(X = M("X"), y = M("y"), num_trees_cvs = c(3, 5), k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), k_folds = 2), LITTLE_FIT[-1]),
  k_fold_cv = function(M) c(list(X = M("X"), y = M("y"), k_folds = 2), LITTLE_FIT),
  bart_machine_survival = function(M) c(list(X = M("X"), time = times_of(M("y")), event = rep(c(1, 1, 0), 20)), LITTLE_FIT),
  bart_machine_competing_risks = function(M) c(list(X = M("X"), time = times_of(M("y")), event = rep(c(1, 2, 0), 20)), LITTLE_FIT),
  bart_machine_recurrent = function(M) c(list(X = M("X"), event_times = lapply(times_of(M("y")), function(t) seq_len(t %/% 2)), end_time = times_of(M("y"))), LITTLE_FIT),
  bart_machine_count = function(M) c(list(X = M("X"), y = round(3 * rank(M("y")) / ROWS), exposure = rep(1:2, 30)), LITTLE_FIT),
  bart_machine_hurdle = function(M) c(list(X = M("X"), y = flag_of(M("y")) * rank(M("y"))), LITTLE_FIT),
  bart_machine_causal = function(M) c(list(X = M("X"), treatment = rep(0:1, 30), y = M("y")), LITTLE_FIT),
  bart_machine_bcf = function(M) c(list(X = M("X"), treatment = rep(0:1, 30), y = M("y"), num_effect_trees = 5, verbose = FALSE), LITTLE_FIT),
  predict.bartMachine = of_model("bart", TRUE, verbose = FALSE), predict.bartMachineSurvival = of_model("survival", TRUE), predict.bartMachineCount = of_model("count", TRUE, exposure = 1),
  predict.bartMachineRecurrent = function(M) list(M("recurrent"), new_data = M("X"), event_times = lapply(1:ROWS, function(i) 1), end_time = rep(3, ROWS)),
  predict.bartMachineHurdle = of_model("hurdle", TRUE), predict.bartMachineCausal = of_model("causal", TRUE), bcf_effects = of_model("bcf", TRUE),
  calc_credible_intervals = of_model("bart", TRUE), calc_prediction_intervals = of_model("bart", TRUE), bart_machine_get_posterior = of_model("bart", TRUE, verbose = FALSE),
  bart_machine_get_sd_posterior = of_model("hetero", TRUE), bart_predict_for_test_data = function(M) list(M("bart"), new_data = M("X"), new_y = M("y"), verbose = FALSE),
  bartMachineArr = of_model("bart", R = 2), predict_bartMachineArr = of_model("array", TRUE), bart_machine_aft_survival = of_model("censored", TRUE, times = c(1, 2)),
  bart_machine_hazard_ratio = function(M) list(M("survival"), new_data_1 = M("X"), new_data_0 = M("X")), bart_machine_convergence_diagnostics = of_model(verbose = FALSE),
  plot_convergence_diagnostics = of_model(verbose = FALSE), get_var_counts_over_chain = of_model(), get_var_props_over_chain = of_model(), get_sigsqs = of_model(verbose = FALSE),
  investigate_var_importance = of_model(num_replicates = 2, num_trees = 5, verbose = FALSE), interaction_investigator = of_model(num_replicates = 2, num_trees = 5, verbose = FALSE),
  pd_plot = of_model(j = 1, levs = c(0.2, 0.8), verbose = FALSE), plot_y_vs_yhat = of_model(verbose = FALSE), check_assumption_error_normality = of_model(),
  check_assumption_homoskedasticity = of_model(num_permutations = 3, num_trees = 5, seed = 1), check_assumption_independence = of_model(order = ROWS:1, num_permutations = 9, bart_permutations = 3, num_trees = 5, seed = 1),
  check_calibration = of_model(k_folds = 2, seed = 1), check_posterior_predictive = of_model(num_draws = 20, seed = 1), check_systematic_error_regions = of_model(num_sign_flips = 9, k_folds = 2, seed = 1),
  check_extrapolation = of_model("bart", TRUE), check_survival_predictions = of_model("survival", k_folds = 2, seed = 1), check_causal_assumptions = of_model("causal", k_folds = 2, seed = 1),
  cov_importance_test = of_model(covariates = 1, num_permutations = 3, verbose = FALSE), linearity_test = function(M) c(list(X = M("X"), y = M("y"), num_permutations = 3, verbose = FALSE), LITTLE_FIT),
  var_selection_by_permute = of_model(num_replicates = 2, num_permutations = 3, num_trees = 5, verbose = FALSE),
  var_selection_by_permute_cv = of_model(k_folds = 2, num_replicates = 1, num_permutations = 3, num_trees = 5, num_trees_final = 5, verbose = FALSE),
  rmse_by_num_trees = of_model(num_trees = c(2, 5), num_replicates = 1, verbose = FALSE), log_predictive_density = of_model(k_folds = 2, seed = 1), extract_raw_node_data = of_model(g = 1),
  node_prediction_training_data_indices = of_model(), get_projection_weights = of_model(), get_error_density = of_model("dpm"), get_cutpoints = of_model("ordinal"), get_linear_part = of_model("linear"),
  dummify_data = function(M) list(data = M("X")), bart_machine_save = function(M) list(M("bart"), file = tempfile()), bart_machine_load = function(M) list(file = M("file")),
  bart_machine_export = function(M) list(M("bart"), file = tempfile()), bart_machine_import = function(M) list(file = M("export")), bart_machine_upgrade = of_model(),
  bart_machine_progress = of_model("build", verbose = FALSE), bart_machine_watch = of_model("build", time_delay_in_seconds = NULL, verbose = FALSE), bart_machine_stop = of_model("build", verbose = FALSE),
  bart_machine_wait = of_model("build"), set_bart_machine_num_cores = function(M) list(num_cores = 2, verbose = FALSE))
DOMAINS$num_cores <- whole(1)
# what does not change a result says so in its documentation: ... of a predict method is ignored, as other packages pass their own arguments through it
IGNORES_UNKNOWN <- c("predict.bartMachine", "predict.bartMachineSurvival", "predict.bartMachineCount", "predict.bartMachineRecurrent", "predict.bartMachineHurdle", "predict.bartMachineCausal")

function_named <- function(name) get(name, envir = asNamespace("bartMachine"))
arguments_of_function <- function(name) {
  own <- setdiff(names(formals(function_named(name))), "...")
  passed <- if (name %in% c("bart_machine_survival", "bart_machine_competing_risks", "bart_machine_recurrent", "bart_machine_count", "bart_machine_hurdle", "bart_machine_causal")) bartMachine:::WRAPPER_FIT_ARGUMENTS else
    if (name %in% c("bartMachineCV", "k_fold_cv")) setdiff(names(formals(bartMachine)), c("...", "num_iterations_after_burn_in", "num_trees"[name == "bartMachineCV"]))
  c(unique(c(own, passed)), "no_such_argument")
}

SUITES$arguments <- list(
  cases = function(seed) {
    cases <- do.call(rbind, lapply(names(CALLS), function(f) data.frame(dataset = f, model = arguments_of_function(f))))
    cases <- cases[!(startsWith(cases$dataset, "predict.") & cases$model == "object"), ] # a method is called for its class only
    exported <- setdiff(grep("^(set_|mcp_|build_|bart_machine_(gpu|build_info|num_cores))", getNamespaceExports("bartMachine"), invert = TRUE, value = TRUE), names(CALLS))
    if (length(exported)) stop("functions without a call in CALLS: ", paste(exported, collapse = ", "))
    unknown <- setdiff(cases$model, c(names(DOMAINS), "no_such_argument"))
    if (length(unknown)) stop("arguments without a domain in DOMAINS: ", paste(unknown, collapse = ", "))
    cbind(id = seq_len(nrow(cases)), cases, options = "")
  },
  run = function(case, note) {
    f <- case$dataset
    argument <- case$model
    args <- CALLS[[f]](corpus_models)
    invisible(corpus_models("X"))
    at <- if (argument %in% names(args)) argument else if (!is.null(names(args)) && names(args)[1] != "" || argument != names(formals(function_named(f)))[1]) argument else 1L
    takes <- if (argument == "no_such_argument") none else if (is.null(DOMAINS[[paste0(f, "$", argument)]])) DOMAINS[[argument]] else DOMAINS[[paste0(f, "$", argument)]]
    valid <- if (is.character(at) && !at %in% names(args)) NULL else args[[at]]
    values <- if (argument == "no_such_argument") list(number = 1) else c(VALUES, if (is.numeric(at) || inherits(valid, "bartMachine")) list(linear_model = stats::lm(y ~ x1, cbind(corpus_models("X"), y = corpus_models("y")))) else versions_of(valid))
    set_bart_machine_num_cores(2, verbose = FALSE)
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    call_it <- function(args) utils::capture.output(r <- do.call(f, args, quote = TRUE, envir = asNamespace("bartMachine")))
    step <- stepper(note)
    if (case$model == arguments_of_function(f)[1]) if (step("valid", call_it(args)) == "refused") note("valid", "refused_plain", "the call of the corpus is refused")
    for (name in names(values)) {
      value <- values[[name]]
      if (isTRUE(tryCatch(takes(value), error = function(e) FALSE, warning = function(w) FALSE))) next
      wrong <- args
      wrong[at] <- list(value)
      step(name, {
        said <- NULL
        withCallingHandlers(call_it(wrong), warning = function(w) said <<- conditionMessage(w))
        if (is.null(said) && !(argument == "no_such_argument" && f %in% IGNORES_UNKNOWN)) failure("accepted", f, "(", argument, " = <", name, ">)")
      })
    }
  })
