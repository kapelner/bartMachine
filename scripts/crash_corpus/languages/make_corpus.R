# Writes the crash corpus of the other languages: the data sets of ../data.R, every kind of model, the options of ../crash_corpus.R's plan, and what R's
# bartMachine makes of each case. README.md in this folder has the format of the files.
#
#   Rscript scripts/crash_corpus/languages/make_corpus.R OUT_DIR [--seed N] [--cores N] [--datasets A,B] [--models A,B]
#
# Writes OUT_DIR/data/<data set>.txt, OUT_DIR/cases.txt, OUT_DIR/analyses.txt and OUT_DIR/expected.txt.
arguments <- commandArgs(trailingOnly = TRUE)
option <- function(name, default = NULL) { at <- match(paste0("--", name), arguments); if (is.na(at)) default else arguments[at + 1L] }
out <- arguments[1]
seed <- as.integer(option("seed", "1"))
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
source(file.path(dirname(here), "openml.R"), encoding = "UTF-8")
source(file.path(dirname(here), "data.R"), encoding = "UTF-8")
source(file.path(dirname(here), "models.R"), encoding = "UTF-8")
suppressMessages(library(bartMachine))

# ---- the data sets, as every language can have them: columns of numbers and factors, whose levels are those of some row, sorted by their bytes ----

NOT_FOR_LANGUAGES <- c("types", "matrix_column", "list_column", "missing_as_level", "unused_levels", "ordered_factor", "row_names", "duplicated_names",
  # only R has these types and names, or the lines of the files cannot hold them
  "complex_column", "raw_column", "nested_data_frame", "factor_in_data_frame", "one_column_matrix", "time_series_column", "as_is_column", "classed_numbers", "named_column", "time_as_list",
  "classed_data_frame", "named_response", "matrix_response", "empty_name", "missing_name", "factor_all_missing", "names_with_breaks", "levels_with_breaks", "many_rows")
portable <- function(X) {
  X[] <- lapply(X, function(column) {
    if ((is.factor(column) || is.character(column)) && !all(is.na(column))) { # without any value, a column has no type in some languages: numbers here
      column <- enc2utf8(as.character(column))
      factor(column, levels = sort(unique(column), method = "radix"))
    } else if (is.character(column) || is.factor(column)) rep(NA_real_, length(column)) else as.numeric(column)
  })
  rownames(X) <- NULL
  X
}

# Rows for prediction: five of the training data, and five such as nobody wanted (numbers far outside, a level that training did not have, missing values)
new_rows <- function(X, missing, complete) {
  rows <- unique(round(seq(1, nrow(X), length.out = min(5, nrow(X)))))
  odd <- X[rows, , drop = FALSE]
  for (j in seq_along(odd)) {
    column <- odd[[j]]
    k <- length(column)
    if (is.factor(column)) column <- factor(replace(as.character(column), 1, "never seen"), levels = sort(c(levels(column), "never seen"), method = "radix"))
    else if (is.finite(column[k]) && abs(column[k]) < 1e100) column[k] <- 1e6 * (1 + abs(column[k]))
    if (missing && !names(X)[j] %in% complete) column[1 + j %% k] <- NA
    odd[[j]] <- column
  }
  list(rows = rows, training = X[rows, , drop = FALSE], odd = odd)
}

# ---- the models: the function in R and in every language (R's names in its case style), its arguments, and R's predictions by the languages' names ----

codes <- function(y, k) structure(as.integer(classes_of(y, k)) - 1L, levels = LETTERS[1:k])
as_class <- function(code, ...) factor(attr(code, "levels")[code + 1L], levels = attr(code, "levels"), ...)
bart <- function(fun, arguments, call = function(X, a) do.call(bartMachine, c(list(X = X), a))) list(fun = fun, arguments = arguments, call = call)
with_y <- function(name, make, ...) bart(name, function(X, y) list(y = y), function(X, a) { a$y <- make(a$y); do.call(bartMachine, c(list(X = X), list(...), a)) })
CASES <- list(
  regression = bart("bart_machine", function(X, y) list(y = y)),
  binary = bart("bart_machine", function(X, y) list(y = codes(y, 2)), function(X, a) { a$y <- as_class(a$y); do.call(bartMachine, c(list(X = X), a)) }),
  rare_class = bart("bart_machine", function(X, y) list(y = structure(as.integer(rank(y, ties.method = "first") <= max(1, length(y) %/% 50)), levels = c("A", "B"))),
    function(X, a) { a$y <- as_class(a$y); do.call(bartMachine, c(list(X = X), a)) }),
  log_response = bart("bart_machine_extended", function(X, y) list(y = (y - min(y)) / max(diff(range(y)), 1e-300) + 0.01, response_transform = "log")),
  quantile = bart("bart_machine_extended", function(X, y) list(y = y, quantile = 0.9)),
  nonparametric_errors = bart("bart_machine_extended", function(X, y) list(y = y, nonparametric_errors = TRUE)),
  heteroskedastic = bart("bart_machine_extended", function(X, y) list(y = y, heteroskedastic = TRUE)),
  censored = bart("bart_machine_extended", function(X, y) list(y = y, censored = seq_along(y) %% 2 == 0)),
  linear_and_groups = bart("bart_machine_extended", function(X, y) Filter(Negate(is.null), list(y = y, linear_covariates = first_numeric(X), random_intercepts = first_factor(X)))),
  ordinal = bart("bart_machine_ordinal", function(X, y) list(y = codes(y, 3)), function(X, a) { a$y <- as_class(a$y, ordered = TRUE); do.call(bartMachine, c(list(X = X), a)) }),
  ordinal_cloglog = bart("bart_machine_ordinal", function(X, y) list(y = codes(y, 3), ordinal_link = "cloglog"),
    function(X, a) { a$y <- as_class(a$y, ordered = TRUE); do.call(bartMachine, c(list(X = X), a)) }),
  cv = bart("bart_machine_cv", function(X, y) list(y = y, num_trees_cvs = c(5L, 10L), k_cvs = 2, nu_cvs = 3, q_cvs = 0.9, folds_vec = (seq_along(y) - 1L) %% 2L),
    function(X, a) {
      a$folds_vec <- a$folds_vec + 1L # the languages count from 0
      a$nu_q_cvs <- list(c(a$nu_cvs, a$q_cvs))
      do.call(bartMachineCV, c(list(X = X), a[setdiff(names(a), c("nu_cvs", "q_cvs"))]))
    }),
  poisson = bart("bart_machine_count", function(X, y) list(y = counts_of(y)), function(X, a) do.call(bart_machine_count, c(list(X = X), a))),
  negative_binomial = bart("bart_machine_count", function(X, y) list(y = counts_of(y), family = "negative_binomial", exposure = seq_along(y) / length(y)),
    function(X, a) do.call(bart_machine_count, c(list(X = X), a))),
  hurdle = bart("bart_machine_hurdle", function(X, y) list(y = flag_of(y) * (1 + rank(y) / length(y))), function(X, a) do.call(bart_machine_hurdle, c(list(X = X), a))),
  survival = bart("bart_machine_survival", function(X, y) list(time = times_of(y), event = noisy_flag_of(y)),
    function(X, a) { a$event <- a$event == 1; do.call(bart_machine_survival, c(list(X = X), a)) }),
  competing_risks = bart("bart_machine_competing_risks", function(X, y) list(time = times_of(y), event = rep(c(1L, 2L, 0L), length.out = length(y))),
    function(X, a) do.call(bart_machine_competing_risks, c(list(X = X), a))),
  recurrent = bart("bart_machine_recurrent", function(X, y) { end <- times_of(y); list(event_times = lapply(end, function(t) as.numeric(which(stats::runif(t) < 0.4))), end_time = end) },
    function(X, a) do.call(bart_machine_recurrent, c(list(X = X), a))),
  causal = bart("bart_machine_causal", function(X, y) list(treatment = noisy_flag_of(y), y = y), function(X, a) do.call(bart_machine_causal, c(list(X = X), a))),
  bcf = bart("bart_machine_bcf", function(X, y) list(treatment = noisy_flag_of(y), y = y, num_effect_trees = 5L), function(X, a) do.call(bart_machine_bcf, c(list(X = X), a)))
)
for (method in c("probit_independent", "probit", "logit", "sequential")) local({
  m <- method
  CASES[[paste0("multiclass_", m)]] <<- bart("bart_machine_multiclass", function(X, y) list(y = codes(y, 3), multiclass_method = m),
    function(X, a) { a$y <- as_class(a$y); do.call(bartMachine, c(list(X = X), a)) })
})
# the options that all languages have and R's function of the model takes, as in ../models.R
PLANNED <- c(probit_independent = "multiclass", probit = "multiclass_probit", logit = "multiclass_logit", sequential = "multiclass_sequential")
model_of_plan <- function(name) { m <- sub("^multiclass_", "", name); if (m %in% names(PLANNED) && startsWith(name, "multiclass_")) PLANNED[[m]] else name }
NOT_IN_LANGUAGES <- c("run_in_sample", "impute_for_lm", "use_xoshiro", "flush_indices_to_save_RAM", "mem_cache_for_speed", "keep_leaf_y_avg")

row_major <- function(m) as.vector(t(m))
# R's predictions, each a vector: what belongs to the first row first. NULL results are left out
predictions_of <- function(name, m, X, rows, a) {
  fun <- CASES[[name]]$fun
  quietly <- function(...) predict(m, X, verbose = FALSE, ...)
  interval <- function(f) { ci <- f(m, X); list(ci[, 1], ci[, 2]) }
  out <- switch(fun,
    bart_machine_multiclass = list(mean = row_major(quietly())),
    bart_machine_ordinal = list(class_probs = row_major(quietly(type = "prob"))),
    bart_machine_count = { s <- predict(m, X, exposure = if (!is.null(a$exposure)) rep(1, nrow(X)))$summary
      list(mean = s$y_hat, lower = s$ci_lower, upper = s$ci_upper, pi_lower = s$pi_lower, pi_upper = s$pi_upper, prob_zero = s$prob_zero) },
    bart_machine_hurdle = { s <- predict(m, X)$summary; list(mean = s$y_hat, lower = s$ci_lower, upper = s$ci_upper, pi_lower = s$pi_lower, pi_upper = s$pi_upper) },
    bart_machine_survival = { p <- predict(m, X); list(survival_mean = row_major(p$survival), survival_lower = row_major(p$survival_lower), survival_upper = row_major(p$survival_upper)) },
    bart_machine_competing_risks = { p <- predict(m, X); list(survival_mean = row_major(p$survival), incidence_mean = unlist(lapply(1:2, function(e) row_major(matrix(p$incidence[, , e], nrow(X)))))) },
    bart_machine_recurrent = { e <- predict(m, X, event_times = a$event_times[rows], end_time = a$end_time[rows])$expected_events
      list(expected_mean = e$estimate) },
    bart_machine_causal = { p <- predict(m, X); list(cate_mean = p$cate$estimate, mu_0 = p$mu_0, mu_1 = p$mu_1) },
    bart_machine_bcf = { e <- bcf_effects(m, X); list(cate_mean = e$cate, cate_lower = unname(e$intervals[, 1]), cate_upper = unname(e$intervals[, 2])) },
    { ci <- interval(calc_credible_intervals)
      c(list(mean = quietly(), lower = ci[[1]], upper = ci[[2]]),
        if (identical(m$pred_type, "regression") && name != "quantile") stats::setNames(interval(calc_prediction_intervals), c("prediction_lower", "prediction_upper"))) })
  lapply(out, function(v) { v <- as.numeric(v); if (length(v) == 0) stop("no numbers of ", name); v })
}

# ---- the analysis functions, by R's names: ANALYSES_PER_CASE of them for each model of bart_machine, whose numbers every language must give too --------

# Each is called with the model, its predictors, the response as bart_machine has it, the tables of new rows, and what follows its name in the line of the case; the other arguments are in README.md
ANALYSES_PER_CASE <- 4L
of_columns <- function(d, columns = names(d)) { d <- d[intersect(columns, names(d))]; d[vapply(d, function(v) is.numeric(v) || is.logical(v), NA)] }
of_features <- function(m, v) v[m$training_data_features_with_missing_features]
NO_REGRESSION_ONLY <- c("get_sigsqs", "check_assumption_homoskedasticity", "check_assumption_independence", "check_assumption_error_normality", "check_posterior_predictive", "linearity_test", "rmse_by_num_trees")
ANALYSES <- list(
  get_var_counts_over_chain = function(m, ...) list(splits = get_var_counts_over_chain(m), trees = get_var_counts_over_chain(m, "trees")),
  get_var_props_over_chain = function(m, ...) list(splits = get_var_props_over_chain(m), trees = get_var_props_over_chain(m, "trees")),
  get_sigsqs = function(m, ...) list(sigsqs = get_sigsqs(m, verbose = FALSE)),
  bart_machine_convergence_diagnostics = function(m, ...) { d <- bart_machine_convergence_diagnostics(m, num_rows = 5, verbose = FALSE); c(of_columns(d$diagnostics, c("rhat", "ess_bulk", "ess_tail", "geweke_z_max")), max_rhat = d$max_rhat) },
  check_assumption_homoskedasticity = function(m, ...) { t <- check_assumption_homoskedasticity(m, num_permutations = 3, num_trees = 5, seed = 1, plot = FALSE); c(of_columns(t, c("statistic", "p_value")), list(residuals = attr(t, "residuals"))) },
  check_assumption_independence = function(m, X, ...) of_columns(check_assumption_independence(m, order = rev(seq_len(nrow(X))), num_permutations = 9, bart_permutations = 3, num_trees = 5, seed = 1, plot = FALSE), c("statistic", "p_value")),
  check_assumption_error_normality = function(m, ...) of_columns(check_assumption_error_normality(m, plot = FALSE), c("statistic", "p_value")),
  check_calibration = function(m, ...) { t <- check_calibration(m, k_folds = 2, num_bins = 5, seed = 1, plot = FALSE); c(of_columns(t, c("statistic", "p_value")), Filter(Negate(is.null), list(folds = attr(t, "folds"), pit = attr(t, "pit"), p_hat = attr(t, "p_hat")))) },
  log_predictive_density = function(m, ...) { t <- log_predictive_density(m, k_folds = 2, seed = 1); c(of_columns(t, c("log_density", "se", "mean")), list(pointwise = attr(t, "pointwise"))) },
  check_posterior_predictive = function(m, ...) { t <- check_posterior_predictive(m, statistics = c("mean", "variance", "min", "max"), num_draws = 20, seed = 1, plot = FALSE); c(of_columns(t, c("observed", "mean", "lower", "upper", "p_value")), list(replicated = attr(t, "replicated"))) },
  check_systematic_error_regions = function(m, ...) { t <- check_systematic_error_regions(m, num_sign_flips = 9, k_folds = 2, seed = 1, plot = FALSE); c(of_columns(t, c("n", "mean_error", "lower", "upper", "statistic", "p_value", "share_of_mse")), list(errors = attr(t, "errors"))) },
  check_extrapolation = function(m, X, y, new, ...) { t <- check_extrapolation(m, new$odd, plot = FALSE); c(of_columns(t, c("dissimilarity", "flagged")), threshold = attr(t, "threshold")) },
  cov_importance_test = function(m, X, y, new, column, ...) { t <- cov_importance_test(m, column, num_permutations = 3, plot = FALSE, verbose = FALSE); list(fit = t$observed_error_estimate, permuted_fits = t$permutation_samples_of_error, p_value = t$pval) },
  linearity_test = function(m, X, y, new, fit, ...) { t <- do.call(linearity_test, c(list(X = X, y = y, num_permutations = 3, plot = FALSE, verbose = FALSE), fit)); list(fit = t$observed_error_estimate, permuted_fits = t$permutation_samples_of_error, p_value = t$pval) },
  k_fold_cv = function(m, X, y, new, fit, ...) { r <- do.call(k_fold_cv, c(list(X, y, k_folds = 2), fit)); c(list(predictions = if (is.null(r$phat)) r$y_hat else r$phat, folds = r$folds - 1), r[intersect(c("rmse", "L1_err", "brier_score", "log_loss"), names(r))]) },
  investigate_var_importance = function(m, ...) list(mean = of_features(m, investigate_var_importance(m, num_replicates = 2, num_trees = 5, plot = FALSE, verbose = FALSE)$avg_var_props)),
  interaction_investigator = function(m, ...) list(mean = interaction_investigator(m, num_replicates = 2, num_trees = 5, plot = FALSE, verbose = FALSE)$interaction_counts_avg),
  var_selection_by_permute = function(m, ...) { s <- var_selection_by_permute(m, num_replicates = 2, num_permutations = 3, num_trees = 5, plot = FALSE, verbose = FALSE); list(inclusion = of_features(m, s$var_true_props_avg)) },
  rmse_by_num_trees = function(m, ...) list(rmses = as.numeric(rmse_by_num_trees(m, num_trees = c(2, 5), num_replicates = 1, plot = FALSE, verbose = FALSE))),
  pd_plot = function(m, X, y, new, column, ...) list(averages = pd_plot(m, column, levs = c(0.1, 0.5, 0.9), verbose = FALSE)$bart_avg_predictions_by_quantile_by_gibbs),
  get_projection_weights = function(m, X, y, new, ...) list(weights = get_projection_weights(m, new$training)),
  tidy.bartMachine = function(m, ...) of_columns(generics::tidy(m), c("inclusion_proportion", "count")),
  glance.bartMachine = function(m, ...) of_columns(generics::glance(m)),
  bartMachineArr = function(m, X, y, new, ...) list(mean = predict_bartMachineArr(bartMachineArr(m, R = 2), new$training)))

# The line of analyses.txt: the case, the analysis, for two the first column of numbers, and for pd_plot its values (R takes quantiles, the other languages values)
analysis_line <- function(id, name, X) {
  column <- first_numeric(X)
  line(id, name, if (name %in% c("cov_importance_test", "pd_plot")) column, if (name == "pd_plot") number(unique(stats::quantile(X[[column]], c(0.1, 0.5, 0.9)))))
}
analyses_of <- function(m, X) {
  names <- names(ANALYSES)
  if (m$pred_type != "regression") names <- setdiff(names, NO_REGRESSION_ONLY)
  column <- first_numeric(X)
  if (is.null(column)) names <- setdiff(names, c("cov_importance_test", "pd_plot")) else if (length(unique(stats::quantile(X[[column]], c(0.1, 0.5, 0.9)))) < 2) names <- setdiff(names, "pd_plot")
  if (anyDuplicated(m$training_data_features_with_missing_features) || nrow(X) < 6 || nrow(X) > 400 || m$p > 60) character() else sample(names, ANALYSES_PER_CASE)
}

# ---- writing: lines of fields separated by tabs, without quotes ---------------------------------------------------------------------------------

number <- function(v) ifelse(is.nan(v) | is.na(v), "NaN", ifelse(is.infinite(v), ifelse(v > 0, "Inf", "-Inf"), sprintf("%.17g", v)))
line <- function(...) paste(c(...), collapse = "\t")
table_lines <- function(X, what) c(line(what, nrow(X)), vapply(seq_along(X), function(j) {
  column <- X[[j]]
  if (is.factor(column)) line("factor", names(X)[j], nlevels(column), levels(column), ifelse(is.na(column), -1L, as.integer(column) - 1L)) else line("number", names(X)[j], number(column))
}, ""))
VECTORS <- c("y", "time", "event", "treatment", "end_time", "exposure", "censored", "num_trees_cvs", "k_cvs", "nu_cvs", "q_cvs", "folds_vec", "cov_prior_vec", "mh_prob_steps") # also if they have one value
argument_lines <- function(a) unlist(lapply(names(a), function(name) {
  v <- a[[name]]
  if (name == "event_times") return(c(line("events", name, length(v)), vapply(v, function(t) line("of", number(t)), "")))
  if (name == "interaction_constraints") return(c(line("groups", name, length(v)), vapply(v, function(g) line("of", g), "")))
  if (!is.null(attr(v, "levels"))) return(line("classes", name, length(attr(v, "levels")), attr(v, "levels"), as.integer(v)))
  type <- if (is.character(v)) "text" else if (is.logical(v)) "flag" else if (is.integer(v)) "integer" else "real"
  line(paste0(type, if (length(v) > 1 || name %in% VECTORS) "s"), name,
    if (is.character(v)) v else if (is.logical(v)) as.integer(v) else number(as.numeric(v)))
}))

run <- function(case) {
  set.seed(seed * 10000L + case$id)
  data <- DATASETS_HERE[[case$dataset]]
  X <- data$X
  spec <- CASES[[case$model]]
  a <- spec$arguments(X, data$y)
  missing <- anyNA(X)
  options <- SMALL
  picked <- Filter(Negate(is.null), Map(function(values, i) values[[i]], OPTIONS, case$picks[[1]]))
  picked <- picked[setdiff(names(picked), c(NOT_IN_LANGUAGES, if (spec$fun == "bart_machine_cv") c("num_trees", "sample_k", "sparse", "num_cuts", "k", "q", "nu", "alpha")))]
  options[names(picked)] <- picked
  if (options$num_burn_in < 5) options$num_warm_start <- NULL # which is a part of it
  if (spec$fun == "bart_machine_cv") options$num_trees <- NULL
  if (!is.null(options$sample_k)) options$sample_k <- isTRUE(options$sample_k)
  if (!is.null(options$interaction_constraints)) options$interaction_constraints <- if (case$model == "linear_and_groups") NULL else as.list(names(X))
  if (missing && spec$fun != "bart_machine_bcf") options$use_missing_data <- TRUE
  options$seed <- 1000L + case$id
  # a weight per column of the data, which R takes per column of the matrix
  weights <- NULL
  if (!is.null(options$cov_prior_vec)) {
    weights <- if (is.null(options$missing_indicators) && is.null(options$factor_orders) && case$model != "linear_and_groups") 10^(-3 * (seq_along(X) %% 3))
    options$cov_prior_vec <- weights
  }
  quiet <- if (spec$fun %in% c("bart_machine", "bart_machine_extended", "bart_machine_multiclass", "bart_machine_ordinal", "bart_machine_cv", "bart_machine_bcf")) list(verbose = FALSE)
  new <- new_rows(X, isTRUE(options$use_missing_data), a$linear_covariates)
  # without a number and a factor to use, it is a model as any other
  fun <- if (case$model == "linear_and_groups" && is.null(a$linear_covariates) && is.null(a$random_intercepts)) "bart_machine" else spec$fun
  head <- c(line("case", case$id, case$dataset, case$model, fun), argument_lines(c(a, options)))
  prediction_args <- if (spec$fun == "bart_machine_recurrent") c(line("rows", new$rows - 1L))
  text <- c(head, prediction_args, table_lines(new$training, "training"), table_lines(new$odd, "odd"), "end")
  written <- function(what, p) vapply(names(p), function(name) line(what, name, number(p[[name]])), "")
  attempt <- function(what, code) tryCatch(suppressWarnings(code), error = function(e) line(what, "refused", gsub("[[:space:]]+", " ", conditionMessage(e))))
  of_r <- options
  if (!is.null(weights)) { # the columns of a factor share its weight
    matrix <- bartMachine:::data_to_model_matrix(X, FALSE)
    of_r$cov_prior_vec <- weights[matrix$data_column + 1L] / pmax(1, matrix$num_levels)
  }
  m <- tryCatch(suppressWarnings(spec$call(X, c(a, of_r, quiet))), error = identity)
  expected <- line("case", case$id, case$dataset, case$model)
  if (inherits(m, "error")) return(list(text = text, expected = c(expected, line("fit", "refused", gsub("[[:space:]]+", " ", conditionMessage(m))), "end")))
  expected <- c(expected, line("fit", "ok"))
  for (what in c("training", "odd")) expected <- c(expected, attempt(what, written(what, predictions_of(case$model, m, new[[what]], new$rows, a))))
  if (is.null(options$factor_orders)) {
    file <- tempfile()
    expected <- c(expected, attempt("saved", { bart_machine_save(m, file); line("saved", "sha256", tools::sha256sum(file)) }))
    unlink(file)
  }
  analyses <- character()
  if (fun == "bart_machine") for (name in analyses_of(m, X)) {
    y <- if (m$pred_type == "regression") a$y else as_class(a$y)
    expected <- c(expected, attempt(paste0("fn:", name), written(paste0("fn:", name), Filter(length, lapply(ANALYSES[[name]](m, X, y, new, column = first_numeric(X), fit = of_r), as.numeric)))))
    analyses <- c(analyses, analysis_line(case$id, name, X))
  }
  list(text = text, analyses = analyses, expected = c(expected, "end"))
}

DATASETS_HERE <- lapply(DATASETS[setdiff(names(DATASETS), c(NOT_FOR_LANGUAGES, names(LARGE), names(OPENML)))], identity)
chosen <- function(name, all) { v <- option(name); if (is.null(v)) all else intersect(all, strsplit(v, ",")[[1]]) }
DATASETS_HERE <- DATASETS_HERE[chosen("datasets", names(DATASETS_HERE))]
for (i in seq_along(DATASETS_HERE)) {
  set.seed(seed * 100L + i)
  d <- DATASETS_HERE[[i]]()
  X <- portable(d$X)
  # odd names have data sets of their own: the names of the real data are such as Stata takes too
  if (names(DATASETS_HERE)[i] %in% names(REAL)) names(X) <- gsub("[^A-Za-z0-9_]", "_", names(X))
  DATASETS_HERE[[i]] <- list(X = X, y = as.numeric(d$y))
}
for (e in parse(file.path(dirname(here), "crash_corpus.R"), keep.source = FALSE)) # the plan of the options
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("make_cases"))) eval(e)
MODELS <- stats::setNames(lapply(names(CASES), function(n) MODELS[[model_of_plan(n)]]), names(CASES))
DATASETS <- DATASETS_HERE
cases <- make_cases(seed)
cases <- cases[cases$model %in% chosen("models", names(CASES)), ]
set_bart_machine_num_cores(1, verbose = FALSE)
results <- parallel::mclapply(seq_len(nrow(cases)), function(i) run(cases[i, ]), mc.cores = as.integer(option("cores", "2")), mc.preschedule = FALSE)
broken <- !vapply(results, is.list, NA)
if (any(broken)) stop(sum(broken), " cases could not be written, the first is ", cases$dataset[broken][1], ", ", cases$model[broken][1], ": ", format(results[broken][[1]]))
dir.create(file.path(out, "data"), recursive = TRUE, showWarnings = FALSE)
write_lines <- function(text, file) { con <- file(file.path(out, file), "wb"); on.exit(close(con)); writeLines(enc2utf8(text), con, sep = "\n", useBytes = TRUE) }
for (name in names(DATASETS)) write_lines(c(table_lines(DATASETS[[name]]$X, "table"), "end"), file.path("data", paste0(gsub("::", "_", name), ".txt")))
write_lines(gsub("::", "_", unlist(lapply(results, `[[`, "text"))), "cases.txt")
write_lines(gsub("::", "_", unlist(lapply(results, `[[`, "expected"))), "expected.txt")
write_lines(as.character(unlist(lapply(results, `[[`, "analyses"))), "analyses.txt")
refused <- sum(vapply(results, function(r) any(startsWith(r$expected, "fit\trefused")), NA))
cat(nrow(cases), "cases of", length(DATASETS), "data sets;", refused, "refused by R\n")
