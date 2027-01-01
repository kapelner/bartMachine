# Tuning: bartMachineCV() with every search, budget, kind of folds, set of values to try and loss, for every kind of response. Steps: fit; chosen (what it chose is among what it tried, and has the lowest
# error of full length); the steps of check_model(); again (the same on one thread, and built in the background)
TUNING <- list(
  search = list("grid", "random", "halving", "bayesopt"), search_budget = list(NULL, 1, 2, 7), k_folds = list(2, 5, Inf), folds = list(NULL, "uneven", "of_any_number"), num_trees_cvs = list(5, c(3, 8), c(1, 5, 20)),
  k_cvs = list(NULL, 2, c(0.5, 5)), nu_q_cvs = list(NULL, list(c(3, 0.9)), list(c(3, 0.9), c(10, 0.75))), alpha_cvs = list(NULL, 0.5, c(0.5, 0.95)), num_cuts_cvs = list(NULL, list(NULL, 5), c(1, 30)),
  sample_k_cvs = list(NULL, TRUE, c(TRUE, FALSE)), sparse_cvs = list(NULL, FALSE, c(TRUE, FALSE)), heteroskedastic_cvs = list(NULL, TRUE, c(FALSE, TRUE)), cv_chain_share = list(NULL, 0.3), share_models = list(NULL, FALSE),
  num_chains = list(1, 2), dispersed_starts = list(NULL, TRUE), thin = list(NULL, 2))
LOSSES <- list(regression = list(NULL, "rmse", "log_density"), log_response = list(NULL, "rmse", "log_density"), binary = list(NULL, "Brier", "Log", "misclassification"), rare_class = list(NULL, "Brier", "Log", "misclassification"),
  multiclass = list(NULL, "Brier", "Log", "misclassification"), multiclass_logit = list(NULL, "Brier", "Log"), multiclass_sequential = list(NULL, "Brier", "Log"), ordinal = list(NULL, "RPS", "Brier", "Log", "misclassification"), ordinal_cloglog = list(NULL, "RPS", "Log"))
TUNING_DATA <- c("plain", "missing_everywhere", "one_column", "wide", "types", "only_constant_columns", "almost_constant_response", "offset_response", "tied_response", "five_rows", "one_factor", "same_rows", "random_01", "random_02", "MASS::cats",
  "datasets::airquality")

SUITES$tuning <- list(
  cases = function(seed) {
    set.seed(seed)
    cases <- expand.grid(model = names(LOSSES), dataset = TUNING_DATA, again = 1:2, stringsAsFactors = FALSE)
    cases$picks <- lapply(seq_len(nrow(cases)), function(i) {
      p <- lapply(TUNING, function(values) if (stats::runif(1) < 0.5) values[[1]] else values[[sample(length(values), 1)]])
      p$search <- TUNING$search[[1 + (i + i %/% 9) %% 4]]
      p$loss_function <- sample(LOSSES[[cases$model[i]]], 1)[[1]]
      if (cases$model[i] != "regression") p[c("nu_q_cvs", "heteroskedastic_cvs")[c(cases$model[i] != "log_response", TRUE)]] <- NULL
      # what is refused, in one case of ten all the same
      if (stats::runif(1) < 0.9) {
        if (startsWith(cases$model[i], "multiclass")) p[c("search", "num_cuts_cvs")] <- list("grid", NULL)
        if (cases$model[i] == "multiclass_logit") p[c("dispersed_starts", "sample_k_cvs")] <- NULL
        if (cases$model[i] == "ordinal_cloglog") p[c("k_cvs", "sample_k_cvs")] <- NULL
        if (p$search == "grid") p["search_budget"] <- NULL
      }
      if (isTRUE(p$k_folds == Inf) && !cases$dataset[i] %in% c("five_rows", "wide")) p$k_folds <- 3
      Filter(Negate(is.null), p)
    })
    cases$options <- vapply(cases$picks, text_of, "")
    cbind(id = seq_len(nrow(cases)), cases)
  },
  run = function(case, note) {
    seed <- SEED * 10000L + case$id
    set.seed(seed)
    data <- data_of(case$dataset)
    X <- data$X
    model <- MODELS[[case$model]]
    fixed <- environment(model$fit)$fixed
    y <- attr(model$fit, "response")(data$y)
    args <- case$picks[[1]]
    if (!is.null(args$folds)) args$folds_vec <- if (args$folds == "uneven") c(1L, 2L, rep(3L, nrow(X)))[seq_len(nrow(X))] else sample(c(-7L, 40L, 1000000L), nrow(X), TRUE)
    args$folds <- NULL
    args <- c(args, list(num_burn_in = 20, num_samples = 30, seed = seed), if (anyNA(X, recursive = TRUE)) list(use_missing_data = TRUE))
    # heteroskedastic_cvs is an argument of build_bart_machine_cv() alone
    f <- if (is.null(args$heteroskedastic_cvs)) bartMachineCV else function(...) build_bart_machine_cv(..., verbose = FALSE)
    fit <- function(...) { set.seed(seed); do.call(f, c(list(X = X, y = y), fixed, args, list(...))) }
    step <- stepper(note, function(name) if (name == "fit") "refused" else "refused_later")
    set_bart_machine_num_cores(2, verbose = FALSE)
    step("data", tell(c(lapply(X, function(column) tryCatch(as.numeric(column), error = function(e) 0, warning = function(w) 0)), list(data$y))))
    m <- NULL
    step("fit", m <- fit())
    if (is.null(m)) return(invisible())
    step("chosen", {
      stats <- as.data.frame(m$cv_stats)
      must_be_finite(stats[c("k", "oos_error")], "the table of the cross-validation")
      if (!stats$num_trees[1] %in% seq(min(args$num_trees_cvs), max(args$num_trees_cvs))) failure("mismatch", "num_trees ", stats$num_trees[1], " was not to be tried")
      if (args$search == "grid" && is.unsorted(stats$oos_error)) failure("mismatch", "the table is not in the order of the error")
      if (is.null(m$method) && !is.null(m$num_trees) && m$num_trees != stats$num_trees[1]) failure("mismatch", "the model has ", m$num_trees, " trees, the best setting ", stats$num_trees[1])
      if (!is.null(args$search_budget) && args$search == "random" && is.null(args$num_cuts_cvs) && is.null(args$sample_k_cvs) && is.null(args$sparse_cvs) && is.null(args$heteroskedastic_cvs) && nrow(stats) > args$search_budget)
        failure("mismatch", nrow(stats), " settings for a budget of ", args$search_budget)
    })
    rows <- unique(round(seq(1, nrow(X), length.out = min(5, nrow(X)))))
    all <- check_model(step, case, model, m, X, args, rows)
    if (is.null(all)) return(invisible())
    same <- function(other, what) {
      must_be_same(model$predict(other, X, seq_len(nrow(X))), all, what)
      must_be_same(other$cv_stats, m$cv_stats, paste("the errors,", what))
    }
    step("threads", { set_bart_machine_num_cores(1, verbose = FALSE); same(fit(), "one thread and two") })
    set_bart_machine_num_cores(2, verbose = FALSE)
    step("background", same(bart_machine_wait(fit(wait = FALSE)), "built in the background"))
  })
