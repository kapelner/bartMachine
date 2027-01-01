# Stopping and interrupting.
#   stop       a build in the background, far longer than anybody waits for, is stopped after a random time, while its progress is asked for and watched. What bart_machine_wait() returns must work
#              as any model does, and be the model of a shorter run, draw for draw
#   limit      setTimeLimit() interrupts a fit, a prediction, a cross-validation or an analysis at random times; then the same call must give what it gave before
#   interrupt  the same with the signal of Ctrl+C (not on Windows)
LONG <- 200000L
STOPPING_DATA <- c("plain", "missing_everywhere", "wide", "types", "two_rows", "only_constant_columns", "many_rows", "offset_response", "random_03", "MASS::cats")
WORK <- list(
  fit = function(X, y, seed) predict(bartMachine(X, y, num_trees = 50, num_burn_in = 200, num_samples = 400, num_chains = 2, seed = seed, verbose = FALSE, use_missing_data = anyNA(X)), X, verbose = FALSE),
  warm_start = function(X, y, seed) predict(bartMachine(X, y, num_trees = 50, num_burn_in = 200, num_samples = 200, num_chains = 2, num_warm_start = 50, seed = seed, verbose = FALSE, use_missing_data = anyNA(X)), X, verbose = FALSE),
  additions = function(X, y, seed) predict(bartMachine(X, y, heteroskedastic = TRUE, num_trees = 30, num_burn_in = 200, num_samples = 200, num_chains = 2, seed = seed, verbose = FALSE, use_missing_data = anyNA(X)), X, verbose = FALSE),
  multiclass = function(X, y, seed) predict(bartMachine(X, classes_of(y, 3), num_trees = 20, num_burn_in = 200, num_samples = 200, num_chains = 2, seed = seed, verbose = FALSE, use_missing_data = anyNA(X)), X, verbose = FALSE),
  survival = function(X, y, seed) predict(bart_machine_survival(X, times_of(y), rep(c(1, 1, 0), length.out = length(y)), num_trees = 20, num_burn_in = 100, num_samples = 200, num_chains = 2, seed = seed, use_missing_data = anyNA(X)), X)$survival,
  causal = function(X, y, seed) predict(bart_machine_causal(X, rep(0:1, length.out = length(y)), y, num_trees = 20, num_burn_in = 100, num_samples = 200, num_chains = 2, seed = seed, use_missing_data = anyNA(X)), X)$cate,
  cv = function(X, y, seed) bartMachineCV(X, y, num_trees_cvs = c(5, 20), k_folds = 3, num_burn_in = 100, num_samples = 100, num_chains = 2, seed = seed, use_missing_data = anyNA(X))$cv_stats,
  search = function(X, y, seed) bartMachineCV(X, y, num_trees_cvs = c(5, 20), k_folds = 3, search = "halving", num_burn_in = 100, num_samples = 100, num_chains = 2, seed = seed, use_missing_data = anyNA(X))$cv_stats,
  k_fold = function(X, y, seed) k_fold_cv(X, y, k_folds = 4, num_trees = 30, num_burn_in = 100, num_samples = 200, seed = seed, use_missing_data = anyNA(X))$y_hat,
  # of a model that is there already: many rows, without what the cache keeps
  predict = function(X, y, seed) { bartMachine:::clear_prediction_cache(); predict(MODEL_HERE$m, MODEL_HERE$X, verbose = FALSE) },
  predict_twice = function(X, y, seed) { predict(MODEL_HERE$m, MODEL_HERE$X[-1, , drop = FALSE], verbose = FALSE); calc_credible_intervals(MODEL_HERE$m, MODEL_HERE$X) },
  importance = function(X, y, seed) { set.seed(seed); investigate_var_importance(MODEL_HERE$m, num_replicates = 4, plot = FALSE, verbose = FALSE)$avg_var_props },
  permutations = function(X, y, seed) { set.seed(seed); cov_importance_test(MODEL_HERE$m, num_permutations = 10, plot = FALSE, verbose = FALSE)$permutation_samples_of_error })
MODEL_HERE <- new.env()

run_stopped <- function(case, note) {
  seed <- SEED * 10000L + case$id
  set.seed(seed)
  model <- MODELS[[case$model]]
  data <- data_of(case$dataset)
  X <- data$X
  args <- arguments_of(list(num_samples = LONG, num_chains = sample(3, 1), thin = sample(2, 1))[c(TRUE, TRUE, !"thin" %in% model$no)], X, model, seed)
  if (case$model == "cv") args$num_samples <- 2000L # its models of the folds are as long
  fit <- function(args, ...) { set.seed(seed); model$fit(X, data$y, c(args, list(...))) }
  set_bart_machine_num_cores(sample(2, 1), verbose = FALSE)
  waiting <- stats::runif(1, 0, 1.5)^2
  chosen_functions <- sample(names(FUNCTIONS), 3)
  step <- stepper(note, function(name) if (startsWith(name, "fn:") || name %in% c("fit", "wait")) "refused" else "refused_later")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  build <- m <- NULL
  step("fit", build <- fit(args, wait = FALSE))
  if (is.null(build)) return(invisible())
  step("progress", utils::capture.output({
    end <- proc.time()[[3]] + waiting
    last <- -1
    repeat {
      p <- bart_machine_progress(build, verbose = TRUE, draws = TRUE)
      if (!is.finite(p$progress) || p$progress < last || p$progress > 1) failure("mismatch", "the progress is ", p$progress, " after ", last)
      last <- p$progress
      if (!is.null(p$draws)) bart_machine_watch(build, time_delay_in_seconds = NULL)
      if (proc.time()[[3]] >= end) break
      Sys.sleep(0.05)
    }
    print(build)
  }))
  step("stop", { bart_machine_stop(build, verbose = FALSE); bart_machine_stop(build, verbose = FALSE) })
  step("wait", m <- tryCatch(bart_machine_wait(build), error = function(e) if (is_refusal(e) && grepl("stopped", conditionMessage(e))) NULL else stop(e)))
  step("progress_after", utils::capture.output(bart_machine_progress(build, draws = TRUE)))
  if (is.null(m)) return(invisible())
  step("wait_again", if (!identical(bart_machine_wait(build), m)) failure("mismatch", "the second bart_machine_wait() returns another model"))
  rows <- unique(round(seq(1, nrow(X), length.out = min(5, nrow(X)))))
  all <- check_model(step, case, model, m, X, args, rows)
  built <- if (inherits(m, "bartMachine")) list(num_samples = m$num_iterations_after_burn_in, num_chains = m$num_chains) else { b <- if (inherits(m, "bartMachineBCF")) m$engine_settings else m$settings
    list(num_samples = c(b$num_samples, b$num_iterations_after_burn_in)[1], num_chains = b$num_chains) }
  num_samples <- built$num_samples
  if (isTRUE(num_samples < 5000)) analyse(step, model, m, X, data$y, rows, setdiff(chosen_functions, "node_prediction_training_data_indices")) # memory: draws x trees x rows^2
  # not as documented: the propensity scores and the cross-validation of a shorter run are others, and so is a second forest if a chain was left out
  comparable <- !case$model %in% c("causal", "causal_binary", "cv") && (!case$model %in% c("heteroskedastic", "bcf") || identical(as.numeric(built$num_chains), as.numeric(args$num_chains)))
  if (!is.null(all) && comparable && !is.null(num_samples) && num_samples < 20000) step("shorter_run", {
    args[names(built)] <- built
    must_be_same(model$predict(fit(args), X, seq_len(nrow(X))), all, paste("the stopped model and a run of", num_samples, "draws"))
  })
  else if (!is.null(all)) note("shorter_run", "ok", paste("not compared:", num_samples, "draws"))
}

run_interrupted <- function(case, note) {
  seed <- SEED * 10000L + case$id
  set.seed(seed)
  data <- data_of(case$dataset)
  X <- data$X
  y <- data$y
  work <- function() WORK[[case$model]](X, y, seed)
  set_bart_machine_num_cores(2, verbose = FALSE)
  step <- stepper(note)
  if (case$model %in% c("predict", "predict_twice", "importance", "permutations")) step("fit", {
    MODEL_HERE$m <- bartMachine(X, y, num_trees = 50, num_burn_in = 50, num_samples = 500, num_chains = 2, seed = seed, verbose = FALSE, use_missing_data = anyNA(X))
    MODEL_HERE$X <- X[sample(nrow(X), 5000, TRUE), , drop = FALSE]
  })
  expected <- NULL
  seconds <- system.time(step("before", { expected <- work(); must_be_finite(expected, "the result") }))[[3]]
  if (is.null(expected)) return(invisible())
  for (share in c(0.05, 0.3, 0.6, 0.9)) {
    after <- max(0.002, seconds * share)
    step("interrupt", {
      how <- "ended before"
      start <- proc.time()[[3]]
      tryCatch({
        if (case$options == "limit") setTimeLimit(elapsed = after, transient = TRUE) else
          system(sprintf("(sleep %.3f; kill -INT %d) > /dev/null 2>&1 &", after, Sys.getpid())) # not by processx, whose handler of SIGCHLD runs in any thread
        work()
        Sys.sleep(if (case$options == "limit") 0 else 0.1 + after) # the signal must come before the handler is gone
      }, interrupt = function(e) how <<- "interrupted", error = function(e) {
        if (!grepl("time limit", conditionMessage(e))) stop(e)
        how <<- "interrupted"
      })
      setTimeLimit()
      late <- proc.time()[[3]] - start - after
      if (how == "interrupted" && late > 5) failure("timeout", "the interrupt was obeyed only after ", round(late, 1), " seconds")
    })
    step("after", must_be_same(work(), expected, paste0("the call after one that was interrupted after ", round(share * 100), "%, and before")))
  }
}

SUITES$stopping <- list(
  cases = function(seed) {
    stops <- expand.grid(model = names(MODELS), dataset = STOPPING_DATA, options = "stop", stringsAsFactors = FALSE)
    others <- expand.grid(model = names(WORK), dataset = c("plain", "missing_everywhere", "types"), options = c("limit", if (.Platform$OS.type != "windows") "interrupt"), stringsAsFactors = FALSE)
    cases <- rbind(stops[!stops$model %in% "soft_splits", ], others)
    cbind(id = seq_len(nrow(cases)), cases)
  },
  run = function(case, note) if (case$options == "stop") run_stopped(case, note) else run_interrupted(case, note))
