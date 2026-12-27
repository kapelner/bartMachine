# Multiclass classification in the calibration study (sourced by run_study.R, which provides record(), reps, cores,
# datasets_dir, competitors, NUM_TREES, BURN_IN, ITER, NUM_CHAINS, FOLDS and guarded()). Components:
#
# sim-multiclass   simulations with known class probabilities, n = 500 training and 500 test rows, 10 uniform predictors:
#   mnp-indep-3      3 classes, multinomial probit with independent utilities (the model of "probit_independent")
#   mnp-corr-3       3 classes, utilities relative to class 3 correlated (rho = 0.8 between the two; the model of "probit")
#   ordinal-4        4 ordered classes, a cumulative probit: a natural sequence of the classes (favours "sequential")
#   rare-6           6 classes with independent utilities, two of them rare (about 4% each)
#   sparse-26        26 classes with independent utilities (many classes; "probit" is not fit there)
#   The classes of these five come from probit models. Two with a multinomial logistic truth (the model of "logit"; the same as
#   independent utilities with Gumbel errors), their log weights those of a probit setting times 1.28, the ratio of the errors' sds:
#   mnl-3            3 classes, the functions of mnp-indep-3
#   mnl-rare-6       6 classes, the functions of rare-6, two of them rare (about 4% each)
# bench-multiclass        real data, FOLDS-fold cross-validation (at most 2000 rows): iris (3 classes), waveform (3), vehicle
#                         (mlbench, 4), glass (6), wine_red quality (6, ordered), digit_rec (10)
# bench-multiclass-letters c_letterrecognition as one 26-class task (2000 rows; "probit" is not fit)
#
# Methods: bartMachine's four multiclass methods at their defaults ("sequential" in the level order, "probit_independent",
# "probit" with the last class as reference, "logit") and a ranger probability forest (a reference that is not BART); and, compared
# only with each other, BART::mbart (sequential binary probit) and seq_matched, bartMachine's "sequential" with the model
# mbart fits (MATCHED_OPTIONS of competitors.R: sparse = FALSE, as mbart splits uniformly; sample_k = FALSE, as mbart's
# k is fixed), the same chains (NUM_CHAINS chains of ITER / NUM_CHAINS kept draws after BURN_IN, mbart's run one after
# another with seeds seed + chain) and the same number of trees. With BART_STUDY_MULTICLASS_MBART2=1 also BART::mbart2 at its defaults (it keeps
# every 10th draw), with those chains and trees, on the same replicates and folds. It is not the model of "logit": it fits K separate binary
# logit models, each class against the rest, and normalizes their odds (see its source: a call of gbart(type = "lbart") per class). It is off by default as a fit
# takes 5-19 min (time grows with the number of classes, so it is never fit with more than 10). mpbart (Kindo et al.'s multinomial probit with its own priors) returns classes rather than probabilities and is not run.
# Metrics, by method suffix (seq, mnpi, mnp, logit, seq_matched, mbart, mbart2, ranger): brier_ (multiclass Brier score: the mean over rows of
# the summed squared differences between the probabilities and the class indicators), log_loss_, accuracy_, secs_; in the
# simulations also mae_p_ (mean absolute error of the probabilities against the true ones), cov_ci_p_ and width_ci_p_ (95%
# credible intervals of the true class probabilities, Bayesian methods), ess_p_ (median bulk effective sample size of the
# probability of class 1 at 20 test rows; bartMachine's chains, posterior::ess_bulk on the pooled draws as one chain for BART).
# Sensitivity: order_mad_seq, the mean absolute difference of the sequential method's probabilities between the level order
# and the reversed order; ref_mad_mnp, the same for "probit" between the last and the first class as the reference.

MULTICLASS_N <- as.integer(Sys.getenv("BART_STUDY_MULTICLASS_N", "500"))
MULTICLASS_MBART2 <- Sys.getenv("BART_STUDY_MULTICLASS_MBART2", "0") == "1"
MULTICLASS_ROWS <- as.integer(Sys.getenv("BART_STUDY_MULTICLASS_ROWS", "2000"))

multiclass_fit_bart <- function(X, y, method, seed, ...) {
  set_bart_machine_num_cores(cores, verbose = FALSE)
  bartMachine(X, y, multiclass_method = method, num_trees = NUM_TREES, num_burn_in = BURN_IN, num_samples = ITER,
    num_chains = NUM_CHAINS, seed = seed, verbose = FALSE, run_in_sample = FALSE, ...)
}

multiclass_scores <- function(p, y) {
  k <- match(as.character(y), colnames(p))
  indicator <- matrix(0, nrow(p), ncol(p))
  indicator[cbind(seq_along(k), k)] <- 1
  list(brier = mean(rowSums((p - indicator)^2)), log_loss = -mean(log(pmax(p[cbind(seq_along(k), k)], 1e-15))),
    accuracy = mean(max.col(p, ties.method = "first") == k))
}

# metrics of one method: p (n x K means), draws (n x S x K or NULL), the true probabilities or NULL
multiclass_metrics <- function(tag, p, y, secs, draws = NULL, p_true = NULL, chains = 1L) {
  s <- multiclass_scores(p, y)
  out <- list(s$brier, s$log_loss, s$accuracy, secs)
  names(out) <- paste0(c("brier_", "log_loss_", "accuracy_", "secs_"), tag)
  if (!is.null(p_true)) {
    out[[paste0("mae_p_", tag)]] <- mean(abs(p - p_true))
    if (!is.null(draws)) {
      lo <- apply(draws, c(1, 3), quantile, 0.025)
      hi <- apply(draws, c(1, 3), quantile, 0.975)
      out[[paste0("cov_ci_p_", tag)]] <- mean(p_true >= lo & p_true <= hi)
      out[[paste0("width_ci_p_", tag)]] <- mean(hi - lo)
      rows <- seq_len(min(20, dim(draws)[1]))
      S <- dim(draws)[2]
      ess <- vapply(rows, function(i) {
        x <- matrix(draws[i, , 1], ncol = chains)  # the kept draws are in chain order
        if (S %% chains != 0) x <- matrix(draws[i, , 1], ncol = 1)
        posterior::ess_bulk(x)
      }, 0)
      out[[paste0("ess_p_", tag)]] <- median(ess, na.rm = TRUE)
    }
  }
  out
}

# BART::mbart: probabilities of the test rows, means and draws (n x S x K), from NUM_CHAINS chains of ITER / NUM_CHAINS
# kept draws after BURN_IN each (bartMachine's chain design), run one after another with seeds seed + chain and stacked
# chain after chain
multiclass_bart_package <- function(fun, X, y, X_test, seed) {
  K <- nlevels(y)
  n <- nrow(X_test)
  per_chain <- ceiling(ITER / NUM_CHAINS)
  draws <- do.call(abind_draws, lapply(seq_len(NUM_CHAINS), function(ch) {
    set.seed(seed + ch - 1L)
    utils::capture.output(f <- fun(x.train = as.matrix(X), y.train = as.integer(y), x.test = as.matrix(X_test),
      ntree = NUM_TREES, ndpost = per_chain, nskip = BURN_IN, printevery = 1e9, mc.cores = 1))
    aperm(array(f$prob.test, c(per_chain, K, n)), c(3, 1, 2))  # prob.test columns: K per row, row after row
  }))
  p <- apply(draws, c(1, 3), mean)
  colnames(p) <- levels(y)
  list(p = p, draws = draws)
}

# The two fits of the comparison with BART::mbart as adapters (competitors.R's signature), so that mem_probe() can run each
# in a fresh process for its peak memory (mem_probe.R sources this file)
fit_predict_mc_seq_matched <- function(X, y, X_test, seed, type, cores) {
  m <- do.call(multiclass_fit_bart, c(list(X, y, "sequential", seed), MATCHED_OPTIONS))
  invisible(bart_machine_get_posterior(m, X_test))
  list()
}
fit_predict_mc_mbart <- function(X, y, X_test, seed, type, cores) {
  invisible(multiclass_bart_package(BART::mbart, X, y, X_test, seed))
  list()
}

# n x S x K arrays joined along the draws
abind_draws <- function(...) {
  a <- list(...)
  out <- array(0, c(dim(a[[1]])[1], sum(vapply(a, function(x) dim(x)[2], 0)), dim(a[[1]])[3]))
  at <- 0
  for (x in a) { out[, at + seq_len(dim(x)[2]), ] <- x; at <- at + dim(x)[2] }
  out
}

# every method on one split; records under (setting, n, rep)
run_multiclass_methods <- function(setting, X, y, X_test, y_test, rep, seed, p_true = NULL, full_probit = TRUE, sensitivity = FALSE,
                                   other_packages = TRUE) {
  K <- nlevels(y)
  started <- proc.time()[["elapsed"]]
  y_levels <- levels(y)
  metrics <- list()
  # wall and CPU seconds (all threads) of one fit
  timed <- function(expr) {
    t <- proc.time()[["elapsed"]]; c0 <- cpu_now(); v <- expr
    list(value = v, secs = proc.time()[["elapsed"]] - t, cpu = cpu_now() - c0)
  }
  cpu_of <- function(tag, r) setNames(list(r$cpu), paste0("cpu_", tag))
  methods <- c(seq = "sequential", mnpi = "probit_independent", mnp = "probit", logit = "logit")
  if (!full_probit) methods <- methods[names(methods) != "mnp"]
  run_mbart <- other_packages && "BART" %in% competitors && requireNamespace("BART", quietly = TRUE)
  if (run_mbart) methods <- c(methods, seq_matched = "sequential")
  fits <- list()
  for (tag in names(methods)) {
    r <- tryCatch(timed({
      m <- do.call(multiclass_fit_bart, c(list(X, y, methods[[tag]], seed), if (tag == "seq_matched") MATCHED_OPTIONS))
      bart_machine_get_posterior(m, X_test)
    }), error = function(e) { message(tag, " failed: ", conditionMessage(e)); NULL })
    if (is.null(r)) { metrics[[paste0("error_", tag)]] <- 1; next }
    fits[[tag]] <- r$value$y_hat
    metrics <- c(metrics, multiclass_metrics(tag, r$value$y_hat, y_test, r$secs, r$value$y_hat_posterior_samples, p_true, NUM_CHAINS),
      cpu_of(tag, r))
  }
  if (sensitivity && !is.null(fits[["seq"]])) {
    reversed <- tryCatch(predict(multiclass_fit_bart(X, y, "sequential", seed, class_order = rev(y_levels)), X_test), error = function(e) NULL)
    if (!is.null(reversed)) metrics$order_mad_seq <- mean(abs(reversed - fits[["seq"]]))
  }
  if (sensitivity && !is.null(fits[["mnp"]])) {  # [[ ]]: fits$mnp would partially match mnpi
    other <- tryCatch(predict(multiclass_fit_bart(X, y, "probit", seed, reference_class = y_levels[1]), X_test), error = function(e) NULL)
    if (!is.null(other)) metrics$ref_mad_mnp <- mean(abs(other - fits[["mnp"]]))
  }
  if (run_mbart) {
    r <- tryCatch(timed(multiclass_bart_package(BART::mbart, X, y, X_test, seed)),
      error = function(e) { message("mbart failed: ", conditionMessage(e)); NULL })
    if (is.null(r)) metrics$error_mbart <- 1
    else metrics <- c(metrics, multiclass_metrics("mbart", r$value$p, y_test, r$secs, r$value$draws, p_true, NUM_CHAINS),
      cpu_of("mbart", r))
    # peak memory of the two compared fits, each in a fresh R process (competitors.R's mem_probe()), on the first replicate
    # or fold only
    if (rep == 1) {
      mm <- mem_probe("mc_seq_matched", X, y, X_test, seed, "classification", cores, ns = "bartMachine", sources = "study_multiclass.R")
      mb <- mem_probe("mc_mbart", X, y, X_test, seed, "classification", cores, ns = "BART", sources = "study_multiclass.R")
      metrics <- c(metrics, mem_seq_matched = mm$mem, mem_mbart = mb$mem)
    }
  }
  if (run_mbart && MULTICLASS_MBART2 && K <= 10) {
    r <- tryCatch(timed(multiclass_bart_package(BART::mbart2, X, y, X_test, seed)),
      error = function(e) { message("mbart2 failed: ", conditionMessage(e)); NULL })
    if (is.null(r)) metrics$error_mbart2 <- 1
    else metrics <- c(metrics, multiclass_metrics("mbart2", r$value$p, y_test, r$secs, r$value$draws, p_true, NUM_CHAINS),
      cpu_of("mbart2", r))
  }
  if (requireNamespace("ranger", quietly = TRUE)) {
    r <- timed({
      f <- ranger::ranger(x = X, y = y, probability = TRUE, num.trees = 500, seed = seed, num.threads = cores)
      predict(f, X_test)$predictions[, y_levels, drop = FALSE]
    })
    metrics <- c(metrics, multiclass_metrics("ranger", r$value, y_test, r$secs, NULL, p_true))
  }
  record(setting, nrow(X), rep, metrics)
  # one line per replicate or fold: a shard stopped by the job time limit then shows how far it got
  message(format(Sys.time(), "%H:%M:%S"), " ", setting, " rep ", rep, ": ", round(proc.time()[["elapsed"]] - started), " s")
}

# ---------------------------------------------------------------------------------------------------------------------
# Simulations

# P(class k) with independent utilities N(g_k, 1): one-dimensional integrals on a fine grid
independent_probabilities_true <- function(G) {
  u <- seq(-10, 10, by = 0.01)
  t(apply(G, 1, function(g) {
    cdf <- vapply(g, function(gk) pnorm(u + max(g) - gk), numeric(length(u)))
    dens <- vapply(g, function(gk) dnorm(u + max(g) - gk), numeric(length(u)))
    log_cdf <- log(pmax(cdf, 1e-300))
    p <- colSums(dens * exp(rowSums(log_cdf) - log_cdf)) * 0.01  # the product of the other classes' cdfs
    p / sum(p)
  }))
}

GUMBEL_SD <- pi / sqrt(6)
softmax_true <- function(L) { p <- exp(L - apply(L, 1, max)); p / rowSums(p) }

multiclass_dgps <- list(
  "mnp-indep-3" = function(X) {
    G <- cbind(2 * sin(pi * X[, 1] * X[, 2]), 2 * (X[, 3] - 0.5)^2 * 4 - 0.5, 1.5 * X[, 4])
    list(probs = independent_probabilities_true(G), levels = c("a", "b", "c"))
  },
  "mnp-corr-3" = function(X) {
    G <- cbind(2 * sin(pi * X[, 1] * X[, 2]) - 0.5, 3 * (X[, 3] - 0.5))  # utilities of a and b; c has utility 0
    S <- matrix(c(1, 0.8, 0.8, 1), 2)
    orthant <- function(A, g) mvtnorm::pmvnorm(upper = c(0, 0), mean = as.numeric(A %*% g), sigma = A %*% S %*% t(A))[1]
    probs <- t(apply(G, 1, function(g) {
      # a: W_b - W_a < 0 and -W_a < 0; b: W_a - W_b < 0 and -W_b < 0; c: W_a < 0 and W_b < 0
      c(orthant(rbind(c(-1, 1), c(-1, 0)), g), orthant(rbind(c(1, -1), c(0, -1)), g), orthant(diag(2), g))
    }))
    list(probs = pmax(probs, 0) / rowSums(pmax(probs, 0)), levels = c("a", "b", "c"))
  },
  "ordinal-4" = function(X) {
    f <- 2 * sin(pi * X[, 1] * X[, 2]) + 2 * X[, 3]
    cuts <- c(-Inf, 0.8, 1.6, 2.4, Inf)
    probs <- sapply(1 : 4, function(k) pnorm(cuts[k + 1] - f) - pnorm(cuts[k] - f))
    list(probs = probs, levels = c("first", "second", "third", "fourth"))
  },
  "rare-6" = function(X) {
    G <- cbind(1.5 * X[, 1], 1.5 * X[, 2], 1.5 * X[, 3], 1.5 * X[, 4], 1.5 * X[, 5] - 1.4, 1.5 * X[, 6] - 1.4)
    list(probs = independent_probabilities_true(G), levels = paste0("c", 1 : 6))
  },
  "sparse-26" = function(X) {
    G <- sapply(1 : 26, function(k) 1.2 * sin(2 * pi * (X[, 1 + (k %% 5)] + k / 26)))
    list(probs = independent_probabilities_true(G), levels = LETTERS)
  },
  # multinomial logistic truths; at the end, as the seeds of a setting come from its place here
  "mnl-3" = function(X) {
    G <- cbind(2 * sin(pi * X[, 1] * X[, 2]), 2 * (X[, 3] - 0.5)^2 * 4 - 0.5, 1.5 * X[, 4])
    list(probs = softmax_true(GUMBEL_SD * G), levels = c("a", "b", "c"))
  },
  "mnl-rare-6" = function(X) {
    G <- cbind(1.5 * X[, 1], 1.5 * X[, 2], 1.5 * X[, 3], 1.5 * X[, 4], 1.5 * X[, 5] - 1.4, 1.5 * X[, 6] - 1.4)
    list(probs = softmax_true(GUMBEL_SD * G), levels = paste0("c", 1 : 6))
  }
)

# settings / datasets: a subset, for a CI shard per setting (sim-multiclass-<setting>) or dataset (bench-multiclass-<dataset>);
# their rows are recorded under the base component. One shard for all of them outlasts the 6-hour job limit: one replicate of
# every setting took 64 min locally (6 threads), 59 of them BART::mbart2 (single-threaded, 544-1089 s a fit) and mbart (mbart2 is no longer run).
run_sim_multiclass <- function(settings = names(multiclass_dgps), part = 1L, parts = 1L) {
  stopifnot(all(settings %in% names(multiclass_dgps)))
  for (setting in settings) {
    for (r in in_part(seq_len(reps), part, parts)) {
      seed <- 970000L + 1000L * match(setting, names(multiclass_dgps)) + r
      set.seed(seed)
      n <- MULTICLASS_N
      X <- as.data.frame(matrix(runif(2 * n * 10), 2 * n))
      truth <- multiclass_dgps[[setting]](as.matrix(X))
      y <- factor(truth$levels[apply(truth$probs, 1, function(p) sample.int(length(p), 1, prob = p))], levels = truth$levels)
      train <- seq_len(n)
      if (any(table(y[train]) == 0)) { record(setting, n, r, list(skipped_empty_class = 1)); next }
      guarded(setting, run_multiclass_methods(setting, X[train, ], y[train], X[-train, ], y[-train], r, seed,
        p_true = truth$probs[-train, ], full_probit = setting != "sparse-26", sensitivity = r <= 5,
        other_packages = r <= competitor_reps))  # BART::mbart and seq_matched: the first competitor_reps, as elsewhere
    }
  }
}

# ---------------------------------------------------------------------------------------------------------------------
# Real data

read_multiclass <- function(name) {
  if (name == "vehicle") {
    e <- new.env(); utils::data("Vehicle", package = "mlbench", envir = e)
    d <- e$Vehicle
    return(list(X = d[, setdiff(names(d), "Class")], y = droplevels(d$Class)))
  }
  if (name == "c_letterrecognition") {
    d <- read.csv(file.path(datasets_dir, "c_letterrecognition.csv"), header = FALSE)
    return(list(X = d[, -ncol(d)], y = factor(d[[ncol(d)]])))
  }
  d <- read.csv(file.path(datasets_dir, paste0(name, ".csv")), header = TRUE)
  response <- c(r_iris = "class", r_glass = "Type", r_waveform = "Wave", r_digit_rec = "Digit", r_wine_red = "quality")[[name]]
  list(X = d[, setdiff(names(d), response)], y = factor(d[[response]]))
}

bench_multiclass_task <- function(name, full_probit = TRUE, part = 1L, parts = 1L) {
  guarded(name, {
    d <- read_multiclass(name)
    set.seed(980000L + sum(utf8ToInt(name)))
    if (nrow(d$X) > MULTICLASS_ROWS) {
      keep <- sort(sample.int(nrow(d$X), MULTICLASS_ROWS))
      d$X <- d$X[keep, , drop = FALSE]
      d$y <- d$y[keep]
    }
    d$y <- droplevels(d$y)
    folds <- sample(rep(seq_len(FOLDS), length.out = nrow(d$X)))
    for (f in in_part(seq_len(FOLDS), part, parts)) {  # the folds are drawn first, so every part sees the same folds
      train <- folds != f
      y_train <- d$y[train]
      if (any(table(y_train) == 0)) next  # a class only in the test fold: no method can learn it
      guarded(name, run_multiclass_methods(name, d$X[train, , drop = FALSE], y_train, d$X[!train, , drop = FALSE],
        factor(d$y[!train], levels = levels(d$y)), f, 990000L + f, full_probit = full_probit && nlevels(d$y) <= 6, sensitivity = f <= 2,
        other_packages = f <= MULTICLASS_OTHER_FOLDS))
    }
  })
}

MULTICLASS_DATASETS <- c("r_iris", "r_waveform", "vehicle", "r_glass", "r_wine_red", "r_digit_rec")
# BART::mbart and seq_matched on the first folds only (mbart took up to about 19 min a fit, on letter recognition); these hold up to 2000
MULTICLASS_OTHER_FOLDS <- 2L
run_bench_multiclass <- function(datasets = MULTICLASS_DATASETS, part = 1L, parts = 1L) {
  stopifnot(all(datasets %in% MULTICLASS_DATASETS))
  for (name in datasets) bench_multiclass_task(name, part = part, parts = parts)
}

# Part k of n: every n-th replicate or fold, starting at the k-th. Each replicate and fold has its own seed, so the parts together
# give the same rows as one shard; taking every n-th spreads the first replicates, where the other packages run, over the parts.
in_part <- function(ids, part, parts) {
  stopifnot(parts >= 1L, part >= 1L, part <= parts)
  ids[(ids - 1L) %% parts == part - 1L]
}

# component names with a suffix (the CI shards): sim-multiclass-<setting>[-<k>of<n>], bench-multiclass-<dataset>[-<k>of<n>],
# bench-multiclass-letters-<k>of<n>; -<k>of<n> runs part k of n (in_part()). The rows are recorded under the base component
# (record() reads the global `component`). Returns FALSE for any other name.
run_multiclass_shard <- function(name) {
  part <- 1L; parts <- 1L
  split <- regmatches(name, regexec("^(.+)-([0-9]+)of([0-9]+)$", name))[[1]]
  if (length(split)) { name <- split[2]; part <- as.integer(split[3]); parts <- as.integer(split[4]) }
  if (name == "bench-multiclass-letters") {
    component <<- name
    run_bench_multiclass_letters(part, parts)
    return(TRUE)
  }
  for (base in c("sim-multiclass", "bench-multiclass")) {
    prefix <- paste0(base, "-")
    if (!startsWith(name, prefix)) next
    component <<- base
    which <- substring(name, nchar(prefix) + 1)
    if (base == "sim-multiclass") run_sim_multiclass(which, part, parts) else run_bench_multiclass(which, part, parts)
    return(TRUE)
  }
  FALSE
}

run_bench_multiclass_letters <- function(part = 1L, parts = 1L) {
  bench_multiclass_task("c_letterrecognition", full_probit = FALSE, part = part, parts = parts)
}
