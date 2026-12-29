#!/usr/bin/env Rscript
# Is a model that takes in its data in chunks, with bart_machine_update(), as accurate as one fitted to all the data at once?
#
# Usage: R_LIBS=<library> scripts/dev/run_copy.sh <directory> calibration/model_update/study.R <select|confirm|repeat> <reps> <burn-ins, e.g. 10,50,100,250>
#        (from the top of the repository; writes RUN_DIR/results.csv, a row per fit; analyze.R reads it)
#
# The rule, set before the first full run (ROADMAP.md): the burn-in of the update is chosen on the data sets of "select" and confirmed on those of "confirm", which
# have other seeds. The error on held-out records is the RMSE of y, or the log loss for classes. For the chunks in random order:
#   1. the 95% interval of the mean, over the data sets, of the ratio (chunks / full fit, paired by replicate, averaged as logarithms) lies below 1.01;
#   2. no data set is clearly worse: none has its own 95% interval wholly above 1.01;
#   3. the mean coverage of the 95% intervals of y is within 0.01 of the full fit's.
# The chunks in the order of a predictor (drift) are judged by the same rule and reported apart. The RMSE of the true f, known for simulated data, is reported too: it shows
# differences that the noise of y hides.
#
# "repeat" is the same judgement, on the data sets of "confirm" with seeds that were not used before, of the update that starts with equal split probabilities (drift/README.md).
# Set before it ran: 20 replicates; the burn-in of 50 decides, 25 is reported beside it; the rule is the one above; no data set is left out. The comparison with "equal" is reported
# apart from the rule.
#
# Every replicate fits, with 4 chains and the package's defaults otherwise (250 burn-in iterations, 1,000 draws in all):
#   full     all the training records at once
#   chunks   the first chunk, then one update per chunk
#   first    the first chunk only
#   short    all the records from scratch with the burn-in of the update: do the old trees help at all?
#   long     (select, confirm) all the records from scratch with a burn-in as long as all the iterations of 20 chunks before the last draws: what the length of the chain alone does
#   equal    (repeat) the same for every number of chunks and burn-in. It does not depend on the order of the records, so that of 5 chunks is also the one for the drift
args <- commandArgs(TRUE)
phase <- match.arg(args[1], c("select", "confirm", "repeat"))
reps <- as.integer(args[2])
burns <- as.integer(strsplit(args[3], ",")[[1]])
only <- if (length(args) > 3) strsplit(args[4], ",")[[1]] else NULL
suppressMessages(library(bartMachine))
options(bartMachine.verbose = FALSE)
threads <- as.integer(Sys.getenv("BARTMACHINE_THREADS", "2")); workers <- min(threads, as.integer(Sys.getenv("WORKERS", threads)))  # WORKERS: fewer, to save memory
set_bart_machine_num_cores(1, verbose = FALSE)  # a thread per worker: the chains of a model run one after the other. Results do not depend on it
out <- file.path(Sys.getenv("RUN_DIR", "."), "results.csv")
parts <- file.path(Sys.getenv("RUN_DIR", "."), "parts"); dir.create(parts, showWarnings = FALSE)
if (nzchar(Sys.getenv("RESUME"))) file.copy(list.files(Sys.getenv("RESUME"), full.names = TRUE), parts)  # the parts of a run that was stopped

friedman <- function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
# noise: its standard deviation, or a function of X that draws it
simulated <- function(n, p, f, noise = 1, classes = FALSE, correlation = 0) function() {
  X <- matrix(runif((n + 1000) * p), ncol = p)
  if (correlation > 0) X <- pnorm(sqrt(correlation) * rnorm(n + 1000) + sqrt(1 - correlation) * matrix(rnorm((n + 1000) * p), ncol = p))
  mean <- f(X)
  y <- if (classes) factor(ifelse(runif(n + 1000) < pnorm(mean), "yes", "no"), levels = c("yes", "no")) else if (is.function(noise)) mean + noise(X) else mean + noise * rnorm(n + 1000)
  list(X = as.data.frame(X), y = y, f = if (classes) pnorm(mean) else mean, train = seq_len(n), drift = "V1")
}
# response: its column (default the last one); drift: the number of the predictor that orders the chunks
real <- function(name, drift, response = NULL, header = TRUE, most = 3000) function() {
  d <- read.csv(file.path("datasets", paste0(name, ".csv")), stringsAsFactors = TRUE, header = header)
  names(d)[if (is.null(response)) ncol(d) else match(response, names(d))] <- "y"
  d <- na.omit(d)
  d <- d[sample(nrow(d), min(nrow(d), most)), ]
  y <- d$y
  if (is.factor(y) || length(unique(y)) == 2) y <- factor(y)
  X <- d[setdiff(names(d), "y")]
  list(X = X, y = y, f = NULL, train = seq_len(round(0.8 * nrow(X))), drift = names(X)[drift])
}
step <- function(X) 4 * (X[, 1] > 0.5) - 3 * (X[, 2] > 0.3) * (X[, 3] > 0.6)
sets <- list(
  select = list(
    friedman = simulated(1000, 10, friedman), steps = simulated(1000, 10, step), linear = simulated(1000, 10, function(X) X[, 1:10] %*% rep(2, 10) |> drop()),
    class_friedman = simulated(1000, 10, function(X) (friedman(X) - 14) / 5, classes = TRUE),
    wine_red = real("r_wine_red", 1), cpu = real("r_cpu", 1), breastcancer = real("c_breastcancer", 1, header = FALSE)),
  confirm = list(
    friedman_3000 = simulated(3000, 10, friedman), friedman_small = simulated(250, 10, friedman), friedman_wide = simulated(600, 100, friedman),
    friedman_correlated = simulated(1000, 10, friedman, correlation = 0.5), noisy = simulated(1000, 10, friedman, noise = 10),
    heavy_tails = simulated(1000, 10, friedman, noise = function(X) 1.5 * rt(nrow(X), 3)), uneven_noise = simulated(1000, 10, friedman, noise = function(X) 4 * X[, 1] * rnorm(nrow(X))),
    few_of_many = simulated(1000, 200, function(X) 4 * X[, 1] * X[, 2] + 2 * cos(2 * pi * X[, 3])), class_rare = simulated(2000, 10, function(X) (friedman(X) - 24) / 5, classes = TRUE),
    class_steps = simulated(2000, 10, function(X) step(X) / 3, classes = TRUE), class_wide = simulated(600, 50, function(X) (friedman(X) - 14) / 5, classes = TRUE),
    concrete = real("r_concretedata", 1), forestfires = real("r_forestfires", 1), automobile = real("r_automobile", 1), waveform = real("r_waveform", 2), wine_white = real("r_wine_white", 1), triazine = real("r_triazine", 1), parkinsons = real("r_parkinsonsmotor", 1, header = FALSE),
    german_credit = real("r_german_credit", 1, response = "Class"), ionosphere = real("r_ionosphere", 3, response = "radar")))[[if (phase == "repeat") "confirm" else phase]]
if (!is.null(only)) sets <- sets[only]
seed_base <- c(select = 1000L, confirm = 600000L, `repeat` = 3100000L)[[phase]]

rhat <- function(v, chains) {  # split
  m <- matrix(v, ncol = chains); h <- nrow(m) %/% 2
  s <- cbind(m[1:h, ], m[h + 1:h, ]); W <- mean(apply(s, 2, var))
  if (W == 0) 1 else sqrt((h - 1) / h + var(colMeans(s)) / W)
}
one_replicate <- function(name, rep) {
  seed <- seed_base + 1000L * match(name, names(sets)) + rep
  set.seed(seed)
  d <- sets[[name]]()
  X <- d$X[d$train, , drop = FALSE]; y <- d$y[d$train]; test <- d$X[-d$train, , drop = FALSE]; y_test <- d$y[-d$train]
  n <- length(y); classes <- is.factor(y)
  if (nrow(test) > 1000) { test <- test[1:1000, ]; y_test <- y_test[1:1000] }
  f_test <- if (is.null(d$f)) NULL else d$f[-d$train]
  rows <- list()
  report <- function(model, arm, chunks, order, burn, seconds_last, seconds_all) {
    draws <- bart_machine_get_posterior(model, test)$y_hat_posterior_samples
    fit <- rowMeans(draws)
    if (classes) {
      is_one <- y_test == levels(y)[1]
      error <- -mean(log(ifelse(is_one, fit, 1 - fit))); brier <- mean((fit - is_one)^2); coverage <- width <- NA
    } else {
      error <- sqrt(mean((fit - y_test)^2)); brier <- NA
      set.seed(seed)  # the same noise for every arm
      interval <- apply(draws + rnorm(length(draws)) * rep(sqrt(model$fit$kept_sigsqs), each = nrow(draws)), 1, quantile, c(0.025, 0.975))
      coverage <- mean(interval[1, ] <= y_test & y_test <= interval[2, ]); width <- mean(interval[2, ] - interval[1, ])
    }
    credible <- apply(draws, 1, quantile, c(0.025, 0.975))
    rows[[length(rows) + 1]] <<- data.frame(phase, data = name, classes, n, p = ncol(X), rep, arm, chunks, order, burn, error, brier,
      error_f = if (is.null(f_test)) NA else sqrt(mean((fit - f_test)^2)), coverage, width,
      coverage_f = if (is.null(f_test)) NA else mean(credible[1, ] <= f_test & f_test <= credible[2, ]),
      rhat = median(apply(draws[seq_len(min(100, nrow(draws))), ], 1, rhat, 4)), leaves = mean(tail(model$fit$num_leaves, 100)) / model$num_trees,
      seconds_last, seconds_all)
  }
  timed <- function(expr) { t <- system.time(model <- expr)[["elapsed"]]; list(model = model, t = t) }
  scratch <- function(rows_, burn) timed(bartMachine(X[rows_, , drop = FALSE], y[rows_], num_burn_in = burn, num_chains = 4, seed = seed))
  full <- scratch(seq_len(n), 250)
  report(full$model, "full", 1, "random", 250, full$t, full$t)
  for (burn in setdiff(burns, 250)) { s <- scratch(seq_len(n), burn); report(s$model, "short", 1, "random", burn, s$t, s$t) }
  designs <- data.frame(chunks = c(2, 5, 20, 5), order = c("random", "random", "random", "drift"))
  for (g in seq_len(nrow(designs))) {
    K <- designs$chunks[g]; order <- designs$order[g]
    place <- if (order == "random") seq_len(n) else order(xtfrm(X[[d$drift]]), seq_len(n))
    chunk <- split(place, ceiling(seq_len(n) * K / n))
    if (length(chunk[[1]]) < 10 || (classes && nlevels(droplevels(y[chunk[[1]]])) < 2) || (!classes && length(unique(y[chunk[[1]]])) < 2)) next
    first <- scratch(chunk[[1]], 250)
    report(first$model, "first", K, order, 250, first$t, first$t)
    for (burn in burns) {
      model <- first$model; all <- first$t
      for (i in 2:K) {
        u <- timed(bart_machine_update(model, X[chunk[[i]], , drop = FALSE], y[chunk[[i]]], num_burn_in = burn, seed = seed + i))
        model <- u$model; all <- all + u$t
      }
      report(model, "chunks", K, order, burn, u$t, all)
    }
    if (phase == "repeat" && order == "random") for (burn in burns) {
      kept <- full$model$num_iterations_after_burn_in / 4  # of each chain
      s <- scratch(seq_len(n), 250 + (K - 1) * (burn + kept))
      report(s$model, "equal", K, order, burn, s$t, s$t)
    }
    if (K == 20 && phase != "repeat") {
      s <- scratch(seq_len(n), 250 + (K - 1) * (250 + 50))
      report(s$model, "long", K, order, 50, s$t, s$t)
    }
  }
  do.call(rbind, rows)
}
tasks <- expand.grid(name = names(sets), rep = seq_len(reps), stringsAsFactors = FALSE)
tasks <- tasks[!file.exists(file.path(parts, sprintf("%s_%03d.csv", tasks$name, tasks$rep))), ]
done <- parallel::mclapply(seq_len(nrow(tasks)), function(i) {
  r <- tryCatch(one_replicate(tasks$name[i], tasks$rep[i]), error = function(e) paste(tasks$name[i], tasks$rep[i], conditionMessage(e)))
  if (is.character(r)) return(r)
  part <- file.path(parts, sprintf("%s_%03d.csv", tasks$name[i], tasks$rep[i]))
  write.csv(r, paste0(part, "~"), row.names = FALSE); file.rename(paste0(part, "~"), part)
  cat(format(Sys.time(), "%H:%M:%S"), tasks$name[i], tasks$rep[i], "\n")
  TRUE
}, mc.cores = workers, mc.preschedule = FALSE)
failed <- done[!vapply(done, isTRUE, NA)]
files <- list.files(parts, "csv$", full.names = TRUE)
if (length(files)) write.csv(do.call(rbind, lapply(files, read.csv)), out, row.names = FALSE)
if (length(failed)) { print(failed); quit(status = 1) }
