# The model file of the engine (bart_machine_save / bart_machine_load), the trees kept as its bytes since 2.3.0, and the models
# of earlier versions: R objects saved by 2.2.0 (fixtures/models_2.2.0.rds, see make_models_2.2.0.R there) and files of version 1
# of the engine's format, which bart_save() of the other languages wrote before (fixtures/engine_v1, copies of bindings/reference).

reference_data <- function(kind) {
  d <- exact_fixture(test_path("fixtures", "engine_v1", kind, "data.csv"), function(file) utils::read.csv(file, stringsAsFactors = FALSE))
  d$group <- factor(d$group, levels = c("blue", "green", "red"))
  d
}

# sample_k of options.txt: 1 or 0, or -1 for the engine's default (NULL in R: drawn for binary classification only); absent, off (2.2.0)
reference_sample_k <- function(o) {
  if (is.null(o$sample_k)) return(FALSE)
  if (as.integer(o$sample_k) == -1L) return(NULL)
  as.integer(o$sample_k) == 1L
}

test_that("a saved model loads and predicts bit for bit, and its file is small", {
  set.seed(1)
  n <- 120
  X <- data.frame(x1 = runif(n), x2 = runif(n), group = factor(sample(c("b", "a", "c"), n, TRUE), levels = c("b", "a", "c")))
  y <- 3 * X$x1 + (X$group == "a") + rnorm(n, sd = 0.2)
  m <- bartMachine(X, y, num_trees = 20, num_burn_in = 50, num_samples = 200, seed = 1L, verbose = FALSE)
  file <- tempfile(fileext = ".bart")
  on.exit(unlink(file))
  expect_identical(bart_machine_save(m, file), m)
  loaded <- bart_machine_load(file)
  expect_identical(bart_machine_get_posterior(loaded, X)$y_hat_posterior_samples, bart_machine_get_posterior(m, X)$y_hat_posterior_samples)
  expect_identical(get_sigsqs(loaded), get_sigsqs(m))
  expect_identical(get_var_counts_over_chain(loaded), get_var_counts_over_chain(m))
  # saving the loaded model writes the same bytes
  again <- tempfile(fileext = ".bart")
  on.exit(unlink(again), add = TRUE)
  bart_machine_save(loaded, again)
  expect_identical(readBin(again, "raw", file.size(again)), readBin(file, "raw", file.size(file)))
  # the file is less than half the size of the arrays of the trees; the model keeps the trees as the same bytes and no longer keeps
  # the leaves' average responses (leaf_y_avg), which 2.2.0 kept besides the arrays
  arrays <- bart_forest_arrays_cpp(m$fit$forest)
  expect_lt(file.size(file), length(serialize(arrays, NULL)) / 2)
  expect_null(m$fit$forest$tree_start)
  expect_null(m$fit$forest$leaf_y_avg)
  as_in_2.2.0 <- c(m$fit$forest[setdiff(names(m$fit$forest), c("bytes", "num_samples"))], arrays,
    list(leaf_y_avg = runif(sum(arrays$split_attribute < 0L))))
  expect_lt(length(serialize(m$fit$forest, NULL)), 0.5 * length(serialize(as_in_2.2.0, NULL)))
})

bytes_of <- function(file) readBin(file, "raw", file.size(file))

test_that("a classification model loads with its labels", {
  set.seed(2)
  X <- data.frame(x1 = runif(100), x2 = runif(100))
  X$x1[c(4, 7)] <- NA
  y <- factor(ifelse(X$x2 > 0.5, "high", "low"), levels = c("high", "low"))
  m <- bartMachine(X, y, num_trees = 10, num_burn_in = 30, num_samples = 80, seed = 2L, use_missing_data = TRUE, verbose = FALSE)
  file <- tempfile(fileext = ".bart")
  on.exit(unlink(file))
  bart_machine_save(m, file)
  loaded <- bart_machine_load(file)
  expect_identical(loaded$y_levels, c("high", "low"))
  expect_identical(predict(loaded, X, type = "prob"), predict(m, X, type = "prob"))
  expect_identical(predict(loaded, X, type = "class"), predict(m, X, type = "class"))
  expect_identical(bart_predict_for_test_data(loaded, X, y)$confusion_matrix, bart_predict_for_test_data(m, X, y)$confusion_matrix)
  again <- tempfile(fileext = ".bart")
  on.exit(unlink(again), add = TRUE)
  bart_machine_save(loaded, again)
  expect_identical(bytes_of(again), bytes_of(file))
  # the labels of the file may be given; others, or these in the other order, are an error
  expect_identical(bart_machine_load(file, y_levels = c("high", "low"))$y_levels, c("high", "low"))
  expect_error(bart_machine_load(file, y_levels = c("low", "high")), "in another order. The model predicts the probability of \"high\"", fixed = TRUE)
  expect_error(bart_machine_load(file, y_levels = c("1", "0")), "The classes of the model in the file are \"high\", \"low\"", fixed = TRUE)
  expect_error(bart_machine_load(file, y_levels = c("a", "a")))
})

test_that("labels are text in the file: factors of logicals and numbers, other alphabets and encodings", {
  set.seed(4)
  X <- data.frame(x1 = runif(40), x2 = runif(40))
  file <- tempfile(fileext = ".bart")
  on.exit(unlink(file))
  latin1 <- "S\xed"
  Encoding(latin1) <- "latin1"
  for (labels in list(c("TRUE", "FALSE"), c("2", "1.5"), c("", " "), c("\u662f", "\u5426"), c(latin1, "No"), c(strrep("x", 1e5), "x"))) {
    y <- factor(ifelse(X$x1 > 0.5, labels[1], labels[2]), levels = labels)
    m <- bartMachine(X, y, num_trees = 5, num_burn_in = 10, num_samples = 20, seed = 2L, verbose = FALSE)
    bart_machine_save(m, file)
    loaded <- bart_machine_load(file, y_levels = labels)
    expect_identical(loaded$y_levels, enc2utf8(labels))
    expect_identical(as.character(predict(loaded, X, type = "class")), as.character(predict(m, X, type = "class")))
  }
  logical_y <- factor(X$x1 > 0.5, levels = c(TRUE, FALSE))
  bart_machine_save(bartMachine(X, logical_y, num_trees = 5, num_burn_in = 10, num_samples = 20, seed = 2L, verbose = FALSE), file)
  expect_identical(levels(predict(bart_machine_load(file), X, type = "class")), c("TRUE", "FALSE"))
})

test_that("files without labels take them from the user, and names nobody gave are not written", {
  reference <- test_path("fixtures", "engine_v2", "classification", "model_v2.bart")
  X <- reference_data("classification")[, c("x1", "x2", "group")]
  file <- tempfile(fileext = ".bart")
  on.exit(unlink(file))
  unnamed <- bart_machine_load(reference)
  expect_identical(unnamed$y_levels, c("1", "0"))
  bart_machine_save(unnamed, file)
  expect_identical(bytes_of(file), bytes_of(reference))
  named <- bart_machine_load(reference, y_levels = c("well", "ill"))
  expect_identical(levels(predict(named, X, type = "class")), c("well", "ill"))
  expect_identical(predict(named, X, type = "prob"), predict(unnamed, X, type = "prob"))
  bart_machine_save(named, file)
  expect_identical(bart_machine_load(file)$y_levels, c("well", "ill"))
  expect_error(bart_machine_load(reference, y_levels = c("a", "b", "c")), "two labels")
  # version 1, of 2.2, too
  old <- bart_machine_load(test_path("fixtures", "engine_v1", "classification", "model.bart"), y_levels = c("well", "ill"))
  expect_identical(predict(old, X, type = "class"), predict(named, X, type = "class"))
  # a regression has none
  expect_null(bart_machine_load(test_path("fixtures", "engine_v2", "regression", "model.bart"))$y_levels)
})

test_that("damaged labels are refused", {
  bytes <- bytes_of(test_path("fixtures", "engine_v2", "classification", "model.bart"))
  head <- bytes[seq_len(length(bytes) - 26)] # without the number of labels and the labels "1" and "0"
  integer_bytes <- function(v) as.raw(c(v %% 256, (v %/% 256) %% 256, rep(0, 6)))
  file <- tempfile(fileext = ".bart")
  on.exit(unlink(file))
  load_with <- function(...) {
    labels <- list(...)
    writeBin(c(head, integer_bytes(length(labels)), unlist(lapply(labels, function(l) c(integer_bytes(length(l)), l)))), file)
    bart_machine_load(file)
  }
  a <- charToRaw("a")
  expect_identical(load_with(a, charToRaw("b"))$y_levels, c("a", "b"))
  expect_error(load_with(), "two labels")
  expect_error(load_with(a), "two labels")
  expect_error(load_with(a, charToRaw("b"), charToRaw("c")), "two labels")
  expect_error(load_with(a, a), "same label")
  expect_error(load_with(a, as.raw(0xff)), "UTF-8")
  expect_error(load_with(as.raw(c(0xc3, 0x28)), a), "UTF-8")
  expect_error(load_with(a, as.raw(c(0x61, 0x00, 0x62))), "null character")
  writeBin(c(head, integer_bytes(2), integer_bytes(1), a, integer_bytes(60000), a), file) # a text longer than the file
  expect_error(bart_machine_load(file), "cut short")
})

test_that("a model saved by R has the bytes of the same model saved by the other languages", {
  for (kind in c("regression", "classification")) {
    d <- reference_data(kind)
    options <- utils::read.table(test_path("fixtures", "engine_v1", kind, "options.txt"), sep = "=", col.names = c("name", "value"))
    o <- stats::setNames(as.list(options$value), options$name)
    X <- d[, c("x1", "x2", "group")]
    y <- if (kind == "classification") factor(d$y, levels = c(1, 0)) else d$y
    m <- bartMachine(X, y, num_trees = o$num_trees, num_burn_in = o$num_burn_in, num_samples = o$num_samples, num_chains = o$num_chains,
      seed = as.integer(o$seed), use_missing_data = isTRUE(o$use_missing_data == 1), missing_indicators = isTRUE(o$missing_indicators == 1),
      sparse = isTRUE(o$sparse == 1), sample_k = reference_sample_k(o), verbose = FALSE) #options.txt without them: the defaults of 2.2.0; sample_k=-1 is the engine's default (binary classification only)
    from_r <- tempfile(fileext = ".bart")
    from_v1 <- tempfile(fileext = ".bart")
    bart_machine_save(m, from_r)
    # the file that bart_save() wrote in format version 1, written again in the current format (with the labels, which version 1 has not)
    bart_machine_save(bart_machine_load(test_path("fixtures", "engine_v1", kind, "model.bart"), y_levels = c("1", "0")), from_v1)
    expect_identical(readBin(from_r, "raw", file.size(from_r)), readBin(from_v1, "raw", file.size(from_v1)), info = kind)
    unlink(c(from_r, from_v1))
  }
})

test_that("files of version 1 of the format load and predict as they did", {
  for (kind in c("regression", "classification")) {
    d <- reference_data(kind)
    expected <- exact_fixture(test_path("fixtures", "engine_v1", kind, "predictions.csv"), utils::read.csv)
    m <- bart_machine_load(test_path("fixtures", "engine_v1", kind, "model.bart"), y_levels = c("1", "0"))
    means <- if (kind == "classification") predict(m, d[, c("x1", "x2", "group")], type = "prob") else predict(m, d[, c("x1", "x2", "group")])
    expect_identical(unname(means), expected$mean, info = kind)
  }
})

test_that("models saved by bartMachine 2.2.0 (trees kept as arrays) still predict and summarise", {
  f <- readRDS(test_path("fixtures", "models_2.2.0.rds"))
  expect_identical(f$version, "2.2.0")
  r <- f$regression
  expect_false(is.null(r$fit$forest$tree_start))
  expect_identical(bart_machine_get_posterior(r, f$X)$y_hat_posterior_samples, f$regression_posterior)
  expect_identical(extract_raw_node_data(r, 1), f$regression_nodes)
  expect_identical(predict(f$classification, f$X_missing, type = "prob"), f$classification_prob)
  # and can be written to the model file and to an export
  file <- tempfile(fileext = ".bart")
  on.exit(unlink(file))
  bart_machine_save(r, file)
  expect_identical(bart_machine_get_posterior(bart_machine_load(file), f$X)$y_hat_posterior_samples, f$regression_posterior)
  exported <- tempfile(fileext = ".rds")
  on.exit(unlink(exported), add = TRUE)
  bart_machine_export(r, exported)
  expect_identical(bart_machine_get_posterior(bart_machine_import(exported), f$X)$y_hat_posterior_samples, f$regression_posterior)
})

test_that("damaged files and models the file cannot hold are refused", {
  file <- tempfile(fileext = ".bart")
  on.exit(unlink(file))
  writeBin(charToRaw("not a model"), file)
  expect_error(bart_machine_load(file), "not a file of a bartMachine model")
  bytes <- readBin(test_path("fixtures", "engine_v1", "regression", "model.bart"), "raw", 10^6)
  writeBin(bytes[-length(bytes)], file)
  expect_error(bart_machine_load(file), "damaged|cut short")
  set.seed(3)
  X <- data.frame(x1 = runif(50), g = factor(sample(c("a", "b", "c"), 50, TRUE)))
  m <- bartMachine(X, X$x1 + rnorm(50), num_trees = 5, num_burn_in = 20, num_samples = 20, factor_orders = 1L, seed = 3L, verbose = FALSE)
  expect_error(bart_machine_save(m, file), "factor_orders")
})

reference_fit <- function(kind) {
  d <- reference_data(kind)
  options <- utils::read.table(test_path("fixtures", "engine_v1", kind, "options.txt"), sep = "=", col.names = c("name", "value"))
  o <- stats::setNames(as.list(options$value), options$name)
  y <- if (kind == "classification") factor(d$y, levels = c(1, 0)) else d$y
  bartMachine(d[, c("x1", "x2", "group")], y, num_trees = o$num_trees, num_burn_in = o$num_burn_in, num_samples = o$num_samples,
    num_chains = o$num_chains, seed = as.integer(o$seed), use_missing_data = isTRUE(o$use_missing_data == 1),
    missing_indicators = isTRUE(o$missing_indicators == 1), sparse = isTRUE(o$sparse == 1), sample_k = reference_sample_k(o),
    verbose = FALSE) #options.txt lists sparse and sample_k (-1: the engine's default, binary classification only); absent, they were off (2.2.0)
}

test_that("version 1 on request reproduces the bindings' reference files, and the bytes of the default are pinned", {
  # with labels version 3 is the default of a classification: model.bart; model_v2.bart is without them
  versions <- c(regression = 2L, classification = 3L)
  for (kind in names(versions)) {
    m <- reference_fit(kind)
    v1 <- readBin(test_path("fixtures", "engine_v1", kind, "model.bart"), "raw", 10^6)
    # the engine's writer in version 1: the bytes of the reference file (bindings/reference/SHA256SUMS), from the R fit and from the file
    expect_identical(bart_model_save_cpp(stored_model(m), 1L), v1, info = kind)
    file <- tempfile(fileext = ".bart")
    writeBin(v1, file)
    expect_identical(bart_model_save_cpp(stored_model(bart_machine_load(file)), 1L), v1, info = kind)
    # the default: the bytes pinned in fixtures/engine_v2 (copies of the reference models)
    bart_machine_save(m, file)
    v2 <- readBin(file, "raw", 10^6)
    expect_identical(v2, readBin(test_path("fixtures", "engine_v2", kind, "model.bart"), "raw", 10^6), info = kind)
    expect_identical(as.integer(v2[9]), versions[[kind]])
    without_labels <- if (kind == "regression") "model.bart" else "model_v2.bart"
    expect_identical(bart_model_save_cpp(stored_model(m), 2L), readBin(test_path("fixtures", "engine_v2", kind, without_labels), "raw", 10^6), info = kind)
    expect_lt(length(v2), length(v1) * 0.6)
    unlink(file)
  }
})

small_args <- list(num_trees = 10, num_burn_in = 50, num_samples = 80, num_chains = 2, seed = 3)
round_trip <- function(object) {
  file <- tempfile(fileext = ".bart")
  again <- tempfile(fileext = ".bart")
  on.exit(unlink(c(file, again)))
  bart_machine_save(object, file)
  loaded <- bart_machine_load(file)
  bart_machine_save(loaded, again)
  expect_identical(readBin(again, "raw", file.size(again)), readBin(file, "raw", file.size(file))) # what is read writes the same bytes
  expect_identical(as.integer(readBin(file, "raw", 9)[9]), 3L)
  loaded
}

test_that("the models built on the fits: version 3, the same predictions after loading", {
  set.seed(61)
  n <- 120
  X <- data.frame(x1 = runif(n), x2 = runif(n), g = factor(sample(c("a", "b", "c"), n, TRUE)))
  y <- 3 * X$x1 + (X$g == "b") + rnorm(n, sd = 0.3)
  z <- rbinom(n, 1, pnorm(X$x1 - 0.5))
  causal <- do.call(bart_machine_causal, c(list(X = X, treatment = z, y = y + z), small_args))
  lc <- round_trip(causal)
  expect_s3_class(lc, "bartMachineCausal")
  expect_identical(lc$estimates, causal$estimates)
  expect_identical(lc$ate_draws, causal$ate_draws)
  expect_identical(predict(lc, X[1:7, ])$cate_draws, predict(causal, X[1:7, ])$cate_draws)
  expect_output(print(lc), "ATE")
  given <- do.call(bart_machine_causal, c(list(X = X, treatment = z, y = y, propensity = rep(0.5, n)), small_args))
  expect_error(predict(round_trip(given), X[1:3, ]), "new_propensity")

  time <- rexp(n, 0.2 * exp(X$x1)) + 0.05
  event <- rbinom(n, 1, 0.7)
  surv <- do.call(bart_machine_survival, c(list(X = X, time = time, event = event, num_time_points = 6), small_args))
  ls <- round_trip(surv)
  expect_identical(predict(ls, X[1:4, ])$survival, predict(surv, X[1:4, ])$survival)
  expect_identical(bart_machine_hazard_ratio(ls, X, X[1:10, ]), bart_machine_hazard_ratio(surv, X, X[1:10, ]))
  expect_output(print(ls), "person-time records")
  cause <- ifelse(event == 1, 1L + (X$x2 > 0.5), 0L)
  risks <- do.call(bart_machine_competing_risks, c(list(X = X, time = time, event = cause, num_time_points = 6), small_args))
  expect_identical(predict(round_trip(risks), X[1:4, ])$incidence, predict(risks, X[1:4, ])$incidence)

  end_time <- sample(10:20, n, TRUE)
  event_times <- lapply(seq_len(n), function(i) as.numeric(which(runif(end_time[i]) < 0.1 + 0.2 * X$x1[i])))
  recurrent <- do.call(bart_machine_recurrent, c(list(X = X, event_times = event_times, end_time = end_time), small_args))
  lr <- round_trip(recurrent)
  expect_s3_class(lr, "bartMachineRecurrent")
  expect_identical(predict(lr, X, event_times, end_time)$expected_events, predict(recurrent)$expected_events)

  yh <- ifelse(X$x1 > 0.4, exp(y / 3), 0)
  hurdle <- do.call(bart_machine_hurdle, c(list(X = X, y = yh), small_args))
  lh <- round_trip(hurdle)
  expect_identical(predict(lh, X, keep_draws = TRUE), predict(hurdle, X, keep_draws = TRUE))
  expect_output(print(lh), "zeros")

  # with missing covariate values and their indicators (the wrappers' use_missing_data)
  X_missing <- X
  X_missing$x2[c(3, 9, 20)] <- NA
  with_missing <- do.call(bart_machine_hurdle, c(list(X = X_missing, y = yh, use_missing_data = TRUE, missing_indicators = TRUE), small_args))
  lm <- round_trip(with_missing)
  expect_identical(predict(lm, X_missing, keep_draws = TRUE), predict(with_missing, X_missing, keep_draws = TRUE))
})

test_that("later versions, unknown kinds and other objects are refused", {
  file <- tempfile(fileext = ".bart")
  on.exit(unlink(file))
  bytes <- readBin(test_path("fixtures", "engine_v1", "regression", "model.bart"), "raw", 10^6)
  bytes[9] <- as.raw(7)
  writeBin(bytes, file)
  expect_error(bart_machine_load(file), "later version")
  expect_error(bart_machine_save(list(), file), "takes models")
})
