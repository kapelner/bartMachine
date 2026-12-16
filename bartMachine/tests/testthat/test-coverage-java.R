# Direct tests of Java utility classes and of Java entry points that the R API never calls (rJava lets
# us call them directly). They pin each Java helper to base R's answer so that regressions in the
# Vector-API loops (full-width lanes *and* scalar tails) are caught.

tools_j <- function(sig, method, ...) rJava::.jcall("bartMachine/Tools", sig, method, ...)
stat_j <- function(sig, method, ...) rJava::.jcall("bartMachine/StatToolbox", sig, method, ...)

# array lengths chosen to hit the empty, scalar-tail-only, mixed and exact-multiple cases for any lane width
array_lengths <- c(0L, 1L, 3L, 37L, 64L)

java_list <- function(cls, items) {
  lst <- rJava::.jnew(cls)
  for (item in items) {
    rJava::.jcall(lst, "Z", "add", rJava::.jcast(item, "java/lang/Object"))
  }
  lst
}

# ---- Tools ---------------------------------------------------------------------------------------------------

test_that("Tools array arithmetic matches base R for every vector/tail split", {
  set.seed(BART_TESTS$seed)
  for (n in array_lengths) {
    a <- runif(n, 1, 5)
    b <- runif(n, 1, 5)
    ia <- sample.int(9L, n, replace = TRUE)
    ib <- sample.int(9L, n, replace = TRUE) - 1L

    expect_equal(tools_j("D", "max", rJava::.jarray(a)), if (n == 0) -Inf else max(a))
    expect_equal(tools_j("D", "sum_inv_array", rJava::.jarray(a)), sum(1 / a))
    expect_equal(tools_j("[D", "subtract_arrays", rJava::.jarray(a), rJava::.jarray(b)), a - b)
    expect_equal(tools_j("[D", "add_arrays", rJava::.jarray(a), rJava::.jarray(b)), a + b)
    expect_equal(tools_j("[D", "add_arrays", rJava::.jarray(a), rJava::.jarray(ia)), a + ia)
    expect_equal(tools_j("[I", "add_arrays", rJava::.jarray(ia), rJava::.jarray(ib)), ia + ib)
    expect_equal(
      tools_j("[I", "binary_add_arrays", rJava::.jarray(ia - 3L), rJava::.jarray(ib)),
      (ia - 3L) + as.integer(ib >= 1L) #the running total is kept; only the second array is made binary
    )

    weighted <- rJava::.jarray(a)
    tools_j("V", "weight_arr", weighted, 2)
    expect_equal(rJava::.jevalArray(weighted, simplify = TRUE), a / 2)
  }
})

test_that("Tools.max treats null like an empty array", {
  expect_equal(tools_j("D", "max", rJava::.jnull("[D")), -Inf)
})

test_that("Tools.StringJoin joins every supported container type", {
  expect_equal(tools_j("S", "StringJoin", rJava::.jarray(c(1.5, 2)), "; "), "1.5; 2.0")
  expect_equal(tools_j("S", "StringJoin", rJava::.jarray(c(1, 2))), "1.0, 2.0")
  expect_equal(tools_j("S", "StringJoin", rJava::.jarray(1:3), "-"), "1-2-3")
  expect_equal(tools_j("S", "StringJoin", rJava::.jarray(1:3)), "1, 2, 3")
  expect_equal(tools_j("S", "StringJoin", rJava::.jarray(c(TRUE, FALSE, TRUE))), "1, 0, 1")

  strings <- list(rJava::.jnew("java/lang/String", "x"), rJava::.jnew("java/lang/String", "y"))
  expect_equal(tools_j("S", "StringJoin", rJava::.jarray(strings, "java/lang/Object"), "+"), "x+y")
  expect_equal(tools_j("S", "StringJoin", rJava::.jarray(strings, "java/lang/Object")), "x, y")

  array_list <- java_list("java/util/ArrayList", list(rJava::.jnew("java/lang/Integer", 1L), rJava::.jnew("java/lang/String", "b")))
  expect_equal(tools_j("S", "StringJoin", array_list, "|"), "1|b")
  expect_equal(tools_j("S", "StringJoin", array_list), "1, b")

  int_list <- rJava::.jnew("it/unimi/dsi/fastutil/ints/IntArrayList")
  rJava::.jcall(int_list, "Z", "add", 3L)
  rJava::.jcall(int_list, "Z", "add", 4L)
  expect_equal(tools_j("S", "StringJoin", int_list, "/"), "3/4")
  expect_equal(tools_j("S", "StringJoin", int_list), "3, 4")

  dbl_list <- rJava::.jnew("it/unimi/dsi/fastutil/doubles/DoubleArrayList")
  rJava::.jcall(dbl_list, "Z", "add", 0.5)
  expect_equal(tools_j("S", "StringJoin", dbl_list), "0.5")

  collection <- rJava::.jcast(
    java_list("java/util/ArrayList", list(rJava::.jnew("java/lang/String", "s1"), rJava::.jnew("java/lang/String", "s2"))),
    "java/util/Collection"
  )
  expect_equal(tools_j("S", "StringJoinStrings", collection, "&"), "s1&s2")
  expect_equal(tools_j("S", "StringJoin", collection), "s1, s2")
})

test_that("Tools.StringJoin flags null inputs instead of throwing", {
  null_msg <- " NULL ARRAY "
  expect_equal(tools_j("S", "StringJoin", rJava::.jnull("[D"), ","), null_msg)
  expect_equal(tools_j("S", "StringJoin", rJava::.jnull("[I"), ","), null_msg)
  expect_equal(tools_j("S", "StringJoin", rJava::.jnull("[Ljava/lang/Object;"), ","), null_msg)
  expect_equal(tools_j("S", "StringJoin", rJava::.jnull("java/util/ArrayList"), ","), null_msg)
  expect_equal(tools_j("S", "StringJoin", rJava::.jnull("it/unimi/dsi/fastutil/ints/IntArrayList"), ","), null_msg)
})

test_that("Tools can be instantiated (it is only a bag of statics)", {
  expect_s4_class(rJava::.jnew("bartMachine/Tools"), "jobjRef")
})

# ---- StatToolbox ---------------------------------------------------------------------------------------------

test_that("StatToolbox summaries match base R for every vector/tail split", {
  set.seed(BART_TESTS$seed)
  for (n in c(2L, 3L, 37L, 64L)) {
    x <- rnorm(n)
    ix <- sample.int(1000L, n, replace = TRUE)
    expect_equal(stat_j("D", "sample_average", rJava::.jarray(x)), mean(x))
    expect_equal(stat_j("D", "sample_average", rJava::.jarray(ix)), mean(ix))
    expect_equal(stat_j("D", "sample_standard_deviation", rJava::.jarray(x)), sd(x))
    expect_equal(stat_j("D", "sample_standard_deviation", rJava::.jarray(ix)), sd(ix))
    expect_equal(stat_j("D", "sample_minimum", rJava::.jarray(x)), min(x))
    expect_equal(stat_j("D", "sample_maximum", rJava::.jarray(x)), max(x))
    expect_equal(stat_j("D", "sample_minimum", rJava::.jarray(ix)), min(ix))
    expect_equal(stat_j("D", "sample_maximum", rJava::.jarray(ix)), max(ix))
    expect_equal(stat_j("D", "sample_median", rJava::.jarray(x)), median(x))
    expect_equal(stat_j("D", "sample_variance", rJava::.jarray(x)), var(x))
    expect_equal(stat_j("I", "FindMaxIndex", rJava::.jarray(ix)), which.max(ix) - 1L)
  }
  # an odd and an even length exercise both branches of the median
  expect_equal(stat_j("D", "sample_median", rJava::.jarray(c(3, 1, 2))), 2)
  expect_equal(stat_j("D", "sample_median", rJava::.jarray(c(3, 1, 2, 10))), 2.5)

  values <- rJava::.jnew("it/unimi/dsi/fastutil/doubles/DoubleArrayList")
  for (v in c(1, 2, 6)) rJava::.jcall(values, "Z", "add", v)
  expect_equal(stat_j("D", "sample_average", values), 3)
})

test_that("StatToolbox random draws are reproducible once seeded, with either generator", {
  on.exit(stat_j("V", "setUseXoshiro", FALSE), add = TRUE)
  for (use_xoshiro in c(FALSE, TRUE)) {
    stat_j("V", "setUseXoshiro", use_xoshiro)
    stat_j("V", "setSeed", rJava::.jlong(7))
    first <- c(stat_j("D", "rand"), stat_j("I", "nextInt", 10L), stat_j("D", "sample_from_norm_dist", 5, 4))
    stat_j("V", "setSeed", rJava::.jlong(7))
    second <- c(stat_j("D", "rand"), stat_j("I", "nextInt", 10L), stat_j("D", "sample_from_norm_dist", 5, 4))
    expect_equal(first, second)
    expect_gt(first[1], 0)
    expect_lt(first[1], 1)
    expect_true(first[2] >= 0 && first[2] < 10)
  }
})

test_that("direct gamma and inverse gamma draws have the right moments, with either generator", {
  # the sampler draws sigma^2 = 1 / (theta * Gamma(k, 1)) directly (Marsaglia and Tsang, with the boost for k < 1)
  on.exit(stat_j("V", "setUseXoshiro", FALSE), add = TRUE)
  for (use_xoshiro in c(FALSE, TRUE)) {
    stat_j("V", "setUseXoshiro", use_xoshiro)
    stat_j("V", "setSeed", rJava::.jlong(11))
    for (shape in c(0.5, 3)) {
      g <- vapply(1:4000, function(i) stat_j("D", "sample_from_std_gamma", shape), numeric(1))
      expect_true(all(g > 0))
      expect_equal(mean(g), shape, tolerance = 0.08)
      expect_equal(var(g), shape, tolerance = 0.15)
    }
    # 1 / sigma^2 ~ Gamma(k, scale = theta)
    inv <- 1 / vapply(1:4000, function(i) stat_j("D", "sample_from_inv_gamma", 4, 0.5), numeric(1))
    expect_equal(mean(inv), 4 * 0.5, tolerance = 0.05)
    expect_equal(var(inv), 4 * 0.5^2, tolerance = 0.1)
  }
})

test_that("switching generators is idempotent and keeps normal draws sensible", {
  on.exit(stat_j("V", "setUseXoshiro", FALSE), add = TRUE)
  stat_j("V", "setUseXoshiro", TRUE)
  stat_j("V", "setUseXoshiro", TRUE) # no-op: already on
  draws <- vapply(1:2000, function(i) stat_j("D", "sample_from_norm_dist", 10, 9), numeric(1))
  expect_equal(mean(draws), 10, tolerance = 0.3)
  expect_equal(sd(draws), 3, tolerance = 0.3)
})

# ---- Classifier and the multi-thread Evaluate overrides (via a fitted model) -----------------------------------------------------

test_that("Evaluate scores single records and batches consistently with predict()", {
  m <- cov_reg_model()
  x <- cov_data()$X
  rec <- as.numeric(x[1, ])
  java <- m$java_bart_machine

  expected <- predict(m, x[1, , drop = FALSE], verbose = FALSE)
  expect_equal(rJava::.jcall(java, "D", "Evaluate", rJava::.jarray(rec), 1L), expected, tolerance = 1e-6)
  expect_equal(rJava::.jcall(java, "D", "Evaluate", rJava::.jarray(rec)), expected, tolerance = 1e-6)
  expect_equal(rJava::.jcall(java, "D", "EvaluateViaSampAvg", rJava::.jarray(rec), 1L), expected, tolerance = 1e-6)

  draws <- bart_machine_get_posterior(m, x[1, , drop = FALSE], verbose = FALSE)$y_hat_posterior_samples
  # the median of the draws is not their mean (regression guard: it once returned the mean)
  expect_false(isTRUE(all.equal(median(draws), mean(draws))))
  expect_equal(rJava::.jcall(java, "D", "EvaluateViaSampMed", rJava::.jarray(rec), 1L), median(draws), tolerance = 1e-8)

  batch <- rJava::.jcall(java, "[D", "Evaluate", rJava::.jarray(list(rJava::.jarray(rec), rJava::.jarray(rec)), "[D"), 1L)
  expect_equal(batch, rep(expected, 2), tolerance = 1e-6)
})

test_that("Classifier accessors and in-sample losses agree with the R-side fit", {
  m <- cov_reg_model()
  java <- m$java_bart_machine
  record <- as.numeric(m$model_matrix_training_data[1, ])

  expect_equal(rJava::.jcall(java, "I", "getP"), m$p)
  expect_equal(rJava::.jcall(java, "I", "getN"), m$n)
  expect_equal(rJava::.jcall(java, "D", "getResponseFromRecord", rJava::.jarray(record)), record[m$p + 1])

  error_type <- function(name) {
    rJava::.jcall("bartMachine/Classifier$ErrorTypes", "LbartMachine/Classifier$ErrorTypes;", "valueOf", name)
  }
  capture.output({
    l1 <- rJava::.jcall(java, "D", "calculateInSampleLoss", error_type("L1"), 1L)
    l2 <- rJava::.jcall(java, "D", "calculateInSampleLoss", error_type("L2"), 1L) # reuses the cached residuals
  })
  # the Java losses are the R-side in-sample losses (training records reach Java bit for bit)
  expect_equal(l1, m$L1_err_train, tolerance = 1e-8)
  expect_equal(l2, m$L2_err_train, tolerance = 1e-8)
  # a second request for the same loss reuses the cached residuals
  capture.output(l1_again <- rJava::.jcall(java, "D", "calculateInSampleLoss", error_type("L1"), 1L))
  expect_equal(l1_again, l1)

  expect_null(rJava::.jcall(java, "LbartMachine/Classifier;", "clone")) # the base class does not support cloning
  expect_silent(rJava::.jcall(java, "V", "setUniqueName", "coverage_test"))
})

test_that("Classifier counts the same misclassifications as the R-side confusion matrix", {
  mc <- cov_class_model()
  capture.output(
    wrong <- rJava::.jcall(
      mc$java_bart_machine, "D", "calculateInSampleLoss",
      rJava::.jcall("bartMachine/Classifier$ErrorTypes", "LbartMachine/Classifier$ErrorTypes;", "valueOf", "MISCLASSIFICATION"),
      1L
    )
  )
  expect_equal(wrong, mc$confusion_matrix[1, 2] + mc$confusion_matrix[2, 1])
})

test_that("training data round-trips bit for bit through the column-major accessors", {
  m <- cov_reg_model()
  held <- rJava::.jcall(m$java_bart_machine, "[D", "getTrainingDataColMajor")
  expect_identical(held, as.numeric(m$model_matrix_training_data)) # same doubles, predictors first and the response last

  fresh <- rJava::.jnew("bartMachine/bartMachineRegressionMultThread")
  expect_length(rJava::.jcall(fresh, "[D", "getTrainingDataColMajor"), 0)
  rJava::.jcall(fresh, "V", "setTrainingData", rJava::.jarray(held), as.integer(m$n), as.integer(m$p + 1L))
  expect_identical(rJava::.jcall(fresh, "[D", "getTrainingDataColMajor"), held)
  expect_equal(rJava::.jcall(fresh, "I", "getN"), m$n)
  expect_equal(rJava::.jcall(fresh, "I", "getP"), m$p)
})

test_that("setTrainingData rejects data that does not fit its declared shape", {
  fresh <- rJava::.jnew("bartMachine/bartMachineRegressionMultThread")
  set_data <- function(values, rows, cols) {
    rJava::.jcall(fresh, "V", "setTrainingData", values, as.integer(rows), as.integer(cols))
    rJava::.jcheck(silent = FALSE) # rJava reports a void call's exception only at the next call unless it is checked
  }
  msg <- "at least one record"
  expect_error(set_data(rJava::.jarray(c(1, 2, 3, 4)), 0, 2), msg)
  expect_error(set_data(rJava::.jarray(c(1, 2, 3, 4)), 4, 1), msg) # needs a predictor and a response
  expect_error(set_data(rJava::.jarray(c(1, 2, 3)), 2, 2), msg) # length is not rows * cols
})

test_that("Classifier reports an unwritable dump path instead of crashing", {
  m <- cov_reg_model()
  withr::local_dir(withr::local_tempdir())
  # "data_out" + title + ".csv" names a directory that does not exist, so the file cannot be opened
  expect_no_error({
    rJava::.jcall(m$java_bart_machine, "V", "dumpDataToFile", "/no/such/directory/for/coverage_test")
    rJava::.jcheck(silent = FALSE) # surface a Java exception now instead of at the next call
  })
  expect_length(list.files(".", recursive = TRUE, all.files = TRUE), 0)
})

test_that("Classifier can dump its training data to a csv", {
  m <- cov_reg_model()
  # relative paths are opened against the process working directory, so keep the file out of the test directory
  withr::local_dir(withr::local_tempdir())
  rJava::.jcall(m$java_bart_machine, "V", "dumpDataToFile", "_coverage_test")
  csv <- "data_out_coverage_test.csv"
  expect_true(file.exists(csv))
  lines <- readLines(csv)
  expect_length(lines, m$n + 1)
  expect_match(lines[1], ",y$")
})

# ---- the single-chain models behind the multi-thread ones -------------------------------------------------------

# A stand-alone chain (what the multi-thread models run once per core), built the way SetupBartModel builds one.
legacy_chain <- function(cls, response) {
  n <- length(response)
  X <- matrix(rnorm(n * 3), n, 3)
  chain <- rJava::.jnew(cls)
  rJava::.jcall(chain, "V", "setNumTrees", 5L)
  rJava::.jcall(chain, "V", "setNumGibbsBurnIn", 10L)
  rJava::.jcall(chain, "V", "setNumGibbsTotalIterations", 30L)
  rJava::.jcall(chain, "V", "setTrainingData", rJava::.jarray(as.numeric(cbind(X, response))), as.integer(n), 4L)
  rJava::.jcall(chain, "V", "setSeed", 1L)
  rJava::.jcall(chain, "V", "Build")
  rJava::.jcheck(silent = FALSE)
  list(chain = chain, record = rJava::.jarray(as.numeric(X[1, ])))
}

# The multi-thread models pool the chains' trees and predict on their own, so a chain no longer holds trees once it is
# built and cannot evaluate a record. These tests pin that: if a chain ever starts predicting, the pooled models need
# a second look (and this should become a real feature test).
test_that("a built single-chain regression model cannot evaluate: its trees are gone", {
  set.seed(BART_TESTS$seed)
  built <- legacy_chain("bartMachine/bartMachineRegression", rnorm(60))
  err <- tryCatch(rJava::.jcall(built$chain, "D", "Evaluate", built$record, 1L), error = identity)
  expect_s3_class(err, "NullPointerException")
  expect_match(conditionMessage(err), "\"tree\" is null", fixed = TRUE)
  # ... while the sampler itself ran to completion
  expect_equal(rJava::.jcall(built$chain, "I", "numSamplesAfterBurningAndThinning"), 20L)
})

test_that("a built single-chain classification model cannot evaluate either", {
  set.seed(BART_TESTS$seed)
  built <- legacy_chain("bartMachine/bartMachineClassification", rep(0:1, length.out = 60))
  err <- tryCatch(rJava::.jcall(built$chain, "D", "Evaluate", built$record, 1L), error = identity)
  expect_s3_class(err, "NullPointerException")
  expect_match(conditionMessage(err), "\"tree\" is null", fixed = TRUE)
})

test_that("the single-chain models only offer Evaluate, the pooled models carry the other evaluators", {
  method_names <- function(cls) {
    # the class is taken from an instance because Class.forName cannot see these classes through rJava's class loader
    methods <- rJava::.jcall(rJava::.jcall(rJava::.jnew(cls), "Ljava/lang/Class;", "getClass"),
                             "[Ljava/lang/reflect/Method;", "getMethods")
    unique(vapply(methods, function(m) rJava::.jcall(m, "S", "getName"), ""))
  }
  chain_methods <- method_names("bartMachine/bartMachineRegression")
  expect_true("Evaluate" %in% chain_methods)
  expect_false(any(c("EvaluateViaSampAvg", "EvaluateViaSampMed") %in% chain_methods))
  expect_true(all(c("Evaluate", "EvaluateViaSampAvg", "EvaluateViaSampMed") %in%
                    method_names("bartMachine/bartMachineRegressionMultThread")))
})

# ---- bartMachineClassificationMultThread -----------------------------------------------------------------------

test_that("classification Evaluate applies the classification rule", {
  mc <- cov_class_model()
  rec <- rJava::.jarray(as.numeric(mc$X[1, ]))
  java <- mc$java_bart_machine

  rJava::.jcall(java, "V", "setClassificationRule", 0)
  expect_equal(rJava::.jcall(java, "D", "Evaluate", rec, 1L), 1) # any probability beats a rule of 0
  rJava::.jcall(java, "V", "setClassificationRule", 1)
  expect_equal(rJava::.jcall(java, "D", "Evaluate", rec, 1L), 0) # and none beats a rule of 1
})

test_that("classification posterior draws agree across core counts", {
  mc <- cov_class_model()
  data <- rJava::.jarray(as.matrix(mc$X[1:6, ]), dispatch = TRUE)
  draws <- function(cores) {
    rJava::.jcall(mc$java_bart_machine, "[[D", "getGibbsSamplesForPrediction", data, as.integer(cores), simplify = TRUE)
  }
  one <- draws(1)
  two <- draws(2)
  expect_equal(dim(one), c(6, mc$num_iterations_after_burn_in))
  expect_equal(one, two)
  expect_true(all(one >= 0 & one <= 1))

  means <- rJava::.jcall(mc$java_bart_machine, "[D", "getPosteriorMeanForPrediction", data, 2L)
  expect_equal(means, rowMeans(one), tolerance = 1e-10)
})

test_that("classification credible intervals nest around the posterior mean", {
  mc <- cov_class_model()
  data <- rJava::.jarray(as.matrix(mc$X[1:6, ]), dispatch = TRUE)
  ci <- rJava::.jcall(mc$java_bart_machine, "[[D", "getCredibleIntervalsForPrediction", data, 0.9, 1L, simplify = TRUE)
  expect_equal(dim(ci), c(6, 2))
  expect_true(all(ci[, 1] <= ci[, 2]))
  means <- rJava::.jcall(mc$java_bart_machine, "[D", "getPosteriorMeanForPrediction", data, 1L)
  expect_true(all(means >= ci[, 1] - 1e-12 & means <= ci[, 2] + 1e-12))

  ci_r <- calc_credible_intervals(mc, mc$X[1:6, ])
  expect_equal(dim(ci_r), c(6, 2))
})

test_that("classification prediction handles empty inputs", {
  mc <- cov_class_model()
  empty <- rJava::.jarray(list(), "[D")
  expect_length(rJava::.jcall(mc$java_bart_machine, "[D", "getPosteriorMeanForPrediction", empty, 1L), 0)
  expect_equal(
    length(rJava::.jcall(mc$java_bart_machine, "[[D", "getGibbsSamplesForPrediction", empty, 1L, simplify = TRUE)), 0
  )
  expect_equal(
    length(rJava::.jcall(mc$java_bart_machine, "[[D", "getCredibleIntervalsForPrediction", empty, 0.9, 1L, simplify = TRUE)), 0
  )
})
