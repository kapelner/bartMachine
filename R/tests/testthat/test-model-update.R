# bart_machine_update(): new records in a fitted model, and the training data in exported files
set.seed(231)
n = 220
X = data.frame(a = runif(n), b = round(runif(n), 1), c = factor(sample(c("u", "v", "w"), n, TRUE)), d = rnorm(n))
y = 6 * (X$a > 0.5) + 2 * X$b + (X$c == "v") + rnorm(n, sd = 0.3)
old = 1 : 150
new = 151 : 220
labels = factor(ifelse(y > median(y), "yes", "no"), levels = c("yes", "no"))
fit = function(..., X. = X[old, ], y. = y[old]) bartMachine(X., y., num_trees = 10, num_burn_in = 60, num_samples = 50, num_chains = 2, seed = 5, verbose = FALSE, ...)
update = function(model, ..., rows = new, y. = y, X. = X, seed = 6) bart_machine_update(model, X.[rows, ], y.[rows], num_burn_in = 10, seed = seed, verbose = FALSE, ...)
same_draws = function(a, b){
  expect_identical(a$fit$forest[names(a$fit$forest)], b$fit$forest[names(a$fit$forest)])
  expect_identical(a$fit$kept_sigsqs, b$fit$kept_sigsqs)
}

test_that("an update is an ordinary model of all the records that starts where the old one ended", {
  model = fit()
  before = model
  updated = update(model)
  expect_identical(model, before)
  expect_s3_class(updated, "bartMachine")
  expect_equal(updated$n, n)
  expect_identical(updated$y, y)
  expect_equal(updated$X, X, ignore_attr = TRUE)
  expect_identical(updated$num_burn_in, 10)
  expect_identical(updated$num_iterations_after_burn_in, model$num_iterations_after_burn_in)
  expect_identical(dim(updated$fit$sigsqs), c(10L + 25L + 1L, 2L))
  expect_equal(updated$fit$sigsqs[1, ], model$fit$kept_sigsqs[c(25, 50)]) #sigma^2 of the last kept draws, on the scale of y
  expect_gt(updated$PseudoRsq, 0.9)
  expect_equal(updated$y_hat_train, predict(updated, X))
  #the priors are those of a fit from scratch to all the data
  scratch = fit(X. = X, y. = y)
  expect_equal(updated$sig_sq_est, scratch$sig_sq_est)
  expect_equal(updated$engine_settings[setdiff(names(scratch$engine_settings), "seed")], scratch$engine_settings[setdiff(names(scratch$engine_settings), "seed")])
  expect_identical(updated$fit$forest$y_max, max(y))
  #everything that works with a model works with it
  expect_output(print(updated))
  expect_identical(dim(calc_credible_intervals(updated, X[1 : 3, ])), c(3L, 2L))
  expect_length(get_sigsqs(updated), 50)
  expect_true(is.list(extract_raw_node_data(updated, g = 1)))
  expect_length(investigate_var_importance(updated, num_replicates = 1, plot = FALSE)$avg_var_props, 6)
})

test_that("the seed decides the update, whatever the number of cores", {
  model = fit()
  one = update(model)
  same_draws(one, update(model))
  expect_false(identical(one$fit$kept_sigsqs, update(model, seed = 7)$fit$kept_sigsqs))
  cores = bart_machine_num_cores()
  on.exit(set_bart_machine_num_cores(cores, verbose = FALSE))
  set_bart_machine_num_cores(3, verbose = FALSE)
  same_draws(one, update(model))
  #the next model is built from scratch
  same_draws(model, fit())
})

test_that("classification keeps the classes and starts from the sampled k", {
  model = fit(y. = labels[old])
  updated = update(model, y. = as.character(labels))
  expect_identical(updated$y_levels, c("yes", "no"))
  expect_identical(updated$y, labels)
  expect_identical(updated$fit$ks[1, ], model$fit$ks[nrow(model$fit$ks), ])
  expect_lt(updated$misclassification_error, 0.15)
  zero_one = fit(y. = factor(as.integer(labels == "yes"))[old])
  updated = update(zero_one, y. = as.integer(labels == "yes"))
  expect_identical(updated$y_levels, c("1", "0"))
  expect_gt(cor(predict(updated, X), labels == "yes"), 0.7)
  expect_error(update(model, y. = rep("maybe", n)), "maybe")
})

test_that("the options of the model stay, also through a second update and for models fitted later from scratch", {
  options = list(list(sparse = FALSE), list(num_cuts = 7), list(thin = 2), list(sample_k = TRUE, change_any_node = TRUE), list(dispersed_starts = TRUE), list(num_warm_start = 3),
    list(cov_prior_vec = c(1, 2, 3, 1, 1, 1)), list(interaction_constraints = list(c("a", "c"), "b")), list(sig_sq_est = 0.2), list(s_sq_y = "var"), list(factor_orders = 2),
    list(keep_leaf_y_avg = TRUE), list(run_in_sample = FALSE), list(k = 3, q = 0.8, nu = 4, alpha = 0.8, beta = 1.5, mh_prob_steps = c(1, 1, 1)))
  for (option in options){
    model = do.call(fit, option)
    scratch = do.call(fit, c(option, list(X. = X, y. = y)))
    updated = update(update(model, rows = 151 : 180), rows = 181 : 220)
    info = names(option)[1]
    without_seed = setdiff(names(scratch$engine_settings), "seed")
    expect_equal(updated$engine_settings[without_seed], scratch$engine_settings[without_seed], info = info)
    same = c("num_trees", "num_chains", "thin", "num_cuts", "alpha", "beta", "k", "q", "nu", "mh_prob_steps", "s_sq_y", "sig_sq_est_given", "sample_k", "sparse", "factor_orders",
      "dispersed_starts", "num_warm_start", "cov_prior_vec", "interaction_constraints", "change_any_node", "chains_follow_cores", "keep_leaf_y_avg", "run_in_sample")
    expect_equal(unclass(updated)[same], unclass(scratch)[same], info = info)
    expect_true(all(is.finite(predict(updated, X))), info = info)
  }
  arr = bartMachineArr(update(fit()), R = 2)
  expect_equal(arr[[2]]$num_burn_in, 60)
  expect_length(get_sigsqs(arr[[2]]), 50)
})

test_that("new factor levels, missing values and more rows than columns are taken in by column name", {
  more = X
  more$c = as.character(more$c)
  more$c[160 : 175] = "a_new_one"
  updated = update(fit(), X. = more[, 4 : 1]) #the columns in another order
  expect_identical(levels(updated$X$c), c("u", "v", "w", "a_new_one"))
  expect_true("c_a_new_one" %in% updated$training_data_features)
  expect_gt(cor(predict(updated, X[old, ]), y[old]), 0.95)

  gaps = X
  gaps$a[155 : 165] = NA
  expect_error(update(fit(), X. = gaps), "missing data")
  updated = update(fit(use_missing_data = TRUE, missing_indicators = TRUE), X. = gaps)
  expect_true("M_a" %in% updated$training_data_features_with_missing_features)
  expect_gt(cor(predict(updated, X[old, ]), y[old]), 0.95)

  expect_error(update(fit(cov_prior_vec = c(1, 2, 3, 1, 1, 1)), X. = more), "cov_prior_vec")
  updated = update(fit(interaction_constraints = list(c("a", "c"), "b")), X. = more)
  expect_identical(updated$engine_settings$interaction_groups, fit(interaction_constraints = list(c("a", "c"), "b"), X. = updated$X, y. = y)$engine_settings$interaction_groups)
  two = X[X$c != "w", ]
  expect_error(bart_machine_update(fit(X. = two[1 : 100, ], y. = y[X$c != "w"][1 : 100], factor_orders = 2), X[new, ], y[new], verbose = FALSE), "cannot be matched")

  #with fewer rows than columns s_sq_y = "mse" was not possible; with the new rows it is
  wide = data.frame(X, matrix(rnorm(n * 30), n))
  few = bartMachine(wide[1 : 25, ], y[1 : 25], num_trees = 10, num_burn_in = 20, num_samples = 20, seed = 1, verbose = FALSE)
  expect_identical(few$s_sq_y, "var")
  expect_identical(bart_machine_update(few, wide[26 : n, ], y[26 : n], verbose = FALSE)$s_sq_y, "mse")
})

test_that("one new record, few draws and as many chains as draws", {
  updated = update(fit(), rows = 151)
  expect_identical(updated$n, 151L)
  few = bartMachine(X[old, ], y[old], num_trees = 5, num_burn_in = 20, num_samples = 5, num_chains = 4, seed = 1, verbose = FALSE)
  expect_length(update(few)$fit$kept_sigsqs, 5)
})

test_that("what cannot be updated is refused with a reason", {
  model = fit()
  expect_error(bart_machine_update(model, X[new, ], y[old]), "one response per row")
  expect_error(bart_machine_update(model, X[0, ], numeric(0)), "no rows")
  expect_error(bart_machine_update(model, X[new, -1], y[new]), "these columns of the training data: a")
  expect_error(bart_machine_update(model, X[new, ], c(NA, y[new][-1])), "missing values")
  expect_error(bart_machine_update(model, X[new, ], as.character(y[new])), "must be numeric")
  expect_error(bart_machine_update(model, transform(X[new, ], a = as.character(a)), y[new]), "column a is numeric")
  expect_error(bart_machine_update(model, X[new, ], y[new], num_burn_in = 1), "num_burn_in")
  expect_warning(bart_machine_update(model, data.frame(X[new, ], e = 1), y[new], verbose = FALSE), "ignored: e")
  expect_error(update(fit(linear_covariates = "d")), "additions to the sampler")
  expect_error(update(fit(quantile = 0.5)), "additions to the sampler")
  expect_error(update(fit(y. = y[old] + 10, response_transform = "log")), "response_transform")
  expect_error(update(fit(y. = cut(y, 3, labels = c("l", "m", "h"))[old])), "binary classification models only")
  expect_error(update(list()), "binary classification models only")
  file = tempfile()
  bart_machine_save(model, file)
  expect_error(update(bart_machine_load(file)), "include_training_data = TRUE")
})

test_that("an exported file can hold the training data, and the imported model is updated like the original", {
  file = tempfile(fileext = ".rds")
  for (model in list(fit(), fit(y. = labels[old]), fit(cov_prior_vec = c(1, 2, 3, 1, 1, 1), num_cuts = 9, thin = 2), update(fit(use_missing_data = TRUE), rows = 151 : 160))){
    response = if (model$pred_type == "regression") y else labels
    rows = 161 : 220
    expect_null(bart_machine_export(model, file)$training_data)
    expect_error(update(bart_machine_import(file), rows = rows, y. = response), "include_training_data = TRUE")
    bart_machine_export(model, file, include_training_data = TRUE)
    exported = readRDS(file)
    expect_identical(exported$format_version, 1L)
    expect_identical(exported$training_data$X, model$X)
    imported = bart_machine_import(file)
    expect_equal(predict(imported, X), predict(model, X))
    from_file = update(imported, rows = rows, y. = response)
    original = update(model, rows = rows, y. = response)
    same_draws(from_file, original)
    expect_equal(from_file$engine_settings, original$engine_settings)
    expect_identical(from_file$num_burn_in, original$num_burn_in)
    #an imported model can be exported again with its data
    bart_machine_export(imported, file, include_training_data = TRUE)
    same_draws(update(bart_machine_import(file), rows = rows, y. = response), original)
  }
  expect_error(k_fold <- cov_importance_test(imported), "bart_machine_update\\(\\) only")
  expect_error(bart_machine_export(fit(linear_covariates = "d"), file, include_training_data = TRUE), "additions to the sampler")
  exported$training_data$y = exported$training_data$y[-1]
  expect_error(bart_machine_import(exported), "damaged")
})

test_that("a predictor that could not matter in the old records is taken up by every chain", {
  set.seed(12)
  n = 500
  p = 100
  X = as.data.frame(matrix(runif(n * p), n))
  X$V1[1 : 400] = 0.1
  y = 4 * X$V1 * X$V2 + 2 * cos(2 * pi * X$V3) + rnorm(n, sd = 0.5)
  for (seed in 1 : 3){
    first = bartMachine(X[1 : 400, ], y[1 : 400], num_chains = 4, num_samples = 400, seed = seed, verbose = FALSE)
    expect_true(all(first$fit$split_probs["V1"] == 0)) #constant: it could not split
    updated = bart_machine_update(first, X[401 : n, ], y[401 : n], seed = seed + 10, verbose = FALSE)
    splits = matrix(get_var_counts_over_chain(updated, "splits")[, "V1"], ncol = 4)
    expect_gt(min(colMeans(splits)), 0.5)
  }
})

test_that("a file whose training data still name the concentration of the sparse prior is read", {
  file = tempfile(fileext = ".rds")
  model = fit()
  bart_machine_export(model, file, include_training_data = TRUE)
  exported = readRDS(file)
  expect_named(exported$training_data$chain_ends, "k", ignore.order = TRUE)
  exported$training_data$chain_ends$concentration = c(3, 4)
  same_draws(update(bart_machine_import(exported)), update(model))
})

test_that("a long update and a long fit from scratch have the same posterior", {
  skip_on_cran()
  set.seed(7)
  n = 60
  X = data.frame(a = runif(n), b = runif(n))
  y = ifelse(X$a > 0.5, 2, 0) + 0.5 * X$b + rnorm(n, sd = 0.7)
  y[41 : 60] = y[41 : 60] * 1.5 #the range of the response changes
  chains = 16
  settings = list(num_trees = 5, num_samples = 16000, num_chains = chains, thin = 5, sparse = FALSE, verbose = FALSE)
  first = do.call(bartMachine, c(list(X[1 : 40, ], y[1 : 40], num_burn_in = 500, seed = 1), settings))
  updated = bart_machine_update(first, X[41 : 60, ], y[41 : 60], num_burn_in = 1000, seed = 2, verbose = FALSE)
  scratch = do.call(bartMachine, c(list(X, y, num_burn_in = 1000, seed = 3), settings))
  at = data.frame(a = c(0.1, 0.45, 0.55, 0.9), b = c(0.2, 0.8, 0.3, 0.6))
  #z-scores from the variation of the chains' own means: of the mean and the square of f(x), of sigma^2 and of the number of leaves
  by_chain = function(model){
    f = bart_machine_get_posterior(model, at)$y_hat_posterior_samples
    leaves = rowMeans(bartMachine:::get_tree_num_nodes_and_leaves(model))
    draws = rbind(f, f^2, log(model$fit$kept_sigsqs), leaves)
    apply(draws, 1, function(v) colMeans(matrix(v, ncol = chains)))
  }
  a = by_chain(updated)
  b = by_chain(scratch)
  z = (colMeans(a) - colMeans(b)) / sqrt((apply(a, 2, var) + apply(b, 2, var)) / chains)
  expect_lt(max(abs(z)), 4)
})
