# Plot builders and diagnostics: every option, the error paths, and classification behaviour.

# ---- error assumptions ---------------------------------------------------------------------------------

test_that("check_bart_error_assumptions can plot residuals against the observed response", {
  m <- cov_reg_model()
  plots <- check_bart_error_assumptions(m, hetero_plot = "ys", verbose = FALSE)
  expect_s3_class(plots$hetero_plot, "ggplot")
  expect_equal(plots$hetero_plot$labels$x, "Actual Values")
  expect_equal(check_bart_error_assumptions(m, verbose = FALSE)$hetero_plot$labels$x, "Fitted Values")

  with_plot_device({
    printed <- check_bart_error_assumptions(m, verbose = TRUE)
  })
  expect_s3_class(printed$qq_plot, "ggplot")
})

test_that("check_bart_error_assumptions refuses classification and bad plot types", {
  expect_error(check_bart_error_assumptions(cov_class_model(), verbose = FALSE), "no convergence diagnostics")
  expect_error(check_bart_error_assumptions(cov_reg_model(), hetero_plot = "nope", verbose = FALSE))
})

test_that("large residual sets are subsampled for the Shapiro-Wilk test and the summary", {
  set.seed(BART_TESTS$seed)
  n <- 5100
  X <- data.frame(x1 = runif(n), x2 = runif(n))
  y <- X$x1 + rnorm(n, sd = 0.1)
  m <- cov_fit(X, y, num_trees = 3, num_burn_in = 2, num_iterations_after_burn_in = 3)
  expect_gt(length(m$residuals), 5000)
  plots <- check_bart_error_assumptions(m, verbose = FALSE)
  expect_match(plots$qq_plot$labels$title, "shapiro-wilk")
  out <- capture.output(summary(m))
  expect_true(any(grepl("shapiro-wilk", out)))
})

# ---- plot_y_vs_yhat -------------------------------------------------------------------------------------------

test_that("plot_y_vs_yhat validates its arguments", {
  m <- cov_reg_model()
  d <- cov_data()
  expect_error(plot_y_vs_yhat(m, credible_intervals = TRUE, prediction_intervals = TRUE, verbose = FALSE),
               "Cannot plot both")
  expect_error(plot_y_vs_yhat(cov_class_model(), verbose = FALSE), "classification")
  expect_error(plot_y_vs_yhat(m, Xtest = d$X, verbose = FALSE), "Must pass both X and y")
  expect_error(plot_y_vs_yhat(m, ytest = d$y, verbose = FALSE), "Must pass both X and y")

  m_no_train <- cov_reg_model(run_in_sample = FALSE)
  expect_error(plot_y_vs_yhat(m_no_train, verbose = FALSE), "run_in_sample")
})

test_that("plot_y_vs_yhat draws plain, credible and prediction interval versions", {
  m <- cov_reg_model()
  expect_s3_class(plot_y_vs_yhat(m, verbose = FALSE), "ggplot")
  pi_plot <- plot_y_vs_yhat(m, prediction_intervals = TRUE, verbose = FALSE)
  expect_s3_class(pi_plot, "ggplot")
  expect_match(pi_plot$labels$title, "Pred. Int.")
  ci_plot <- plot_y_vs_yhat(m, credible_intervals = TRUE, verbose = FALSE)
  expect_match(ci_plot$labels$title, "Cred. Int.")
  expect_match(ci_plot$labels$title, "In-Sample")

  with_plot_device({
    printed_plain <- plot_y_vs_yhat(m, verbose = TRUE)
    printed_ci <- plot_y_vs_yhat(m, credible_intervals = TRUE, verbose = TRUE)
    printed_pi <- plot_y_vs_yhat(m, prediction_intervals = TRUE, verbose = TRUE)
  })
  expect_s3_class(printed_plain, "ggplot")
  expect_s3_class(printed_ci, "ggplot")
  expect_s3_class(printed_pi, "ggplot")
})

test_that("plot_y_vs_yhat works on held-out data and labels it out-of-sample", {
  d <- cov_data(n = 60)
  m <- cov_fit(d$X[1:40, ], d$y[1:40])
  Xtest <- d$X[41:60, ]
  ytest <- d$y[41:60]
  plain <- plot_y_vs_yhat(m, Xtest = Xtest, ytest = ytest, verbose = FALSE)
  expect_s3_class(plain, "ggplot")
  pi_plot <- plot_y_vs_yhat(m, Xtest = Xtest, ytest = ytest, prediction_intervals = TRUE, verbose = FALSE)
  expect_match(pi_plot$labels$title, "Out-of-Sample")
  ci_plot <- plot_y_vs_yhat(m, Xtest = Xtest, ytest = ytest, credible_intervals = TRUE, verbose = FALSE)
  expect_match(ci_plot$labels$title, "Out-of-Sample")

  # models built without in-sample fits can still plot test data
  m_no_train <- cov_fit(d$X[1:40, ], d$y[1:40], run_in_sample = FALSE)
  expect_s3_class(plot_y_vs_yhat(m_no_train, Xtest = Xtest, ytest = ytest, verbose = FALSE), "ggplot")
})

# ---- get_sigsqs ------------------------------------------------------------------------------------------------

test_that("get_sigsqs covers burn-in, sigma and histogram options", {
  m <- cov_reg_model()
  after <- get_sigsqs(m, verbose = FALSE)
  all_draws <- get_sigsqs(m, after_burn_in = FALSE, verbose = FALSE)
  expect_length(after, m$num_iterations_after_burn_in)
  # the full chain also holds the burn-in draws (plus the starting value)
  expect_gte(length(all_draws), m$num_gibbs)
  # the kept draws are those of the kept trees, not the last entries of the record (see test-sigsqs-kept-draws.R)
  expect_equal(as.numeric(after), as.vector(bartMachine:::get_sigsqs_by_chain(m))[seq_len(m$num_iterations_after_burn_in)])

  sigma <- get_sigsqs(m, plot_hist = TRUE, plot_sigma = TRUE, verbose = FALSE)
  expect_match(attr(sigma, "plot")$labels$title, "Sigmas")
  sigsq <- get_sigsqs(m, plot_hist = TRUE, verbose = FALSE)
  expect_match(attr(sigsq, "plot")$labels$title, "Sigma\\^2s")

  with_plot_device({
    printed <- get_sigsqs(m, plot_hist = TRUE, verbose = TRUE)
  })
  expect_s3_class(attr(printed, "plot"), "ggplot")
})

test_that("sigma^2 diagnostics are not defined for classification", {
  mc <- cov_class_model()
  expect_error(get_sigsqs(mc, verbose = FALSE), "no sigsq's for classification")
  expect_error(bartMachine:::plot_sigsqs_convergence_diagnostics(mc), "no convergence diagnostics")
})

# ---- convergence diagnostics -------------------------------------------------------------------------------

test_that("plot_convergence_diagnostics returns every requested plot on a multi-core model", {
  with_num_cores(2, {
    m <- cov_reg_model(num_iterations_after_burn_in = 12)
  })
  expect_equal(m$num_cores, 2)

  with_num_cores(2, {
    all_plots <- plot_convergence_diagnostics(m, verbose = FALSE)
  })
  expect_length(all_plots, 4)
  expect_true(all(vapply(all_plots, inherits, logical(1), what = "ggplot")))

  # the per-core separator lines are only drawn when more than one core was used
  has_vline <- function(p) any(vapply(p$layers, function(l) inherits(l$geom, "GeomVline"), logical(1)))
  expect_true(has_vline(all_plots[[3]]))
  expect_true(has_vline(all_plots[[4]]))

  with_num_cores(2, {
    with_plot_device({
      printed <- plot_convergence_diagnostics(m, verbose = TRUE)
    })
  })
  expect_length(printed, 4)
})

test_that("plot_convergence_diagnostics handles one, two and zero plots", {
  m <- cov_reg_model()
  one <- plot_convergence_diagnostics(m, plots = "tree_depths", verbose = FALSE)
  expect_length(one, 1)
  with_plot_device({
    one_printed <- plot_convergence_diagnostics(m, plots = "num_nodes", verbose = TRUE)
    two_printed <- plot_convergence_diagnostics(m, plots = c("tree_depths", "num_nodes"), verbose = TRUE)
  })
  expect_length(one_printed, 1)
  expect_length(two_printed, 2)
  expect_length(plot_convergence_diagnostics(m, plots = character(0), verbose = FALSE), 0)
  expect_error(plot_convergence_diagnostics(m, plots = "bogus", verbose = FALSE))
})

test_that("classification models skip the sigma^2 plot", {
  mc <- cov_class_model()
  expect_length(plot_convergence_diagnostics(mc, plots = "sigsqs", verbose = FALSE), 0)
  plots <- plot_convergence_diagnostics(mc, plots = c("sigsqs", "mh_acceptance"), verbose = FALSE)
  expect_length(plots, 1)
})

test_that("the MH acceptance smoother needs at least four post-burn-in points per core", {
  smooth <- bartMachine:::plot_mh_acceptance_smooth
  short <- data.frame(core = factor(c(1, 1, 1)), iter = 1:3, acceptance = c(0.1, 0.2, 0.3))
  expect_null(smooth(short))
  long <- data.frame(core = factor(rep(1, 6)), iter = 1:6, acceptance = c(0.1, 0.3, 0.2, 0.4, 0.3, 0.5))
  expect_s3_class(smooth(long), "LayerInstance")
})

test_that("shapiro_wilk_p_val swallows failures", {
  expect_null(bartMachine:::shapiro_wilk_p_val(c(1, 2)))
  expect_true(is.numeric(bartMachine:::shapiro_wilk_p_val(c(1, 2, 4, 3, 7, 5))))
})

# ---- variable importance and interactions -------------------------------------------------------------

test_that("investigate_var_importance supports 'trees', replicates and printing", {
  m <- cov_reg_model()
  out <- capture.output(
    res <- investigate_var_importance(m, type = "trees", num_replicates_for_avg = 3,
                                      num_trees_bottleneck = 5, plot = TRUE, verbose = FALSE)
  )
  # three replicates give a standard deviation, so the plot carries error bars
  expect_true(all(is.finite(res$sd_var_props)))
  expect_true(any(vapply(res$plot$layers, function(l) inherits(l$geom, "GeomErrorbar"), logical(1))))

  with_plot_device({
    out <- capture.output(
      verbose_res <- investigate_var_importance(m, num_replicates_for_avg = 2, num_trees_bottleneck = 3,
                                                plot = TRUE, verbose = TRUE)
    )
  })
  expect_match(paste(out, collapse = ""), "\\.\\.")
  expect_length(verbose_res$avg_var_props, m$p)

  single <- investigate_var_importance(m, num_replicates_for_avg = 1, num_trees_bottleneck = 5,
                                       plot = TRUE, verbose = FALSE)
  expect_false(any(vapply(single$plot$layers, function(l) inherits(l$geom, "GeomErrorbar"), logical(1))))
  expect_error(investigate_var_importance(m, type = "bogus", verbose = FALSE))
})

test_that("interaction_investigator covers cut_bottom, missing-data models and printing", {
  m <- cov_reg_model()
  res <- interaction_investigator(m, num_replicates_for_avg = 2, num_trees_bottleneck = 5, num_var_plot = Inf,
                                  cut_bottom = 0.5, plot = TRUE, verbose = FALSE)
  expect_s3_class(res$plot, "ggplot")
  expect_equal(nrow(res$interaction_counts_avg_and_sd_long), m$p * (m$p - 1) / 2 + m$p)

  with_plot_device({
    out <- capture.output(
      verbose_res <- interaction_investigator(m, num_replicates_for_avg = 2, num_trees_bottleneck = 3,
                                              num_var_plot = 3, plot = TRUE, verbose = TRUE)
    )
  })
  expect_match(paste(out, collapse = ""), "\\.")
  expect_s3_class(verbose_res$plot, "ggplot")

  no_plot <- interaction_investigator(m, num_replicates_for_avg = 1, num_trees_bottleneck = 5, plot = FALSE,
                                      verbose = FALSE)
  expect_null(no_plot$plot)

  d <- cov_data()
  X <- d$X
  X[1:4, 1] <- NA
  m_missing <- cov_fit(X, d$y, use_missing_data = TRUE)
  res_missing <- interaction_investigator(m_missing, num_replicates_for_avg = 1, num_trees_bottleneck = 5,
                                          plot = FALSE, verbose = FALSE)
  expect_equal(rownames(res_missing$interaction_counts_avg), m_missing$training_data_features_with_missing_features)
})

# ---- partial dependence ----------------------------------------------------------------------------------------

test_that("pd_plot validates j", {
  m <- cov_reg_model()
  expect_error(pd_plot(m, j = 99, verbose = FALSE), "between 1 and p")
  expect_error(pd_plot(m, j = 0, verbose = FALSE), "between 1 and p")
  expect_error(pd_plot(m, j = "not_a_feature", verbose = FALSE), "name of one of the training features")
  expect_error(pd_plot(m, j = TRUE, verbose = FALSE), "column number or column name")
})

test_that("pd_plot accepts integer and character j and prints progress", {
  m <- cov_reg_model()
  by_int <- pd_plot(m, j = 1L, prop_data = 0.5, verbose = FALSE)
  by_name <- pd_plot(m, j = "X1", prop_data = 0.5, verbose = FALSE)
  expect_s3_class(by_int$plot, "ggplot")
  expect_match(by_name$plot$labels$x, "X1")

  with_plot_device({
    out <- capture.output(pd <- pd_plot(m, j = 2, prop_data = 0.5, verbose = TRUE))
  })
  expect_match(paste(out, collapse = ""), "\\.")
  expect_s3_class(pd$plot, "ggplot")
})

test_that("pd_plot on a classification model is on the probit scale", {
  mc <- cov_class_model()
  pd <- pd_plot(mc, j = 1, prop_data = 0.5, verbose = FALSE)
  expect_match(pd$plot$labels$y, "Probits")
})

test_that("pd_plot declines to plot degenerate covariates", {
  d <- cov_data()
  X <- d$X
  X$const <- 1
  X$rare <- c(1, rep(0, nrow(X) - 1))
  m <- cov_fit(X, d$y)
  expect_warning(res <- pd_plot(m, j = "const", verbose = FALSE), "more than one unique value in this training feature")
  expect_null(res)
  # a single 1 means every requested quantile below the 95th is 0
  expect_warning(
    res2 <- pd_plot(m, j = "rare", levs = c(0.1, 0.2, 0.3), verbose = FALSE),
    "more than one unique value among the quantiles"
  )
  expect_null(res2)
})

# ---- rmse by number of trees ---------------------------------------------------------------------------------

test_that("rmse_by_num_trees refuses classification", {
  expect_error(rmse_by_num_trees(cov_class_model(), tree_list = 5, verbose = FALSE), "does not work for classification")
})

test_that("rmse_by_num_trees evaluates a holdout set and draws error bars with replicates", {
  m <- cov_reg_model()
  rmses <- rmse_by_num_trees(m, tree_list = c(3, 5), in_sample = FALSE, holdout_pctg = 0.3,
                             num_replicates = 2, plot = TRUE, verbose = FALSE)
  expect_length(rmses, 2)
  expect_true(all(is.finite(rmses)))
  p <- attr(rmses, "plot")
  expect_match(p$labels$title, "Out-Of-Sample")
  expect_true(any(vapply(p$layers, function(l) inherits(l$geom, "GeomErrorbar"), logical(1))))

  with_plot_device({
    out <- capture.output(
      verbose_rmses <- rmse_by_num_trees(m, tree_list = 3, in_sample = FALSE, num_replicates = 1,
                                         plot = TRUE, verbose = TRUE)
    )
  })
  expect_match(paste(out, collapse = ""), "num_trees = \\.\\.3")
  expect_false(any(vapply(attr(verbose_rmses, "plot")$layers, function(l) inherits(l$geom, "GeomErrorbar"), logical(1))))

  no_plot <- rmse_by_num_trees(m, tree_list = 3, num_replicates = 1, plot = FALSE, verbose = FALSE)
  expect_null(attr(no_plot, "plot"))
})
