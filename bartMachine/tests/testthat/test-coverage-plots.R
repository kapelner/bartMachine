# Plot builders and diagnostics: every option, the error paths, and classification behaviour.

# ---- error assumptions ---------------------------------------------------------------------------------

test_that("check_assumption_homoskedasticity plots residuals against the fitted or the observed response", {
  m <- cov_reg_model()
  t_ys <- check_assumption_homoskedasticity(m, tests = "white", hetero_plot = "ys", plot = FALSE)
  expect_s3_class(attr(t_ys, "plot"), "ggplot")
  expect_equal(attr(t_ys, "plot")$labels$x, "Actual Values")
  expect_equal(attr(check_assumption_homoskedasticity(m, tests = "white", plot = FALSE), "plot")$labels$x, "Fitted Values")
  with_plot_device({
    printed <- check_assumption_error_normality(m, plot = TRUE)
  })
  expect_s3_class(attr(printed, "plot"), "ggplot")
  expect_identical(printed$test, c("shapiro_wilk", "t_test_mean_zero"))
  expect_equal(printed$p_value[2], t.test(m$residuals)$p.value)
})

test_that("the assumption checks refuse classification and bad plot types", {
  expect_error(check_assumption_error_normality(cov_class_model(), plot = FALSE), "no residuals to check")
  expect_error(check_assumption_homoskedasticity(cov_reg_model(), hetero_plot = "nope", plot = FALSE))
})

test_that("check_bart_error_assumptions(), renamed in 2.3.0, warns once per session and draws the plots of the two new checks", {
  m <- cov_reg_model()
  globals <- bartMachine:::bartMachine_globals
  warned <- get0("WARNED_OLD_NAMES", envir = globals, inherits = FALSE)
  assign("WARNED_OLD_NAMES", setdiff(warned, "check_bart_error_assumptions()"), globals)
  on.exit(assign("WARNED_OLD_NAMES", warned, globals), add = TRUE)
  expect_warning(old <- check_bart_error_assumptions(m, hetero_plot = "ys", verbose = FALSE), "renamed in bartMachine 2.3.0")
  expect_silent(check_bart_error_assumptions(m, verbose = FALSE))   # once per session
  expect_named(old, c("qq_plot", "hetero_plot"))
  expect_identical(old$qq_plot$labels$title, attr(check_assumption_error_normality(m, plot = FALSE), "plot")$labels$title)
  expect_identical(old$hetero_plot$data, attr(check_assumption_homoskedasticity(m, tests = "white", hetero_plot = "ys", plot = FALSE), "plot")$data)
  expect_error(suppressWarnings(check_bart_error_assumptions(cov_class_model(), verbose = FALSE)), "no residuals to check")
})

test_that("large residual sets are subsampled for the Shapiro-Wilk test and the summary", {
  set.seed(BART_TESTS$seed)
  n <- 5100
  X <- data.frame(x1 = runif(n), x2 = runif(n))
  y <- X$x1 + rnorm(n, sd = 0.1)
  m <- cov_fit(X, y, num_trees = 3, num_burn_in = 2, num_samples = 3)
  expect_gt(length(m$residuals), 5000)
  normality <- check_assumption_error_normality(m, plot = FALSE)
  expect_match(attr(normality, "plot")$labels$title, "shapiro-wilk")
  expect_identical(normality$n[1], 5000L)
  out <- capture.output(summary(m))
  expect_true(any(grepl("shapiro-wilk", out)))
})

# ---- plot_y_vs_yhat -------------------------------------------------------------------------------------------

test_that("plot_y_vs_yhat validates its arguments", {
  m <- cov_reg_model()
  d <- cov_data()
  expect_error(plot_y_vs_yhat(m, credible_intervals = TRUE, prediction_intervals = TRUE, verbose = FALSE),
               "not both")
  expect_error(plot_y_vs_yhat(cov_class_model(), verbose = FALSE), "for regression models")
  expect_error(plot_y_vs_yhat(m, new_data = d$X, verbose = FALSE), "Give both new_data and new_y")
  expect_error(plot_y_vs_yhat(m, new_y = d$y, verbose = FALSE), "Give both new_data and new_y")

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
  plain <- plot_y_vs_yhat(m, new_data = Xtest, new_y = ytest, verbose = FALSE)
  expect_s3_class(plain, "ggplot")
  pi_plot <- plot_y_vs_yhat(m, new_data = Xtest, new_y = ytest, prediction_intervals = TRUE, verbose = FALSE)
  expect_match(pi_plot$labels$title, "Out-of-Sample")
  ci_plot <- plot_y_vs_yhat(m, new_data = Xtest, new_y = ytest, credible_intervals = TRUE, verbose = FALSE)
  expect_match(ci_plot$labels$title, "Out-of-Sample")

  # models built without in-sample fits can still plot test data
  m_no_train <- cov_fit(d$X[1:40, ], d$y[1:40], run_in_sample = FALSE)
  expect_s3_class(plot_y_vs_yhat(m_no_train, new_data = Xtest, new_y = ytest, verbose = FALSE), "ggplot")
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
  expect_error(get_sigsqs(mc, verbose = FALSE), "get_sigsqs\\(\\) is for regression")
  expect_error(bartMachine:::plot_sigsqs_convergence_diagnostics(mc), "no sigma\\^2 draws")
})

# ---- convergence diagnostics -------------------------------------------------------------------------------

test_that("plot_convergence_diagnostics returns every requested plot on a multi-core model", {
  with_num_cores(2, {
    m <- cov_reg_model(num_samples = 12)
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
    res <- investigate_var_importance(m, type = "trees", num_replicates = 3,
                                      num_trees = 5, plot = TRUE, verbose = FALSE)
  )
  # three replicates give a standard deviation, so the plot carries error bars
  expect_true(all(is.finite(res$sd_var_props)))
  expect_true(any(vapply(res$plot$layers, function(l) inherits(l$geom, "GeomErrorbar"), logical(1))))

  with_plot_device({
    out <- capture.output(
      verbose_res <- investigate_var_importance(m, num_replicates = 2, num_trees = 3,
                                                plot = TRUE, verbose = TRUE)
    )
  })
  expect_match(paste(out, collapse = ""), "\\.\\.")
  expect_length(verbose_res$avg_var_props, m$p)

  single <- investigate_var_importance(m, num_replicates = 1, num_trees = 5,
                                       plot = TRUE, verbose = FALSE)
  expect_false(any(vapply(single$plot$layers, function(l) inherits(l$geom, "GeomErrorbar"), logical(1))))
  expect_error(investigate_var_importance(m, type = "bogus", verbose = FALSE))
})

test_that("interaction_investigator covers cut_bottom, missing-data models and printing", {
  m <- cov_reg_model()
  res <- interaction_investigator(m, num_replicates = 2, num_trees = 5, num_var_plot = Inf,
                                  cut_bottom = 0.5, plot = TRUE, verbose = FALSE)
  expect_s3_class(res$plot, "ggplot")
  expect_equal(nrow(res$interaction_counts_avg_and_sd_long), m$p * (m$p - 1) / 2 + m$p)

  with_plot_device({
    out <- capture.output(
      verbose_res <- interaction_investigator(m, num_replicates = 2, num_trees = 3,
                                              num_var_plot = 3, plot = TRUE, verbose = TRUE)
    )
  })
  expect_match(paste(out, collapse = ""), "\\.")
  expect_s3_class(verbose_res$plot, "ggplot")

  no_plot <- interaction_investigator(m, num_replicates = 1, num_trees = 5, plot = FALSE,
                                      verbose = FALSE)
  expect_null(no_plot$plot)

  d <- cov_data()
  X <- d$X
  X[1:4, 1] <- NA
  m_missing <- cov_fit(X, d$y, use_missing_data = TRUE)
  res_missing <- interaction_investigator(m_missing, num_replicates = 1, num_trees = 5,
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

test_that("pd_plot accepts integer and character j", {
  m <- cov_reg_model()
  by_int <- pd_plot(m, j = 1L, prop_data = 0.5, verbose = FALSE)
  by_name <- pd_plot(m, j = "X1", prop_data = 0.5, verbose = FALSE)
  expect_s3_class(by_int$plot, "ggplot")
  expect_match(by_name$plot$labels$x, "X1")

  with_plot_device({
    out <- capture.output(pd <- pd_plot(m, j = 2, prop_data = 0.5, verbose = TRUE))
  })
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
  expect_error(rmse_by_num_trees(cov_class_model(), num_trees = 5, verbose = FALSE), "rmse_by_num_trees\\(\\) is for regression")
})

test_that("rmse_by_num_trees evaluates a holdout set and draws error bars with replicates", {
  m <- cov_reg_model()
  rmses <- rmse_by_num_trees(m, num_trees = c(3, 5), in_sample = FALSE, holdout_share = 0.3,
                             num_replicates = 2, plot = TRUE, verbose = FALSE)
  expect_length(rmses, 2)
  expect_true(all(is.finite(rmses)))
  p <- attr(rmses, "plot")
  expect_match(p$labels$title, "Out-Of-Sample")
  expect_true(any(vapply(p$layers, function(l) inherits(l$geom, "GeomErrorbar"), logical(1))))

  with_plot_device({
    out <- capture.output(
      verbose_rmses <- rmse_by_num_trees(m, num_trees = 3, in_sample = FALSE, num_replicates = 1,
                                         plot = TRUE, verbose = TRUE)
    )
  })
  expect_match(paste(out, collapse = ""), "num_trees = 3")
  expect_false(any(vapply(attr(verbose_rmses, "plot")$layers, function(l) inherits(l$geom, "GeomErrorbar"), logical(1))))

  no_plot <- rmse_by_num_trees(m, num_trees = 3, num_replicates = 1, plot = FALSE, verbose = FALSE)
  expect_null(attr(no_plot, "plot"))
})
