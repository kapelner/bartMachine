
##check BART error assumptions via plot
#' Check that the Noise Is Normal with Mean Zero
#'
#' @description
#' BART for regression assumes that the noise is normal with mean zero. This tests both on the residuals of a regression model and draws
#' their normal quantile plot: the Shapiro-Wilk test of normality (on up to 5000 evenly spaced residuals, as \proglang{R}'s
#' \code{shapiro.test} allows) and the one-sample \eqn{t}-test of mean zero that \code{\link{summary.bartMachine}} prints.
#'
#' @details
#' The assumption is about the noise, not about the response: a skewed or bimodal response can have normal noise. With many rows the test also
#' rejects departures too small to matter, so look at the plot too.
#'
#' A small \eqn{p}-value does not say which remedy helps. Two to try are \code{heteroskedastic = TRUE}, since noise whose variance changes also
#' looks non-normal, and, for a positive, right-skewed response, a model of \code{log(y)}. The section "If the variance is not constant" of
#' \code{\link{check_assumption_homoskedasticity}} says when each helps, how to compare them and how to return to the scale of \code{y}. A
#' model that predicts better can still fail this test, so choose by out-of-sample performance and not by the \eqn{p}-value.
#'
#' @param bart_machine A regression model of class ``bartMachine'' that has its training data.
#' @param plot If \code{TRUE}, draws the normal quantile plot (with the Shapiro-Wilk \eqn{p}-value in its title) on the active device.
#'
#' @return A data frame with a row per test and the columns \code{test} (\code{"shapiro_wilk"}, \code{"t_test_mean_zero"}),
#'   \code{statistic}, \code{p_value} and \code{n}, with the attribute \code{"plot"}, the quantile plot (a \pkg{ggplot2} object).
#'
#' @seealso \code{\link{check_assumption_homoskedasticity}}, \code{\link{check_assumption_independence}}, \code{\link{plot_convergence_diagnostics}}
#' @author Adam Kapelner
#' @examples
#' \dontrun{
#' set.seed(11)
#' X = data.frame(matrix(runif(300 * 5), ncol = 5))
#' y = 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5] + rnorm(300)
#' bart_machine = bartMachine(X, y)
#' check_assumption_error_normality(bart_machine)
#' }
#' @export
check_assumption_error_normality = function(bart_machine, plot = TRUE){
	assert_class(bart_machine, "bartMachine")
	assert_flag(plot)
	check_model(bart_machine)
	need_training_data(bart_machine, "check_assumption_error_normality()")
	need_in_sample_fit(bart_machine, "check_assumption_error_normality()")
	if (bart_machine$pred_type != "regression"){
		stop("check_assumption_error_normality() is for regression models: a classification model has no residuals to check.", call. = FALSE)
	}
	stop_if_quantile(bart_machine, "check_assumption_error_normality()", "it does not assume normal errors.")
	if (has_nonparametric_errors(bart_machine)){
		stop("check_assumption_error_normality(): a model with nonparametric_errors = TRUE does not assume normal errors. get_error_density() shows their distribution.", call. = FALSE)
	}
	es = bart_machine$residuals
	if (length(es) < 3 || max(es) == min(es)){
		stop("check_assumption_error_normality() needs at least 3 residuals that are not all the same.", call. = FALSE)
	}
	sample_es = normality_sample(es)
	shapiro = shapiro.test(sample_es)
	centered = t.test(es)
	qq_plot = residual_qq_plot(es, shapiro$p.value)
	if (plot){
		print(qq_plot)
	}
	out = data.frame(test = c("shapiro_wilk", "t_test_mean_zero"), statistic = c(unname(shapiro$statistic), unname(centered$statistic)),
		p_value = c(shapiro$p.value, centered$p.value), n = c(length(sample_es), length(es)), stringsAsFactors = FALSE)
	attr(out, "plot") = qq_plot
	out
}

##private: the normal quantile plot of the residuals, with the Shapiro-Wilk p-value in its title. The dashed reference line passes through
##the first and third quartiles, as qqline() draws it (the residuals are not standardized, so a line y = x would be meaningless).
residual_qq_plot = function(es, normal_p_val){
	n = length(es)
	qq_df = data.frame(
		theoretical = qnorm(ppoints(n)),
		sample = sort(es)
	)
	qq_y = quantile(es, c(0.25, 0.75), names = FALSE)
	qq_x = qnorm(c(0.25, 0.75))
	qq_slope = diff(qq_y) / diff(qq_x)
	qq_intercept = qq_y[1] - qq_slope * qq_x[1]
	ggplot2::ggplot(qq_df, ggplot2::aes(x = theoretical, y = sample)) +
		ggplot2::geom_point(color = "blue") +
		ggplot2::geom_abline(slope = qq_slope, intercept = qq_intercept, linetype = "dashed") +
		ggplot2::labs(
			title = paste("Assessment of Normality\n", "p-val for shapiro-wilk test of normality of residuals:", round(normal_p_val, 3)),
			x = "Theoretical Quantiles",
			y = "Sample Quantiles"
		)
}

##private: the residuals against the fitted values ("yhats") or the actual values ("ys")
residual_plot = function(y, fitted, hetero_plot){
	es = y - fitted
	if (hetero_plot == "yhats"){
		hetero_df = data.frame(x = fitted, residual = es)
		x_label = "Fitted Values"
	} else {
		hetero_df = data.frame(x = y, residual = es)
		x_label = "Actual Values"
	}
	ggplot2::ggplot(hetero_df, ggplot2::aes(x = x, y = residual)) +
		ggplot2::geom_point(color = "blue") +
		ggplot2::geom_hline(yintercept = 0, color = "black") +
		ggplot2::labs(
			title = "Assessment of Heteroskedasticity\nFitted vs residuals",
			x = x_label,
			y = "Residuals"
		)
}

##private function for plotting tree depths
plot_tree_depths = function(bart_machine){
	
	tree_depths_after_burn_in = get_tree_depths(bart_machine)

	num_after_burn_in = nrow(tree_depths_after_burn_in)
	num_trees = ncol(tree_depths_after_burn_in)
	iter = seq_len(num_after_burn_in)
	tree_df = data.frame(
		iter = rep(iter, times = num_trees),
		tree = factor(rep(seq_len(num_trees), each = num_after_burn_in)),
		depth = as.vector(tree_depths_after_burn_in)
	)
	row_mins = matrixStats::rowMins(tree_depths_after_burn_in)
	row_maxs = matrixStats::rowMaxs(tree_depths_after_burn_in)
	summary_df = data.frame(
		iter = iter,
		mean = engine_row_means(tree_depths_after_burn_in),
		min = row_mins,
		max = row_maxs
	)
	
	p = ggplot2::ggplot(tree_df, ggplot2::aes(x = iter, y = depth, group = tree)) +
		ggplot2::geom_line(color = "gray70", alpha = 0.4) +
		ggplot2::geom_line(
			data = summary_df,
			ggplot2::aes(x = iter, y = mean),
			color = "blue",
			linewidth = 1,
			inherit.aes = FALSE
		) +
		ggplot2::geom_line(
			data = summary_df,
			ggplot2::aes(x = iter, y = min),
			color = "black",
			inherit.aes = FALSE
		) +
		ggplot2::geom_line(
			data = summary_df,
			ggplot2::aes(x = iter, y = max),
			color = "black",
			inherit.aes = FALSE
		) +
		ggplot2::labs(
			title = "Tree Depth by MCMC Iteration After Burn-in",
			x = "MCMC Iteration",
			y = "Tree Depth for all chains"
		)
	
	num_chains = bart_machine_get_num_chains(bart_machine)
	if (num_chains > 1){
		core_lines = (1 : (num_chains - 1)) *
			bart_machine$num_iterations_after_burn_in / num_chains
		p = p + ggplot2::geom_vline(xintercept = core_lines, color = "gray")
	}
	
	p
}

#private function: the subtitle of the sigsq plot with the rank-normalised split R-hat and bulk / tail ESS of sigma^2
#over the chains (see bart_machine_convergence_diagnostics)
sigsq_rhat_subtitle = function(bart_machine, rhat_threshold = 1.01){
	stats = tryCatch(convergence_stats(get_sigsqs_by_chain(bart_machine)), error = function(e) NULL)
	if (is.null(stats) || is.na(stats[["rhat"]])){
		return("split R-hat: not available (too few draws per chain)")
	}
	num_chains = bart_machine_get_num_chains(bart_machine)
	paste0(
		"split R-hat = ", formatC(stats[["rhat"]], format = "f", digits = 3),
		ifelse(stats[["rhat"]] > rhat_threshold, paste0(" (> ", rhat_threshold, "!)"), ""),
		", ESS bulk = ", round(stats[["ess_bulk"]]), ", ESS tail = ", round(stats[["ess_tail"]]),
		" (", num_chains, ifelse(num_chains == 1, " chain: its halves compared)", " chains)")
	)
}

#private function: the number of Gibbs chains of a model (models built before num_chains existed ran one chain per core)
bart_machine_get_num_chains = function(bart_machine){
	if (is.null(bart_machine$num_chains)) bart_machine$num_cores else bart_machine$num_chains
}

#private function: the thinning of a model's chains (models built before thin existed were not thinned)
bart_machine_get_thin = function(bart_machine){
	if (is.null(bart_machine$thin)) 1L else as.integer(bart_machine$thin)
}

#private function for getting tree depths to plot
get_tree_depths = function(bart_machine){
	check_model(bart_machine)
	bart_tree_shapes_cpp(bart_machine$fit$forest)$depths #a row per kept sample (in chain order), a column per tree
}

#private function for plotting number of nodes in the trees
plot_tree_num_nodes = function(bart_machine){
	
	tree_num_nodes_and_leaves_after_burn_in = get_tree_num_nodes_and_leaves(bart_machine)

	num_after_burn_in = nrow(tree_num_nodes_and_leaves_after_burn_in)
	num_trees = ncol(tree_num_nodes_and_leaves_after_burn_in)
	iter = seq_len(num_after_burn_in)
	tree_df = data.frame(
		iter = rep(iter, times = num_trees),
		tree = factor(rep(seq_len(num_trees), each = num_after_burn_in)),
		num_nodes = as.vector(tree_num_nodes_and_leaves_after_burn_in)
	)
	row_mins = matrixStats::rowMins(tree_num_nodes_and_leaves_after_burn_in)
	row_maxs = matrixStats::rowMaxs(tree_num_nodes_and_leaves_after_burn_in)
	summary_df = data.frame(
		iter = iter,
		mean = engine_row_means(tree_num_nodes_and_leaves_after_burn_in),
		min = row_mins,
		max = row_maxs
	)
	
	p = ggplot2::ggplot(tree_df, ggplot2::aes(x = iter, y = num_nodes, group = tree)) +
		ggplot2::geom_line(color = "gray70", alpha = 0.4) +
		ggplot2::geom_line(
			data = summary_df,
			ggplot2::aes(x = iter, y = mean),
			color = "blue",
			linewidth = 1,
			inherit.aes = FALSE
		) +
		ggplot2::geom_line(
			data = summary_df,
			ggplot2::aes(x = iter, y = min),
			color = "black",
			inherit.aes = FALSE
		) +
		ggplot2::geom_line(
			data = summary_df,
			ggplot2::aes(x = iter, y = max),
			color = "black",
			inherit.aes = FALSE
		) +
		ggplot2::labs(
			title = "Tree Num Nodes And Leaves by\nMCMC Iteration After Burn-in",
			x = "MCMC Iteration",
			y = "Tree Num Nodes and Leaves for all chains"
		)
	
	num_chains = bart_machine_get_num_chains(bart_machine)
	if (num_chains > 1){
		core_lines = (1 : (num_chains - 1)) *
			bart_machine$num_iterations_after_burn_in / num_chains
		p = p + ggplot2::geom_vline(xintercept = core_lines, color = "gray")
	}
	
	p
}
##private function for getting the number of nodes in the trees
get_tree_num_nodes_and_leaves = function(bart_machine){
	check_model(bart_machine)
	bart_tree_shapes_cpp(bart_machine$fit$forest)$num_nodes #a row per kept sample (in chain order), a column per tree
}

#private function for plotting the MH acceptance proportions by chain
plot_mh_acceptance_reject = function(bart_machine){
	
	mh_acceptance_reject = get_mh_acceptance_reject(bart_machine)
	a_r_before_burn_in = mh_acceptance_reject[["a_r_before_burn_in"]]
	a_r_before_burn_in_avg_over_trees = rowSums(a_r_before_burn_in) / bart_machine$num_trees #same bits: counts of accepted steps (0 / 1), exact
	
	num_chains = bart_machine_get_num_chains(bart_machine)
	a_r_after_burn_in_avgs_over_trees = list()
	for (c in 1 : num_chains){
		a_r_after_burn_in = mh_acceptance_reject[["a_r_after_burn_in"]][[c]]
		a_r_after_burn_in_avgs_over_trees[[c]] = rowSums(a_r_after_burn_in) / bart_machine$num_trees #same bits: counts of accepted steps (0 / 1), exact
	}	
	
	num_after_burn_in_per_core = length(a_r_after_burn_in_avgs_over_trees[[1]])
	num_gibbs_per_core = bart_machine$num_burn_in + num_after_burn_in_per_core

	burn_in_df = data.frame(
		iter = seq_len(bart_machine$num_burn_in), #there may be none
		acceptance = a_r_before_burn_in_avg_over_trees
	)
	after_iter = (bart_machine$num_burn_in + 1) : num_gibbs_per_core
	after_df = do.call(
		rbind,
		lapply(1 : num_chains, function(c){
			data.frame(
				iter = after_iter,
				acceptance = a_r_after_burn_in_avgs_over_trees[[c]],
				core = factor(c) #the chain
			)
		})
	)
	
	p = ggplot2::ggplot() +
		ggplot2::geom_point(
			data = burn_in_df,
			ggplot2::aes(x = iter, y = acceptance),
			color = "grey"
		) +
		ggplot2::geom_line(
			data = burn_in_df,
			ggplot2::aes(x = iter, y = acceptance),
			color = "black",
			linewidth = 0.8
		) +
		ggplot2::geom_point(
			data = after_df,
			ggplot2::aes(x = iter, y = acceptance, color = core),
			alpha = 0.7
		) +
		ggplot2::geom_line(
			data = after_df,
			ggplot2::aes(x = iter, y = acceptance, color = core),
			linewidth = 0.8,
			alpha = 0.7
		) +
		ggplot2::geom_vline(xintercept = bart_machine$num_burn_in, color = "grey") +
		ggplot2::scale_color_manual(values = COLORS[(seq_len(num_chains) - 1) %% length(COLORS) + 1]) +
		ggplot2::coord_cartesian(ylim = c(0, 1)) +
		ggplot2::labs(
			title = "Percent Acceptance by MCMC Iteration",
			x = "MCMC Iteration",
			y = "% of Trees Accepting",
			color = "Chain"
		)

	smooth_layer <- plot_mh_acceptance_smooth(after_df)
	if (!is.null(smooth_layer)) {
		p <- p + smooth_layer
	}

	p
}

## helper to only smooth cores with enough data
plot_mh_acceptance_smooth <- function(after_df) {
  counts <- table(after_df$core)
  valid_cores <- names(counts[counts >= 4])
  if (length(valid_cores) == 0) {
    return(NULL)
  }
  smooth_df <- after_df[after_df$core %in% valid_cores, , drop = FALSE]
  smooth_layer <- tryCatch(
    suppressMessages(
      ggplot2::geom_smooth(
        data = smooth_df,
        ggplot2::aes(x = iter, y = acceptance, color = core),
        method = "loess",
        formula = y ~ x,
        se = FALSE,
        linewidth = 1
      )
    ),
    error = function(e) NULL
  )
  smooth_layer
}

##private function for getting the MH acceptance proportions by chain
get_mh_acceptance_reject = function(bart_machine){
	check_model(bart_machine)
	mh_record = bart_machine$fit$mh_record #iterations 0, 1, ... x trees x chains: 2 * step + (1 if the proposal was accepted)
	if (is.null(mh_record)){
		stop("An imported model has no record of the Metropolis-Hastings acceptances.", call. = FALSE)
	}
	bart_acceptances_cpp(mh_record, as.integer(bart_machine$num_burn_in))
}

#plot y vs yhat for training or test data
#' Plot the fitted Versus Actual Response
#'
#' @description
#' Generates a plot actual versus fitted values and corresponding credible intervals or prediction intervals for the fitted values.
#' @param bart_machine An object of class ``bartMachine''.
#' @param new_data Optional argument for test data. If included, BART computes fitted values at the rows of \code{new_data}. Else, the fitted values from the training data are used.
#' @param new_y Optional argument for test data. Vector of observed values corresponding to the rows of \code{new_data} to be plotted against the predictions for the rows of \code{new_data}.
#' @param credible_intervals If TRUE, Bayesian credible intervals are computed using the quantiles of the posterior distribution of \eqn{\hat{f}(x)}. See \code{\link{calc_credible_intervals}} for details.
#' @param prediction_intervals If TRUE, Bayesian predictive intervals are computed using the a draw of from \eqn{\hat{f}(x)}. See \code{\link{calc_prediction_intervals}} for details.
#' @param conf_level Desired level of confidence for credible or prediction intervals.
#' @param verbose If TRUE, prints plots to the active device.
#' @param \dots Only accepts the names that arguments had before version 2.1.0, with a warning; they become errors in 4.0.0. Anything else is an error.
#'
#' @return
#' None.
#'
#' @seealso
#' \code{\link{bart_machine_get_posterior}}, \code{\link{calc_credible_intervals}}, \code{\link{calc_prediction_intervals}}
#'
#' @author
#' Adam Kapelner
#'
#' @note
#' This function is parallelized by the number of cores set in \code{\link{set_bart_machine_num_cores}}.
#'
#' @examples
#' \dontrun{
#' #generate linear data
#' set.seed(11)
#' n  = 500
#' p = 3
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 3*X[ ,1] + 2*X[ ,2] +X[ ,3] + rnorm(n)
#' 
#' ##build BART regression model
#' bart_machine = bartMachine(X, y)
#' 
#' ##generate plot
#' plot_y_vs_yhat(bart_machine)
#' 
#' #generate plot with prediction bands
#' plot_y_vs_yhat(bart_machine, prediction_intervals = TRUE)
#' }
#' @export
plot_y_vs_yhat = function(bart_machine, new_data = NULL, new_y = NULL, credible_intervals = FALSE, prediction_intervals = FALSE, conf_level = 0.95, verbose = TRUE, ...){
  accept_old_names(list(...))
  assert_class(bart_machine, "bartMachine")
  assert_data_frame(new_data, null.ok = TRUE)
  if (!is.null(new_y)) assert_atomic_vector(new_y)
  assert_flag(credible_intervals)
  assert_flag(prediction_intervals)
  assert_number(conf_level, lower = 0, upper = 1)
  assert_flag(verbose)

	check_model(bart_machine)
	if (is.null(new_data)){
		need_training_data(bart_machine, "plot_y_vs_yhat()")
	}
	
	if( (!bart_machine$run_in_sample) & (is.null(new_data) | is.null(new_y)) ){
		stop("Without new_data and new_y, plot_y_vs_yhat() plots the training data, which needs a model built with run_in_sample = TRUE; or give new_data and new_y.", call. = FALSE)
	}
  
	if (credible_intervals && prediction_intervals){
		stop("Set credible_intervals or prediction_intervals to TRUE, not both.", call. = FALSE)
	}
	if (bart_machine$pred_type == "classification"){
		stop("plot_y_vs_yhat() is for regression models.", call. = FALSE)
	}
  	if( (is.null(new_data) & !is.null(new_y)) | (!is.null(new_data) & is.null(new_y)) ){
    	stop("Give both new_data and new_y (or neither, for the training data).", call. = FALSE)
  	}
	
	if (is.null(new_data) & is.null(new_y)){
		new_data = training_data(bart_machine)
		new_y = response_on_prediction_scale(bart_machine)
		y_hat = if (models_log_response(bart_machine)) predict(bart_machine, new_data, verbose = FALSE) else bart_machine$y_hat_train
		in_sample = TRUE
	} else {
		predict_obj = bart_predict_for_test_data(bart_machine, new_data, new_y, verbose = verbose)
		y_hat = predict_obj$y_hat
		in_sample = FALSE
	}
	
	plot_obj = NULL
	if (credible_intervals){
		credible_intervals = calc_credible_intervals(bart_machine, new_data, conf_level)
		ci_a = credible_intervals[, 1]
		ci_b = credible_intervals[, 2]
		y_in_ppi = new_y >= ci_a & new_y <= ci_b
		prop_ys_in_ppi = sum(y_in_ppi) / length(y_in_ppi) #same bits: a count of logicals (an integer) divided once
		
		plot_title = paste(
			ifelse(in_sample, "In-Sample", "Out-of-Sample"),
			" Fitted vs. Actual Values\nwith ",
			round(conf_level * 100),
			"% Cred. Int.'s (",
			round(prop_ys_in_ppi * 100, 2),
			"% coverage)",
			sep = ""
		)
		min_val = min(min(new_y), min(y_hat))
		max_val = max(max(new_y), max(y_hat))
		plot_df = data.frame(
			actual = new_y,
			fitted = y_hat,
			lower = ci_a,
			upper = ci_b,
			in_interval = factor(y_in_ppi, levels = c(TRUE, FALSE))
		)
		p = ggplot2::ggplot(plot_df, ggplot2::aes(x = actual, y = fitted)) +
			ggplot2::geom_segment(
				ggplot2::aes(xend = actual, y = lower, yend = upper),
				color = "gray54",
				linewidth = 0.3
			) +
			ggplot2::geom_point(
				ggplot2::aes(color = in_interval, shape = in_interval),
				size = 1.6
			) +
			ggplot2::scale_color_manual(values = c("TRUE" = "darkblue", "FALSE" = "red")) +
			ggplot2::scale_shape_manual(values = c("TRUE" = 16, "FALSE" = 4)) +
			ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
			ggplot2::coord_cartesian(xlim = c(min_val, max_val), ylim = c(min_val, max_val)) +
			ggplot2::labs(
				title = plot_title,
				x = "Actual Values",
				y = "Fitted Values",
				color = "In Interval",
				shape = "In Interval"
			)
		if (verbose){
			print(p)
		}
		plot_obj = p
	} else if (prediction_intervals){
		prediction_intervals = calc_prediction_intervals(bart_machine, new_data, conf_level)
		ci_a = prediction_intervals[, 1]
		ci_b = prediction_intervals[, 2]
		y_in_ppi = new_y >= ci_a & new_y <= ci_b
		prop_ys_in_ppi = sum(y_in_ppi) / length(y_in_ppi) #same bits: a count of logicals (an integer) divided once
		
		plot_title = paste(
			ifelse(in_sample, "In-Sample", "Out-of-Sample"),
			" Fitted vs. Actual Values\nwith ",
			round(conf_level * 100),
			"% Pred. Int.'s (",
			round(prop_ys_in_ppi * 100, 2),
			"% coverage)",
			sep = ""
		)
		min_val = min(min(new_y), min(y_hat))
		max_val = max(max(new_y), max(y_hat))
		plot_df = data.frame(
			actual = new_y,
			fitted = y_hat,
			lower = ci_a,
			upper = ci_b,
			in_interval = factor(y_in_ppi, levels = c(TRUE, FALSE))
		)
		p = ggplot2::ggplot(plot_df, ggplot2::aes(x = actual, y = fitted)) +
			ggplot2::geom_segment(
				ggplot2::aes(xend = actual, y = lower, yend = upper),
				color = "gray54",
				linewidth = 0.3
			) +
			ggplot2::geom_point(
				ggplot2::aes(color = in_interval, shape = in_interval),
				size = 1.6
			) +
			ggplot2::scale_color_manual(values = c("TRUE" = "darkblue", "FALSE" = "red")) +
			ggplot2::scale_shape_manual(values = c("TRUE" = 16, "FALSE" = 4)) +
			ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
			ggplot2::coord_cartesian(xlim = c(min_val, max_val), ylim = c(min_val, max_val)) +
			ggplot2::labs(
				title = plot_title,
				x = "Actual Values",
				y = "Fitted Values",
				color = "In Interval",
				shape = "In Interval"
			)
		if (verbose){
			print(p)
		}
		plot_obj = p
	} else {
		min_val = min(min(new_y), min(y_hat))
		max_val = max(max(new_y), max(y_hat))
		plot_df = data.frame(actual = new_y, fitted = y_hat)
		p = ggplot2::ggplot(plot_df, ggplot2::aes(x = actual, y = fitted)) +
			ggplot2::geom_point(color = "blue") +
			ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
			ggplot2::coord_cartesian(xlim = c(min_val, max_val), ylim = c(min_val, max_val)) +
			ggplot2::labs(
				title = "Fitted vs. Actual Values",
				x = "Actual Values",
				y = "Fitted Values"
			)
		if (verbose){
			print(p)
		}
		plot_obj = p
	}
	invisible(plot_obj)
}

##get sigsqs and plot a histogram, if desired
#' Get Posterior Error Variance Estimates
#'
#' @description
#' Returns the posterior estimates of the error variance from the Gibbs samples with an option to create a histogram of the posterior estimates of the error variance  with a credible interval overlaid.
#' @param bart_machine An object of class ``bartMachine''.
#' @param after_burn_in If TRUE (default), the \code{num_samples} \eqn{\sigma^2} draws that go with the
#' kept trees are returned (see Value). If FALSE, the whole record of the \eqn{\sigma^2} draws is returned, which includes
#' the burn-in of the first chain only (see Value).
#' @param plot_hist If TRUE, a histogram of the posterior \eqn{\sigma^2} draws is generated.
#' @param conf_level Confidence level for credible interval on histogram.
#' @param plot_sigma If TRUE, plots \eqn{\sigma} instead of \eqn{\sigma^2}.
#' @param verbose If TRUE, prints plots to the active device.
#' @param \dots Only accepts the names that arguments had before version 2.1.0, with a warning; they become errors in 4.0.0. Anything else is an error.
#'
#' @return
#' Returns a vector of posterior \eqn{\sigma^2} draws (for a quantile model, of the variance of its asymmetric Laplace errors, which is not the noise of the
#' response; see the section ``Quantile regression'' in \code{\link{bartMachine}}). For a model with \code{nonparametric_errors = TRUE}, they are the draws of the variance of the
#' errors, that of the whole mixture. Each of the \code{num_chains} Gibbs chains runs \code{num_burn_in}
#' iterations and then \eqn{m} = \code{ceiling(num_samples / num_chains)} more, and the model keeps the trees of
#' those last \eqn{m} iterations, pooled in chain order with the last chain cut short when \code{num_samples}
#' is not a multiple of \code{num_chains}.
#'
#' With \code{after_burn_in = TRUE}, the vector has length \code{num_samples} and entry \eqn{g} is the
#' \eqn{\sigma^2} drawn in the same Gibbs iteration as the trees of kept sample \eqn{g}, i.e. the order is that of the columns of
#' \code{\link{bart_machine_get_posterior}}'s \code{y_hat_posterior_samples}. These are the draws averaged in the
#' ``avg sigsq'' of \code{\link{summary.bartMachine}} (not for a heteroskedastic model, see below) and used by \code{\link{calc_prediction_intervals}}.
#'
#' For a model with \code{heteroskedastic = TRUE} all draws are one constant, the squared range of the training responses (of their logarithms with
#' \code{response_transform = "log"}), and not a variance of the noise: the trees are fitted to responses scaled to a range of 1, where \eqn{\sigma^2} is
#' fixed at 1 and the second forest has all of the variance. The noise of each row, which the prediction intervals use, is given by
#' \code{\link{bart_machine_get_sd_posterior}}, and \code{\link{summary.bartMachine}} prints its range.
#'
#' With \code{after_burn_in = FALSE}, the vector is the whole record: the first chain's starting value, its \code{num_burn_in}
#' burn-in draws, its \eqn{m} kept draws and one final draw (whose trees are not kept), followed by the \eqn{m} post burn-in
#' draws of each other chain (their burn-in draws are not included). Its length is
#' \code{1 + num_burn_in + num_chains * m}. With one chain, the kept draws are entries \code{num_burn_in + 1 + 1:m}.
#' With thinning (\code{thin = k} in \code{\link{bartMachine}}) every sweep is recorded, so \eqn{m} is replaced by \eqn{km}
#' in this record (also in its length), and within each chain's \eqn{km} post burn-in draws the kept ones are the last of
#' every \eqn{k}, entries \eqn{k, 2k, \ldots, km}.
#' (Before version 1.4.5, \code{after_burn_in = TRUE} returned the last \code{num_samples} entries of this
#' record, which included the first chain's final draw and, when \code{num_samples} is not a multiple of
#' \code{num_chains}, did not line up with the kept trees.)
#'
#' @seealso
#' \code{\link{get_sigsqs}}
#'
#' @author
#' Adam Kapelner
#'
#' @examples
#' \dontrun{
#' #generate Friedman data
#' set.seed(11)
#' n  = 300
#' p = 5
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##build BART regression model
#' bart_machine = bartMachine(X, y)
#' 
#' #get posterior sigma^2's after burn-in and plot
#' sigsqs = get_sigsqs(bart_machine, plot_hist = TRUE)
#' }
#' @export
get_sigsqs = function(bart_machine, after_burn_in = TRUE, plot_hist = FALSE, conf_level = .95, plot_sigma = F, verbose = TRUE, ...){
  accept_old_names(list(...))
  assert_class(bart_machine, "bartMachine")
  assert_flag(after_burn_in)
  assert_flag(plot_hist)
  assert_number(conf_level, lower = 0, upper = 1)
  assert_flag(plot_sigma)
  assert_flag(verbose)

	check_model(bart_machine, soft_ok = TRUE)
	
	if (bart_machine$pred_type == "classification"){
		stop("get_sigsqs() is for regression models: a classification model has no sigma^2.", call. = FALSE)
	}
	
	#the draws that go with the kept trees: the first chain's kept draws, then every other chain's (see get_sigsqs_by_chain)
	sigsqs_after_burnin = get_sigsqs_after_burn_in(bart_machine)
	
	if(plot_hist){
    if(plot_sigma){
      var_est_to_plot = sqrt(sigsqs_after_burnin)
    }
    else{
      var_est_to_plot = sigsqs_after_burnin
    }

	  ppi_a = quantile(var_est_to_plot, (.5 - conf_level/2))
	  ppi_b = quantile(var_est_to_plot, (.5 + conf_level/2))
	  plot_df = data.frame(var_est = var_est_to_plot)
	  plot_title = paste("Histogram of ", ifelse(plot_sigma ==T, "Sigmas", "Sigma^2s"),  " After Burn-in", sep = "")
	  plot_xlab = paste(
	  	"Avg = ",
	  	round(engine_mean(var_est_to_plot, na_rm = TRUE), 2),
	  	", ",
	  	100 * conf_level,
	  	"% Credible Interval = [",
	  	round(ppi_a, 2),
	  	", ",
	  	round(ppi_b, 2),
	  	"]",
	  	sep = ""
	  )
	  p = ggplot2::ggplot(plot_df, ggplot2::aes(x = var_est)) +
	  	ggplot2::geom_histogram(bins = 100, fill = "gray70", color = "white") +
	  	ggplot2::geom_vline(xintercept = engine_mean(var_est_to_plot, na_rm = TRUE), color = "blue") +
	  	ggplot2::geom_vline(xintercept = c(ppi_a, ppi_b), color = "red") +
	  	ggplot2::labs(title = plot_title, x = plot_xlab, y = "Count")
	  if (verbose){
	  	print(p)
	  }
	}
  
	if (after_burn_in){
		sigsqs_out = sigsqs_after_burnin
	} else {
		sigsqs_out = get_sigsqs_record(bart_machine) #the whole record (see Value)
	}
	if (plot_hist){
		attr(sigsqs_out, "plot") = p
	}
	return(sigsqs_out)
}

#private function for plotting convergence diagnostics for sigma^2
plot_sigsqs_convergence_diagnostics = function(bart_machine){	
	if (bart_machine$pred_type == "classification"){
		stop("A classification model has no sigma^2 draws: leave \"sigsqs\" out of plots.", call. = FALSE)
	}	
	
	sigsqs = get_sigsqs(bart_machine, after_burn_in = FALSE)
	
	num_iterations_after_burn_in = bart_machine$num_iterations_after_burn_in
	num_burn_in = bart_machine$num_burn_in
	num_gibbs = bart_machine$num_gibbs
	num_trees = bart_machine$num_trees
	
	#first look at sigsqs: the average and interval are of the draws that go with the kept trees
	sigsqs_after_burnin = get_sigsqs_after_burn_in(bart_machine)
	avg_sigsqs_after_burn_in = engine_mean(sigsqs_after_burnin, na_rm = TRUE)

	ppi_sigsqs = quantile(sigsqs_after_burnin, c(.025, .975))
	plot_df = data.frame(
		iter = seq_along(sigsqs),
		sigsq = sigsqs
	)
	y_limits = c(quantile(sigsqs, 0.01), quantile(sigsqs, 0.99))
	
	p = ggplot2::ggplot(plot_df, ggplot2::aes(x = iter, y = sigsq)) +
		ggplot2::geom_point(color = "gray70", alpha = 0.5, size = 0.6) +
		ggplot2::geom_point(color = "red", alpha = 0.4, size = 0.6) +
		ggplot2::geom_hline(yintercept = ppi_sigsqs, color = "darkgreen") +
		ggplot2::geom_hline(yintercept = avg_sigsqs_after_burn_in, color = "blue") +
		ggplot2::geom_vline(xintercept = num_burn_in, color = "gray") +
		ggplot2::coord_cartesian(ylim = y_limits) +
		ggplot2::labs(
			title = "Sigsq Estimates over MCMC Iteration",
			subtitle = sigsq_rhat_subtitle(bart_machine),
			x = "MCMC Iteration (green lines: after burn-in 95% CI)",
			y = paste("Sigsq by MCMC Iteration, avg after burn-in =", round(avg_sigsqs_after_burn_in, 3))
		)
	
	num_chains = bart_machine_get_num_chains(bart_machine)
	if (num_chains > 1){
		#the first chain's whole record, then every other chain's full share of the post burn-in iterations, thin sweeps
		#per kept draw (see get_sigsqs_by_chain)
		core_lines = num_burn_in + 1.5 + (1 : (num_chains - 1)) *
			bart_machine_get_thin(bart_machine) * ceiling(bart_machine$num_iterations_after_burn_in / num_chains)
		p = p + ggplot2::geom_vline(xintercept = core_lines, color = "gray")
	}
	
	p
}

##function for investigating variable inclusion proportions
#' Explore Variable Inclusion Proportions in BART Model
#'
#' @description
#' Explore the variable inclusion proportions for a BART model to learn about the relative influence of the different covariates. This function includes an option to generate a plot of the variable inclusion proportions.
#'
#' @details
#' In the plot, the red bars correspond to the standard error of the variable inclusion proportion estimates.
#'
#' Ordinal models (an ordered factor with three or more levels) have one forest, so their proportions mean what they do for regression and binary classification.
#' They are about the trees: \code{linear_covariates} and the column of \code{random_intercepts} are not predictors of the trees and have no proportion.
#'
#' A factor has a proportion per level: add them up for that of the column. A small proportion does not say that a predictor is unimportant, as strong
#' predictors take splits from the others, nor a larger one that it matters: a predictor that goes along with a strong one is split on too. Three
#' functions, three questions: \code{\link{investigate_var_importance}} describes how often the trees split on each predictor and tests nothing;
#' \code{\link{var_selection_by_permute}} selects the variables that are split on more often than if nothing mattered; \code{\link{cov_importance_test}}
#' tests whether the response depends on a column, or a whole factor, given the others. To ask whether a column matters, use the last, and for how much,
#' the error of \code{\link{k_fold_cv}} with and without the column. Heteroskedastic models (\code{heteroskedastic = TRUE}) are not supported: build a
#' model of the same data with a constant variance for this function, \code{\link{var_selection_by_permute}} and \code{\link{cov_importance_test}}, and
#' compare errors out of sample with the heteroskedastic one.
#' @param bart_machine An object of class ``bartMachine''.
#' @param type If ``splits'', then the proportion of times each variable is chosen for a splitting rule is computed. If ``trees'', then the proportion of times each variable appears in a tree is computed.
#' @param plot If TRUE, a plot of the variable inclusion proportions is generated.
#' @param num_replicates The number of replicates of BART to be used to generate variable inclusion proportions. Averaging across multiple BART models improves stability of the estimates. See Bleich et al. (2014) for more details.
#' @param num_trees Number of trees to be used in the sum-of-trees for computing the variable inclusion proportions. A small number of trees should be used to force the variables to compete for entry into the model. Chipman et al. (2010) recommend 20. See this reference for more details.
#' @param num_var_plot Number of variables to be shown on the plot. If ``Inf'', all variables are plotted.
#' @param bottom_margin A display parameter that adjusts the bottom margin of the graph if labels are clipped. The scale of this parameter is the same as set with \code{par(mar = c(....))} in R.
#'   Higher values allow for more space if the covariate names are long. Note that making this parameter too large will prevent plotting and the plot function in R will throw an error.
#' @param verbose If TRUE, prints progress messages and plots to the active device.
#' @param \dots Only accepts the names that arguments had before version 2.1.0, with a warning; they become errors in 4.0.0. Anything else is an error.
#'
#' @return
#' Invisibly, returns a list with the following components:
#' \item{avg_var_props}{The average variable inclusion proportions for each variable\cr (across \code{num_replicates})}
#' \item{sd_var_props}{The standard deviation of the variable inclusion proportions for each variable (across \code{num_replicates})}
#' \item{split_probs}{If \code{bart_machine} was built with \code{sparse = TRUE}: the posterior means of the split probabilities of each variable in this model, in the same order}
#'
#' @references
#' Adam Kapelner, Justin Bleich (2016). bartMachine: Machine Learning
#' with Bayesian Additive Regression Trees. Journal of Statistical
#' Software, 70(4), 1-40. \doi{10.18637/jss.v070.i04}
#' 
#' J Bleich, A Kapelner, EI George, and ST Jensen. Variable Selection for BART: An Application to
#' Gene Regulation. The Annals of Applied Statistics, 8(3): 1750--1781, 2014. \doi{10.1214/14-AOAS755}
#' 
#' HA Chipman, EI George, and RE McCulloch. BART: Bayesian Additive Regression Trees.
#' The Annals of Applied Statistics, 4(1): 266--298, 2010. \doi{10.1214/09-AOAS285}
#'
#' @seealso
#' \code{\link{interaction_investigator}}, \code{\link{bartMachine_multiclass}}
#'
#' @author
#' Adam Kapelner
#'
#' @note
#' This function is parallelized by the number of cores set in \code{\link{set_bart_machine_num_cores}}.
#'
#' @examples
#' \dontrun{
#' #generate Friedman data
#' set.seed(11)
#' n  = 200
#' p = 10
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##build BART regression model
#' bart_machine = bartMachine(X, y, num_trees = 20)
#' 
#' #investigate variable inclusion proportions
#' investigate_var_importance(bart_machine)
#' }
#' @export
investigate_var_importance = function(bart_machine, type = "splits", plot = TRUE, num_replicates = 5, num_trees = 20, num_var_plot = Inf, bottom_margin = 10, verbose = TRUE, ...){
  accept_old_names(list(...))
  assert_class(bart_machine, "bartMachine")
  assert_choice(type, c("splits", "trees"))
  assert_flag(plot)
  assert_int(num_replicates, lower = 1)
  assert_int(num_trees, lower = 1)
  assert_number(num_var_plot, lower = 1) # Inf is allowed
  assert_number(bottom_margin, lower = 0)
  assert_flag(verbose)

	check_model(bart_machine, multiclass_ok = TRUE)
	if (identical(bart_machine$pred_type, "multiclass")){
		return(var_importance_multiclass(bart_machine, type, plot, num_var_plot, bottom_margin, verbose))
	}
	stop_if_sampler_additions(bart_machine, "investigate_var_importance", ordinal_ok = TRUE)
	need_training_data(bart_machine, "investigate_var_importance()")
	
	#a row of inclusion proportions per model: the model itself, if it has the right number of trees, and new ones
	is_first = num_trees == bart_machine$num_trees
	var_props = matrix(0, 0, bart_machine$p)
	if (is_first){
		var_props = rbind(var_props, get_var_props_over_chain(bart_machine, type))
	}
	if (num_replicates > is_first){
		settings = refit_settings(bart_machine, num_trees = num_trees)
		var_props = rbind(var_props, if (bart_machine$pred_type == "ordinal") replicate_inclusion_ordinal(bart_machine, settings,
				num_replicates - is_first, type == "trees", verbose) else
			bart_replicate_inclusion_cpp(training_predictors(bart_machine), engine_response(bart_machine),
				settings, prior_variance_settings(bart_machine),
				as.integer(num_replicates - is_first), type == "trees", as.integer(bart_machine_num_cores()), verbose))
	}
	if (verbose){
		cat("\n")
	}
	
	avg_var_props = engine_col_means(var_props)
	names(avg_var_props) = bart_machine$training_data_features_with_missing_features
	sd_var_props = matrixStats::colSds(var_props)
	names(sd_var_props) = bart_machine$training_data_features_with_missing_features
	
	if (num_var_plot == Inf){
		num_var_plot = bart_machine$p
	}
	
	avg_var_props_sorted_indices = sort(avg_var_props, decreasing = TRUE, index.return = TRUE)$ix
	avg_var_props = avg_var_props[avg_var_props_sorted_indices][1 : num_var_plot]
	sd_var_props = sd_var_props[avg_var_props_sorted_indices][1 : num_var_plot]		
	
	plot_obj = NULL
	if (plot){
		if (is.na(sd_var_props[1])){
			moe = 0
		} else {
			moe = 1.96 * sd_var_props / sqrt(num_replicates)
		}
		conf_upper = avg_var_props + 1.96 * sd_var_props / sqrt(num_replicates)
		conf_lower = avg_var_props - 1.96 * sd_var_props / sqrt(num_replicates)
		plot_df = data.frame(
			variable = factor(make.unique(names(avg_var_props)), levels = make.unique(names(avg_var_props))), #columns of the matrix can share a name
			value = as.numeric(avg_var_props),
			conf_lower = as.numeric(conf_lower),
			conf_upper = as.numeric(conf_upper)
		)
		p = ggplot2::ggplot(plot_df, ggplot2::aes(x = variable, y = value)) +
			ggplot2::geom_col(fill = "gray") +
			ggplot2::labs(y = "Inclusion Proportion", x = NULL) +
			ggplot2::coord_cartesian(ylim = c(0, max(avg_var_props + moe))) +
			ggplot2::theme(
				axis.text.x = ggplot2::element_text(angle = 90, vjust = 0.5, hjust = 1),
				plot.margin = ggplot2::margin(t = 5.5, r = 5.5, b = bottom_margin, l = 5.5)
			)
		if (!is.na(sd_var_props[1])){
			p = p + ggplot2::geom_errorbar(
				ggplot2::aes(ymin = conf_lower, ymax = conf_upper),
				color = rgb(0.59, 0.39, 0.39),
				width = 0.2,
				linewidth = 0.6
			)
		}
		if (verbose){
			print(p)
		}
		plot_obj = p
	}
	out = list(avg_var_props = avg_var_props, sd_var_props = sd_var_props, plot = plot_obj)
	if (!is.null(bart_machine$fit$split_probs)){
		out$split_probs = bart_machine$fit$split_probs[names(avg_var_props)]
	}
	invisible(out)
}

##user function calling private plotting methods
#' Plot Convergence Diagnostics
#'
#' @description
#' A suite of plots to assess convergence diagnostics and features of the BART model.
#'
#' @details
#' The ``sigsqs'' option plots the posterior error variance estimates by the Gibbs sample number. This is a standard tool to assess convergence of MCMC algorithms. This option is not applicable to classification BART models.
#' Its subtitle gives the rank-normalised split \eqn{\hat{R}}{R-hat} of \eqn{\sigma^2} over the chains, flagged if it is above 1.01, and its bulk and tail effective
#' sample sizes (Vehtari et al., 2021); see \code{\link{bart_machine_convergence_diagnostics}}, which also checks the number of leaves and \eqn{f(x)} at
#' training rows. By default all chains start from the same state, so an \eqn{\hat{R}}{R-hat} near 1 is a weak check; it is stronger for a model built with
#' \code{dispersed_starts = TRUE}.\cr
#' The ``mh_acceptance'' option plots the proportion of Metropolis-Hastings steps accepted for each Gibbs sample (number accepted divided by number of trees).\cr
#' The ``num_nodes'' option plots the average number of nodes across each tree in the sum-of-trees model by the Gibbs sample number (for post burn-in only). The blue line
#' is the average number of nodes over all trees.\cr
#' The ``tree_depths'' option plots the average tree depth across each tree in the sum-of-trees model by the Gibbs sample number (for post burn-in only). The blue line
#' is the average number of nodes over all trees.
#' @param bart_machine An object of class ``bartMachine''.
#' @param plots The list of plots to be displayed. The four options are: "sigsqs", "mh_acceptance", "num_nodes", "tree_depths".
#' @param verbose If TRUE, prints plots to the active device.
#'
#' @return
#' None.
#'
#' @author
#' Adam Kapelner
#'
#' @note
#' The ``sigsqs'' plot separates the burn-in \eqn{\sigma^2}'s for the first core by post burn-in \eqn{\sigma^2}'s estimates for all cores by grey vertical lines.
#' The ``mh_acceptance'' plot separates burn-in from post-burn in by a grey vertical line. Post burn-in, the different core proportions plot in different colors.
#' The ``num_nodes'' plot separates different core estimates by vertical lines (post burn-in only).
#' The `tree_depths'' plot separates different core estimates by vertical lines (post burn-in only).
#'
#' @references
#' Aki Vehtari, Andrew Gelman, Daniel Simpson, Bob Carpenter and Paul-Christian Buerkner (2021). Rank-normalization,
#' folding, and localization: an improved R-hat for assessing convergence of MCMC (with discussion). Bayesian
#' Analysis, 16(2), 667-718. doi:10.1214/20-BA1221
#'
#' @seealso
#' \code{\link{bart_machine_convergence_diagnostics}}
#'
#' @examples
#' \dontrun{
#' #generate Friedman data
#' set.seed(11)
#' n  = 200
#' p = 5
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##build BART regression model
#' bart_machine = bartMachine(X, y)
#' 
#' #plot convergence diagnostics
#' plot_convergence_diagnostics(bart_machine)
#' }
#' @export
plot_convergence_diagnostics = function(bart_machine, plots = c("sigsqs", "mh_acceptance", "num_nodes", "tree_depths"), verbose = TRUE){
  assert_class(bart_machine, "bartMachine")
  assert_subset(plots, c("sigsqs", "mh_acceptance", "num_nodes", "tree_depths"))
  assert_flag(verbose)

  check_model(bart_machine)
  plot_list = list()
  if ("sigsqs" %in% plots){
    if (bart_machine$pred_type == "regression"){
      plot_list = c(plot_list, list(plot_sigsqs_convergence_diagnostics(bart_machine)))
    }
  }
	if ("mh_acceptance" %in% plots){
	  plot_list = c(plot_list, list(plot_mh_acceptance_reject(bart_machine)))
	}
	if ("num_nodes" %in% plots){
	  plot_list = c(plot_list, list(plot_tree_num_nodes(bart_machine)))
	}
	if ("tree_depths" %in% plots){
	  plot_list = c(plot_list, list(plot_tree_depths(bart_machine)))
	}
	num_plots = length(plot_list)
	if (num_plots == 0){
		return(invisible(list()))
	}
	if (num_plots == 1){
		if (verbose){
			print(plot_list[[1]])
		}
		return(invisible(plot_list))
	}
	if (num_plots <= 2){
		num_cols = 2
		num_rows = 1
	} else {
		num_cols = 2
		num_rows = 2
	}
	if (verbose){
		grid::grid.newpage()
		grid::pushViewport(grid::viewport(layout = grid::grid.layout(num_rows, num_cols)))
		for (i in seq_len(num_plots)){
			row_idx = ceiling(i / num_cols)
			col_idx = i - (row_idx - 1) * num_cols
			suppressMessages(print(
				plot_list[[i]],
				vp = grid::viewport(layout.pos.row = row_idx, layout.pos.col = col_idx)
			))
		}
		grid::popViewport()
	}
	invisible(plot_list)
}

##private function
#private function: the residuals shapiro.test() takes (3 to 5000): all, or 5000 evenly spaced in the order of the training rows. Not
#sample(es, 5000), which changed the p-value from one call to the next and moved the user's random number stream; the bindings of the
#other languages take the same 5000 (bart_summary(), plot_check_assumptions()), so every language prints the same p-value.
normality_sample = function(es){
	n = length(es)
	if (n <= 5000) es else es[floor((0 : 4999) * n / 5000) + 1]
}

shapiro_wilk_p_val = function(vec){
	tryCatch(shapiro.test(vec)$p.value, error = function(e){})
}

##function for investigating interactions
#' Explore Pairwise Interactions in BART Model
#'
#' @description
#' Explore the pairwise interaction counts for a BART model to learn about interactions fit by the model. This function includes an option to generate a plot of the pairwise interaction counts.
#'
#' @details
#' An interaction between two variables is considered to occur whenever a path from any node of a tree to
#' any of its terminal node contains splits using those two variables. See Kapelner and Bleich (2016), Section 4.11.
#'
#' Ordinal models (an ordered factor with three or more levels) work as those for regression. Their \code{linear_covariates} and \code{random_intercepts}, if they have
#' any, are not predictors of the trees and so are in no interaction.
#' @param bart_machine An object of class ``bartMachine''.
#' @param plot If TRUE, a plot of the pairwise interaction counts is generated.
#' @param num_replicates The number of replicates of BART to be used to generate pairwise interaction inclusion counts.
#'   Averaging across multiple BART models improves stability of the estimates.
#' @param num_trees Number of trees to be used in the sum-of-trees model for computing pairwise interactions counts.
#'   A small number of trees should be used to force the variables to compete for entry into the model.
#' @param num_var_plot Number of variables to be shown on the plot. If ``Inf,'' all variables are plotted (not recommended if
#'   the number of predictors is large). Default is 50.
#' @param cut_bottom A display parameter between 0 and 1 that controls where the y-axis is plotted. A value of 0 would begin the y-axis at 0; a value of 1 begins
#'   the y-axis at the minimum of the average pairwise interaction inclusion count (the smallest bar in the bar plot). Values between 0 and 1 begin the
#'   y-axis as a percentage of that minimum.
#' @param bottom_margin A display parameter that adjusts the bottom margin of the graph if labels are clipped. The scale of this parameter is the same as set with \code{par(mar = c(....))} in R.
#'   Higher values allow for more space if the crossed covariate names are long. Note that making this parameter too large will prevent plotting and the plot function in R will throw an error.
#' @param verbose If TRUE, prints progress messages and plots to the active device.
#' @param \dots Only accepts the names that arguments had before version 2.1.0, with a warning; they become errors in 4.0.0. Anything else is an error.
#'
#' @return
#' \item{interaction_counts}{For each of the \eqn{p \times p}{p times p} interactions, what is the count across all \code{num_replicates}
#' BART model replicates' post burn-in Gibbs samples in all trees.}
#' 	\item{interaction_counts_avg}{For each of the \eqn{p \times p}{p times p} interactions, what is the average count across all \code{num_replicates}
#' BART model replicates' post burn-in Gibbs samples in all trees.}
#' 	\item{interaction_counts_sd}{For each of the \eqn{p \times p}{p times p} interactions, what is the sd of the interaction counts across the \code{num_replicates}
#' BART models replicates.}
#' 	\item{interaction_counts_avg_and_sd_long}{For each of the \eqn{p \times p}{p times p} interactions, what is the average and sd of the interaction counts across the \code{num_replicates}
#' BART models replicates. The output is organized as a convenient long table of class \code{data.frame}.}
#'
#' @references
#' Adam Kapelner, Justin Bleich (2016). bartMachine: Machine Learning
#' with Bayesian Additive Regression Trees. Journal of Statistical
#' Software, 70(4), 1-40. \doi{10.18637/jss.v070.i04}
#'
#' @seealso
#' \code{\link{investigate_var_importance}}
#'
#' @author
#' Adam Kapelner
#'
#' @note
#' In the plot, the red bars correspond to the standard error of the variable inclusion proportion estimates (since multiple replicates were used).
#'
#' @examples
#' \dontrun{
#' #generate Friedman data
#' set.seed(11)
#' n  = 200
#' p = 10
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##build BART regression model
#' bart_machine = bartMachine(X, y, num_trees = 20)
#' 
#' #investigate interactions
#' interaction_investigator(bart_machine)
#' }
#' @export
interaction_investigator = function(bart_machine, plot = TRUE, num_replicates = 5, num_trees = 20, num_var_plot = 50, cut_bottom = NULL, bottom_margin = 10, verbose = TRUE, ...){
  accept_old_names(list(...))
  assert_class(bart_machine, "bartMachine")
  assert_flag(plot)
  assert_int(num_replicates, lower = 1)
  assert_int(num_trees, lower = 1)
  assert_number(num_var_plot, lower = 1)
  assert_number(cut_bottom, lower = 0, upper = 1, null.ok = TRUE)
  assert_number(bottom_margin, lower = 0)
  assert_flag(verbose)

	check_model(bart_machine)
	stop_if_sampler_additions(bart_machine, "interaction_investigator", ordinal_ok = TRUE)
	if (num_replicates > 1 || num_trees != bart_machine$num_trees){ #otherwise no model is built
		need_training_data(bart_machine, "interaction_investigator()")
	}
	
	#p x p counts per model: of the model itself, if it has the right number of trees, and of new ones
	p = bart_machine$p
	is_first = num_trees == bart_machine$num_trees
	interaction_counts = c(
		if (is_first) bart_count_interactions_cpp(bart_machine$fit$forest),
		if (num_replicates > is_first && bart_machine$pred_type == "ordinal") replicate_interactions_ordinal(bart_machine,
				refit_settings(bart_machine, num_trees = num_trees), num_replicates - is_first, verbose) else
		if (num_replicates > is_first) bart_replicate_interactions_cpp(training_predictors(bart_machine), engine_response(bart_machine),
				refit_settings(bart_machine, num_trees = num_trees), prior_variance_settings(bart_machine),
				as.integer(num_replicates - is_first), as.integer(bart_machine_num_cores()), verbose))
	dim(interaction_counts) = c(p, p, num_replicates)
	if (verbose){
		cat("\n")
	}
	
	#the mean and standard deviation over the models of the number of interactions of each pair, in either order (upper triangle)
	features = bart_machine$training_data_features_with_missing_features
	interactions = bart_interaction_summary_cpp(interaction_counts)
	interaction_counts_avg = matrix(interactions$mean, p, p, dimnames = list(features, features))
	interaction_counts_sd = matrix(interactions$sd, p, p, dimnames = list(features, features))
	interaction_counts_avg[lower.tri(interaction_counts_avg)] = NA
	interaction_counts_sd[lower.tri(interaction_counts_sd)] = NA
	
	#now vectorize the interaction counts: the pairs (i, j) with i <= j, j running fastest
	n_interactions = p * (p + 1) / 2
	i = rep(seq_len(p), p : 1)
	j = sequence(p : 1, seq_len(p))
	avg_counts = setNames(interaction_counts_avg[cbind(i, j)], paste(features[i], "x", features[j]))
	sd_counts = interaction_counts_sd[cbind(i, j)]
	interaction_counts_avg_and_sd_long = data.frame(var1 = features[i], var2 = features[j], avg_interaction = unname(avg_counts),
		se_interaction = sd_counts / sqrt(num_replicates))
	
	if (num_var_plot == Inf || num_var_plot > n_interactions){
		num_var_plot = n_interactions
	}
	
	avg_counts_sorted_indices = sort(avg_counts, decreasing = TRUE, index.return = TRUE)$ix
	avg_counts = avg_counts[avg_counts_sorted_indices][1 : num_var_plot]
	sd_counts = sd_counts[avg_counts_sorted_indices][1 : num_var_plot]
	interaction_counts_avg_and_sd_long = interaction_counts_avg_and_sd_long[avg_counts_sorted_indices, ]
	
	if (is.null(cut_bottom)){
		ylim_bottom = 0
	} else {
		ylim_bottom = cut_bottom * min(avg_counts)
	}
	plot_obj = NULL
	if (plot){
		#now create the bar plot
		if (is.na(sd_counts[1])){
			moe = 0
		} else {
			moe = 1.96 * sd_counts / sqrt(num_replicates)
		}
		conf_upper = avg_counts + 1.96 * sd_counts / sqrt(num_replicates)
		conf_lower = avg_counts - 1.96 * sd_counts / sqrt(num_replicates)
		plot_df = data.frame(
			interaction = factor(make.unique(names(avg_counts)), levels = make.unique(names(avg_counts))),
			value = as.numeric(avg_counts),
			conf_lower = as.numeric(conf_lower),
			conf_upper = as.numeric(conf_upper)
		)
		p = ggplot2::ggplot(plot_df, ggplot2::aes(x = interaction, y = value)) +
			ggplot2::geom_col(fill = "gray") +
			ggplot2::labs(y = "Relative Importance", x = NULL) +
			ggplot2::coord_cartesian(ylim = c(ylim_bottom, max(avg_counts + moe))) +
			ggplot2::theme(
				axis.text.x = ggplot2::element_text(angle = 90, vjust = 0.5, hjust = 1),
				plot.margin = ggplot2::margin(t = 5.5, r = 5.5, b = bottom_margin, l = 5.5)
			)
		if (!is.na(sd_counts[1])){
			p = p + ggplot2::geom_errorbar(
				ggplot2::aes(ymin = conf_lower, ymax = conf_upper),
				color = rgb(0.59, 0.39, 0.39),
				width = 0.2,
				linewidth = 0.6
			)
		}
		if (verbose){
			print(p)
		}
		plot_obj = p
	}
		
	invisible(list(
		interaction_counts = interaction_counts,
		interaction_counts_avg = interaction_counts_avg,
		interaction_counts_sd = interaction_counts_sd,
		interaction_counts_avg_and_sd_long = interaction_counts_avg_and_sd_long,
		plot = plot_obj
	))
}

##partial dependence plot
#' Partial Dependence Plot
#'
#' @description
#' Creates a partial dependence plot for a BART model for regression, classification or an ordinal response.
#'
#' @details
#' For regression models, the units on the y-axis are the same as the units of the response. For classification models, the units on the y-axis are probits.
#'
#' For an ordinal model (an ordered factor with three or more levels), the plot shows the probability of every level, one panel per level, as for multiclass models. The components
#' \code{bart_avg_predictions_*} then have a column per level (and \code{bart_avg_predictions_by_quantile_by_gibbs} is an array: quantiles x draws x levels). The partial dependence of the latent
#' mean, whose larger values mean higher levels and whose scale is that of the cutpoints (see \code{\link{get_cutpoints}}), is returned
#' too, but not plotted. \code{j} can also be the name of one of the model's \code{linear_covariates}. The averages are over the training records with their own
#' linear covariates and random intercepts.
#' @param bart_machine An object of class ``bartMachine''.
#' @param j The number or name of the column in the design matrix for which the partial dependence plot is to be created.
#' @param levs Quantiles at which the partial dependence function should be evaluated. Linear extrapolation is performed between these points.
#' @param conf_level The posterior probability of the credible bands (the average over the records at each quantile lies in them).
#' @param prop_data The proportion of the training data to use. Default is 1. Use a lower proportion for speedier pd_plots. The closer to 1, the more resolution
#'   the PD plot will have; the closer to 0, the lower but faster.
#' @param verbose If TRUE, prints progress messages and plots to the active device.
#' @param \dots Only accepts the names that arguments had before version 2.1.0, with a warning; they become errors in 4.0.0. Anything else is an error.
#'
#' @return
#' Invisibly, returns a list with the following components:
#' 
#'   \item{x_j_quants}{Quantiles at which the partial dependence function is evaluated}
#'   \item{bart_avg_predictions_by_quantile_by_gibbs}{All samples of \eqn{\hat{f}(x)}}
#'   \item{bart_avg_predictions_by_quantile}{Posterior means for \eqn{\hat{f}(x)} at \code{x_j_quants}}
#'   \item{bart_avg_predictions_lower}{Lower bound of the desired confidence of the credible interval of \eqn{\hat{f}(x)}}
#'   \item{bart_avg_predictions_upper}{Upper bound of the desired confidence of the credible interval of \eqn{\hat{f}(x)}}
#'   \item{prop_data}{The proportion of the training data to use as specified when this function was executed}
#'   \item{bart_avg_latent_by_quantile, bart_avg_latent_lower, bart_avg_latent_upper}{Only for ordinal models: the posterior means and credible bounds of the latent mean at \code{x_j_quants}}
#' %% ...
#'
#' @references
#' Adam Kapelner, Justin Bleich (2016). bartMachine: Machine Learning
#' with Bayesian Additive Regression Trees. Journal of Statistical
#' Software, 70(4), 1-40. \doi{10.18637/jss.v070.i04}
#' 
#' HA Chipman, EI George, and RE McCulloch. BART: Bayesian Additive Regression Trees.
#' The Annals of Applied Statistics, 4(1): 266--298, 2010. \doi{10.1214/09-AOAS285}
#'
#' @seealso
#' \code{\link{bartMachine_multiclass}}
#'
#' @author
#' Adam Kapelner
#'
#' @note
#' This function is parallelized by the number of cores set in \code{\link{set_bart_machine_num_cores}}.
#'
#' @examples
#' \dontrun{
#' #Regression example
#' 
#' #generate Friedman data
#' set.seed(11)
#' n  = 200
#' p = 5
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##build BART regression model
#' bart_machine = bartMachine(X, y)
#' 
#' #partial dependence plot for quadratic term
#' pd_plot(bart_machine, "X3")
#' 
#' 
#' #Classification example
#' 
#' #get data and only use 2 factors
#' data(iris)
#' iris2 = iris[51:150,]
#' iris2$Species = factor(iris2$Species)
#' 
#' #build BART classification model
#' bart_machine = bartMachine(iris2[ ,1:4], iris2$Species)
#' 
#' #partial dependence plot
#' pd_plot(bart_machine, "Petal.Width")
#' }
#' @export
pd_plot = function(bart_machine, j, levs = c(0.05, seq(from = 0.10, to = 0.90, by = 0.10), 0.95), conf_level = 0.95, prop_data = 1, verbose = TRUE, ...){
  dots = accept_old_names(list(...), also = c("lower_ci", "upper_ci"))
  assert_number(conf_level, lower = 0, upper = 1)
  lower_ci = if (is.null(dots$lower_ci)) (1 - conf_level) / 2 else dots$lower_ci
  upper_ci = if (is.null(dots$upper_ci)) 1 - (1 - conf_level) / 2 else dots$upper_ci
  assert_class(bart_machine, "bartMachine")
  # j checked manually later because it can be numeric or character
  assert_numeric(levs, lower = 0, upper = 1, any.missing = FALSE, min.len = 1)
  assert_number(lower_ci, lower = 0, upper = 1)
  assert_number(upper_ci, lower = 0, upper = 1)
  assert_number(prop_data, lower = 0, upper = 1)
  assert_flag(verbose)

	check_model(bart_machine, multiclass_ok = TRUE)
	if (identical(bart_machine$pred_type, "multiclass")){
		return(pd_plot_multiclass(bart_machine, j, levs, lower_ci, upper_ci, prop_data, verbose))
	}
	stop_if_sampler_additions(bart_machine, "pd_plot", ordinal_ok = TRUE)
	need_training_data(bart_machine, "pd_plot()")
	if (inherits(j, "integer")){
		j = as.numeric(j)
	}
	if (length(j) != 1 || is.na(j)){
		stop("j must be one column number or column name.", call. = FALSE)
	}
	if (inherits(j, "numeric") && (j < 1 || j > bart_machine$p || j != round(j))){
		stop("j must be a column number between 1 and p = ", bart_machine$p, " or a column name.", call. = FALSE)
	} else if (inherits(j, "character") && !(j %in% c(bart_machine$training_data_features, colnames(bart_machine$training_linear)))){
		stop("j must be the name of one of the training features (see \"<bart_model>$training_data_features\")")
	} else if (!(inherits(j, "numeric") || inherits(j, "character"))){
		stop("j must be a column number or column name")
	}
	
	is_linear = is.character(j) && j %in% colnames(bart_machine$training_linear) #a linear covariate of an ordinal model
	x_j = if (is_linear) bart_machine$training_linear[, j] else bart_machine$model_matrix_training_data[, j]
	
	#fail with a warning if there's only one value (we don't want an error because it would fail on loops).
	if (length(unique(na.omit(x_j))) <= 1){
		warning("There must be more than one unique value in this training feature. PD plot not generated.")
		return()
	}
	x_j_quants = unique(quantile(x_j, levs, na.rm = TRUE))
	
	#fail with a warning if there's only one value (we don't want an error because it would fail on loops).
	if (length(unique(x_j_quants)) <= 1){
		warning("There must be more than one unique value among the quantiles selected. PD plot not generated.")
		return()
	}
	
	#the average over the records (a random share prop_data of them, drawn for each quantile) of the sum of the trees, or the response for
	#regression, with the predictor set to the quantile, for every posterior draw
	features = bart_machine$training_data_features_with_missing_features
	column = if (is.character(j)) match(j, features) else j
	if (bart_machine$pred_type == "ordinal"){
		return(pd_plot_ordinal(bart_machine, column, if (is_linear) j else features[column], which(features == paste0("M_", features[column])), x_j_quants,
			lower_ci, upper_ci, prop_data, verbose))
	}
	bart_avg_predictions_by_quantile_by_gibbs = bart_partial_dependence_cpp(bart_machine$fit$forest, training_predictors(bart_machine),
			as.integer(column - 1), as.integer(which(features == paste0("M_", features[column])) - 1), as.numeric(x_j_quants), prop_data,
			if (prop_data < 1) seed_or_from_r(bart_machine$seed) else 0L, #only sampling rows needs random numbers
			as.integer(bart_machine_num_cores()))
	
	bart_avg_predictions_by_quantile = engine_row_means(bart_avg_predictions_by_quantile_by_gibbs)
	bart_avg_predictions_lower = as.numeric(matrixStats::rowQuantiles(
		bart_avg_predictions_by_quantile_by_gibbs,
		probs = lower_ci
	))
	bart_avg_predictions_upper = as.numeric(matrixStats::rowQuantiles(
		bart_avg_predictions_by_quantile_by_gibbs,
		probs = upper_ci
	))
	
	var_name = ifelse(class(j) == "character", j, bart_machine$training_data_features[j])
    ylab_name = if (models_log_response(bart_machine)) "Partial Effect (log y)" else ifelse(bart_machine$pred_type == "classification", "Partial Effect (Probits)", "Partial Effect")
	pd_df = data.frame(
		quantile = x_j_quants,
		avg = bart_avg_predictions_by_quantile,
		lower = bart_avg_predictions_lower,
		upper = bart_avg_predictions_upper
	)
	y_limits = c(min(bart_avg_predictions_lower, bart_avg_predictions_upper),
		max(bart_avg_predictions_lower, bart_avg_predictions_upper))
	p = ggplot2::ggplot(pd_df, ggplot2::aes(x = quantile, y = avg)) +
		ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper), fill = "gray87") +
		ggplot2::geom_line(color = "blue", ggplot2::aes(y = lower)) +
		ggplot2::geom_line(color = "blue", ggplot2::aes(y = upper)) +
		ggplot2::geom_line(linewidth = 1) +
		ggplot2::geom_point() +
		ggplot2::coord_cartesian(ylim = y_limits) +
		ggplot2::labs(
			title = "Partial Dependence Plot",
			y = ylab_name,
			x = paste(var_name, "plotted at specified quantiles")
		)
	if (verbose){
		print(p)
	}
	
	invisible(list(
		x_j_quants = x_j_quants, 
		bart_avg_predictions_by_quantile_by_gibbs = bart_avg_predictions_by_quantile_by_gibbs, 
		bart_avg_predictions_by_quantile = bart_avg_predictions_by_quantile, 
		bart_avg_predictions_lower = bart_avg_predictions_lower,
		bart_avg_predictions_upper = bart_avg_predictions_upper,
		prop_data = prop_data,
		plot = p
	))
}

##plot and invisibly return out-of-sample RMSE by the number of trees
#' Assess the Out-of-sample RMSE by Number of Trees
#'
#' @description
#' Assess out-of-sample RMSE of a BART model for varying numbers of trees in the sum-of-trees model.
#' @param bart_machine An object of class ``bartMachine''.
#' @param num_trees List of sizes for the sum-of-trees models.
#' @param in_sample If TRUE, the RMSE is computed on in-sample data rather than an out-of-sample holdout.
#' @param plot If TRUE, a plot of the RMSE by the number of trees in the ensemble is created.
#' @param holdout_share Percentage of the data to be treated as an out-of-sample holdout.
#' @param num_replicates Number of replicates to average the results over. Each replicate uses a randomly sampled holdout of the data, (which could have overlap).
#' @param verbose If TRUE, prints progress messages and plots to the active device.
#' @param ... Write the names of all arguments after \code{bart_machine}. The names that they had before version 2.1.0 are accepted with a warning and
#'   become errors in 4.0.0.
#'
#' @return
#' Invisibly, returns the out-of-sample average RMSEs for each tree size.
#'
#' @author
#' Adam Kapelner
#'
#' @note
#' Since using a large number of trees can substantially increase computation time, this plot can help assess whether a smaller ensemble size is sufficient to obtain desirable predictive performance.
#' This function is parallelized by the number of cores set in \code{\link{set_bart_machine_num_cores}}.
#'
#' @examples
#' \dontrun{
#' #generate Friedman data
#' set.seed(11)
#' n  = 200
#' p = 10
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##build BART regression model
#' bart_machine = bartMachine(X, y, num_trees = 20)
#' 
#' #explore RMSE by number of trees
#' rmse_by_num_trees(bart_machine)
#' }
#' @export
rmse_by_num_trees = function(bart_machine, ..., num_trees = c(5, seq(10, 50, 10), 100, 150, 200), in_sample = FALSE, plot = TRUE, holdout_share = 0.3, num_replicates = 4, verbose = TRUE){
  accept_old_names(list(...))
  assert_class(bart_machine, "bartMachine")
  assert_integerish(num_trees, lower = 1, any.missing = FALSE, min.len = 1)
  assert_flag(in_sample)
  assert_flag(plot)
  assert_number(holdout_share, lower = 0, upper = 1)
  assert_int(num_replicates, lower = 1)
  assert_flag(verbose)

	check_model(bart_machine)
	stop_if_sampler_additions(bart_machine, "rmse_by_num_trees")
	need_training_data(bart_machine, "rmse_by_num_trees()")
	
	if (bart_machine$pred_type == "classification"){
		stop("rmse_by_num_trees() is for regression models.", call. = FALSE)
	}		
	if (verbose){
		cat("num_trees =", paste(num_trees, collapse = ", "), "\n")
	}
	#a row per replicate, a column per number of trees
	rmses = bart_rmse_by_num_trees_cpp(training_predictors(bart_machine), engine_response(bart_machine), refit_settings(bart_machine),
			prior_variance_settings(bart_machine), as.integer(num_trees), as.integer(num_replicates), in_sample, holdout_share,
			as.integer(bart_machine_num_cores()), verbose)
	if (verbose){
		cat("\n")
	}
	
	rmse_means = engine_col_means(rmses, na_rm = TRUE)

	if (plot){ ##plotting
		if (num_replicates > 1){
			rmse_sds = matrixStats::colSds(rmses)
		} else {
			rmse_sds = rep(0, length(num_trees))
		}
		y_mins = rmse_means - 2 * rmse_sds
		y_maxs = rmse_means + 2 * rmse_sds
		plot_df = data.frame(
			num_trees = num_trees,
			rmse = rmse_means,
			lower = rmse_means - 1.96 * rmse_sds / sqrt(num_replicates),
			upper = rmse_means + 1.96 * rmse_sds / sqrt(num_replicates)
		)
		plot_df = plot_df[is.finite(plot_df$rmse), , drop = FALSE]
		finite_vals = c(plot_df$rmse, plot_df$lower, plot_df$upper)
		finite_vals = finite_vals[is.finite(finite_vals)]
		if (length(finite_vals) == 0){
			warning("RMSE estimates are not finite; skipping plot.")
			return(invisible(rmse_means))
		}
		y_limits = range(finite_vals)
		p = ggplot2::ggplot(plot_df, ggplot2::aes(x = num_trees, y = rmse)) +
			ggplot2::geom_line() +
			ggplot2::geom_point() +
			ggplot2::coord_cartesian(ylim = y_limits) +
			ggplot2::labs(
				title = paste(ifelse(in_sample, "In-Sample", "Out-Of-Sample"), "RMSE by Number of Trees"),
				x = "Number of Trees",
				y = paste(ifelse(in_sample, "In-Sample", "Out-Of-Sample"), "RMSE")
			)
		if (num_replicates > 1){
			p = p + ggplot2::geom_errorbar(
				ggplot2::aes(ymin = lower, ymax = upper),
				color = "grey",
				width = 0.2,
				linewidth = 0.3
			)
		}
		if (verbose){
			print(p)
		}
	}
	if (plot){
		attr(rmse_means, "plot") = p
	}
	invisible(rmse_means)
}
