##Where a model fails: regions of the predictors with systematic held-out errors (check_systematic_error_regions), and new rows far from the training data
##(check_extrapolation). The tree, its test by random signs and the dissimilarity index are the engine's (src/bart_checks.h).

##private: the predictors of the training data, or of prepared new rows, as the checks look at them: the columns of the model matrix and the linear covariates
checked_predictors = function(bart_machine, design){
	x = matrix(as.numeric(design), nrow(design), ncol(design), dimnames = list(NULL, bart_machine$training_data_features_with_missing_features))
	if (is.null(bart_machine$additions$linear)) x else cbind(x, matrix(as.numeric(attr(design, "linear")), nrow(design), dimnames = list(NULL, bart_machine$additions$linear$names)))
}

#' Regions Where a Model Is Systematically Wrong
#'
#' @description
#' Looks for regions of the predictors in which the predictions of a model are too low or too high on average, on records that the model was not fitted to. A small
#' regression tree of the held-out errors on the predictors divides the records into a few regions, and a test by random signs says whether the
#' mean error of each is more than the search for regions would find by chance.
#'
#' @details
#' \strong{Errors.} The error of a record is its response minus its prediction, so a positive mean says that the predictions are too low. For a binary classification model the
#' response is 1 for the first level of the model and 0 for the other, and the prediction its probability; for a model of \code{response_transform = "log"} both are on the
#' logarithmic scale; for count and hurdle models the prediction is the expected response. By default the errors are out of fold: each fold of the training data is predicted by a
#' model with the settings of \code{bart_machine} (and one chain, unless \code{num_chains} was set) fitted to the others, as in-sample errors are too small everywhere and hide what the model
#' has learned by heart. With \code{new_data} and \code{new_y} the model itself predicts these data, which must not be those it was fitted to.
#'
#' \strong{Regions.} The tree splits where that reduces the squared errors the most, down to \code{max_depth} splits, with at least \code{min_size} records per region.
#' It sees the columns of the model matrix (a column per level of a factor) and the linear covariates. An error that depends on something the model was not given cannot
#' be found among its own predictors: give such variables as \code{search_in}, for example a time, a site, or a predictor that was left out.
#'
#' \strong{The test.} The tree looks for the largest mean errors, so ordinary \eqn{p}-values and intervals of its regions would be far too optimistic. Instead
#' every error gets a random sign, \code{num_sign_flips} times, and a tree is grown for each of these sets of errors, which have no systematic part. The \eqn{p}-value of a region is the
#' share of these trees that have a region with a mean error as large, in standard errors. It allows for all regions together, so the smallest one tests whether there is
#' any systematic error, in a region or everywhere. It is exact for independent errors that are symmetric about 0, also if their variance depends on the predictors, and
#' approximate for others, such as those of counts and classes. In 60 simulated data sets of 300 records with a right model, the smallest \eqn{p}-value was below 0.05 in none for a regression and
#' for Poisson counts, in 10\% for negative binomial counts and in 13\% for a binary response (\code{calibration/model_diagnostics/} in the repository).
#' The intervals are the ordinary ones, for the size of the error, and do not allow for the search.
#'
#' \strong{Reading it.} BART shrinks its predictions to the mean, so with enough data small errors at the edges of the predictors are found in good models too.
#' Compare the mean error of a region with the spread of the errors (\code{share_of_mse}, what removing the mean errors would save), and use the regions as a
#' hint: more trees or a smaller \code{k}, a missing predictor or interaction, or a region that deserves more data.
#'
#' @param bart_machine A regression or binary classification model of \code{\link{bartMachine}}, or a model of \code{\link{bart_machine_count}} or
#'   \code{\link{bart_machine_hurdle}}.
#' @param new_data,new_y Data that the model was not fitted to: a data frame with the predictors, and the responses. \code{NULL} (the default):
#'   out-of-fold errors of the training data.
#' @param new_exposure For a count model: the exposures of \code{new_data} (1 each by default).
#' @param search_in The variables in which the regions are looked for, instead of the predictors of the model: a data frame with a row per training row, or per row of \code{new_data}.
#' @param max_depth The largest number of splits between the root of the tree and a region: at most \eqn{2^{max\_depth}} regions.
#' @param min_size The smallest number of records in a region. By default 5\% of the records, and at least 10.
#' @param num_sign_flips The number of sets of random signs of the test. The smallest possible \eqn{p}-value is 1 over this number plus 1.
#' @param k_folds,folds_vec The number of folds, or the fold of each training row.
#' @param conf_level The level of the intervals of the mean errors.
#' @param seed The seed of the folds, their models and the signs; \code{NULL} draws one from \proglang{R}'s random number generator.
#' @param plot If \code{TRUE}, draws the mean errors of the regions with their intervals on the active device.
#' @param verbose If \code{TRUE}, prints progress.
#'
#' @return A data frame with a row per region, the one with the most evidence (the largest absolute statistic) first, and the columns \code{region} (its conditions), \code{n}, \code{mean_error}, \code{lower} and \code{upper} (its
#' interval), \code{statistic} (the mean error over its standard error), \code{p_value}, and \code{share_of_mse} (the share of the mean squared error of all records that is the squared mean
#' error of this region), with the attributes \code{"errors"}, the held-out errors, \code{"region_of_record"}, the row of this data frame that each record belongs to,
#' \code{"folds"}, the fold of each training row (not with \code{new_data}), and \code{"plot"}, the plot (a \pkg{ggplot2} object).
#'
#' @references
#' Breiman L, Friedman JH, Olshen RA, Stone CJ (1984). \emph{Classification and Regression Trees}. Wadsworth.
#'
#' Westfall PH, Young SS (1993). \emph{Resampling-Based Multiple Testing}. Wiley.
#'
#' Wu CFJ (1986). Jackknife, Bootstrap and Other Resampling Methods in Regression Analysis. \emph{The Annals of Statistics}, 14(4), 1261--1295.
#'
#' @seealso \code{\link{check_extrapolation}}, \code{\link{check_calibration}}, \code{\link{plot_y_vs_yhat}}
#' @author Adam Kapelner
#' @examples
#' \dontrun{
#' set.seed(1)
#' X = data.frame(x1 = runif(500), x2 = runif(500), x3 = runif(500))
#' y = 2 * X$x1 + 3 * (X$x2 > 0.8 & X$x3 > 0.7) + rnorm(500)
#'
#' #a model without x3 cannot know the corner; its errors show it when they are looked for in x3 too
#' fit = bartMachine(X[, c("x1", "x2")], y, seed = 1, verbose = FALSE)
#' check_systematic_error_regions(fit, search_in = X, seed = 1)
#'
#' #new data from elsewhere
#' new = data.frame(x1 = runif(300, 0, 2), x2 = runif(300))
#' check_systematic_error_regions(fit, new_data = new, new_y = 2 * new$x1 + rnorm(300), seed = 1)
#' }
#' @export
check_systematic_error_regions = function(bart_machine, new_data = NULL, new_y = NULL, new_exposure = NULL, search_in = NULL, max_depth = 2, min_size = NULL, num_sign_flips = 199, k_folds = 5,
		folds_vec = NULL, conf_level = 0.95, seed = NULL, plot = TRUE, verbose = FALSE){
	what = "check_systematic_error_regions()"
	kind = kind_for_checks(bart_machine, what)
	if (kind == "classes" && bart_machine$pred_type != "classification"){
		stop(what, " is for regression, count, hurdle and binary classification models, not for ", bart_machine$pred_type, " ones, which have an error per level.", call. = FALSE)
	}
	if (kind == "regression" && !is.null(bart_machine$additions$upper) && is.null(new_data)){
		stop(what, " does not support censored responses, whose errors are not known: give new_data with observed responses.", call. = FALSE)
	}
	assert_data_frame(search_in, min.rows = 1, min.cols = 1, null.ok = TRUE)
	assert_int(max_depth, lower = 1, upper = 10)
	assert_int(min_size, lower = 2, null.ok = TRUE)
	assert_int(num_sign_flips, lower = 1)
	assert_number(conf_level, lower = .Machine$double.eps, upper = 1 - .Machine$double.eps)
	assert_int(seed, null.ok = TRUE)
	assert_flag(plot)
	assert_flag(verbose)
	seed = seed_or_from_r(seed)
	checked = predictions_to_check(bart_machine, kind, new_data, new_y, new_exposure, NULL, k_folds, folds_vec, seed, verbose, what)
	errors = if (kind == "classes") as.numeric(as.character(checked$y) == bart_machine$y_levels[1]) - checked$probabilities[, 1] else as.numeric(checked$y) - checked$mean
	n = length(errors)
	if (!is.null(search_in) && nrow(search_in) != n){
		stop("search_in must have a row for each of the ", n, " records; it has ", nrow(search_in), ".", call. = FALSE)
	}
	if (!is.null(search_in) || kind %in% c("count", "hurdle")){
		x = pre_process_training_data(if (!is.null(search_in)) search_in else if (is.null(new_data)) bart_machine$X else new_data[, colnames(bart_machine$X), drop = FALSE])$data
		storage.mode(x) = "double"
	} else {
		x = checked_predictors(bart_machine, if (is.null(new_data)) training_design_rows(bart_machine) else checked$design)
	}
	if (is.null(min_size)){
		min_size = max(10, ceiling(0.05 * n))
	}
	r = bart_error_regions_cpp(unname(x), colnames(x), errors, as.integer(max_depth), as.integer(min_size), as.integer(num_sign_flips), conf_level, seed,
		as.integer(bart_machine_num_cores()))
	out = data.frame(r[c("region", "n", "mean_error", "lower", "upper", "statistic", "p_value", "share_of_mse")], stringsAsFactors = FALSE)
	attr(out, "errors") = errors
	attr(out, "region_of_record") = r$region_of_record
	attr(out, "folds") = checked$folds
	attr(out, "plot") = error_regions_plot(out, conf_level)
	if (plot){
		print(attr(out, "plot"))
	}
	out
}

##private: the mean errors of the regions
error_regions_plot = function(regions, conf_level){
	labels = paste0(regions$region, "\n(n = ", regions$n, ", p = ", format(round(regions$p_value, 3), trim = TRUE), ")")
	regions$group = factor(labels, levels = rev(labels))
	ggplot2::ggplot(regions, ggplot2::aes(x = mean_error, y = group)) +
		ggplot2::geom_vline(xintercept = 0, color = "black") +
		ggplot2::geom_segment(ggplot2::aes(x = lower, xend = upper, yend = group), color = "blue") +
		ggplot2::geom_point(color = "blue") +
		ggplot2::labs(title = paste0("Assessment of Systematic Error by Region\nMean held-out errors and ", format(100 * conf_level), "% intervals"),
			x = "Mean Error (response minus prediction)", y = NULL)
}

#' New Data Far from the Training Data
#'
#' @description
#' Flags new rows that are far from every row a model was fitted to. The predictions of trees do not change beyond the training data, and their intervals
#' do not grow there as they should, so neither shows that a prediction is an extrapolation.
#'
#' @details
#' Two things are reported for every new row. The first is the dissimilarity index of \cite{Meyer and Pebesma (2021)}: the Euclidean distance to the nearest training row, divided by the mean distance
#' between training rows. The columns of the model matrix are divided by their standard deviations and multiplied by the share of the splits that the
#' model makes on them, so that a predictor that the model does not use does not count. A row is flagged if its index is above a threshold: the largest index of the training rows themselves (each to its
#' nearest other row) after leaving out outliers, those above the third quartile by more than 1.5 times the interquartile range. By this rule a few percent of rows from the
#' distribution of the training data are flagged too.
#'
#' The second is the list of the numeric predictors, linear covariates included, whose value is outside of the range of the training data. This is about one
#' predictor at a time, and sees no unusual combination, but it includes predictors that vary little or matter little.
#'
#' With missing values, two rows are compared in the predictors that both have. With more than 5000 training rows the threshold and the mean distance come from 5000
#' of them, evenly spaced; the nearest row is always looked for among all.
#'
#' @param bart_machine A model of \code{\link{bartMachine}} with its training data.
#' @param new_data A data frame with the predictors.
#' @param plot If \code{TRUE}, draws the distribution of the index for the new and the training rows, with the threshold, on the active device.
#'
#' @return A data frame with a row per row of \code{new_data} and the columns \code{dissimilarity}, \code{flagged}, \code{nearest} (the number of the nearest training row) and
#' \code{outside} (the names of the predictors outside of their training ranges, separated by commas, or an empty string), with the attributes \code{"threshold"}, \code{"training"} (the index of the training rows), \code{"weights"} (of the columns of the
#' model matrix) and \code{"plot"} (a \pkg{ggplot2} object).
#'
#' @references
#' Meyer H, Pebesma E (2021). Predicting into Unknown Space? Estimating the Area of Applicability of Spatial Prediction Models. \emph{Methods in Ecology and Evolution}, 12(9), 1620--1633.
#' \doi{10.1111/2041-210X.13650}
#'
#' @seealso \code{\link{check_systematic_error_regions}}
#' @author Adam Kapelner
#' @examples
#' \dontrun{
#' set.seed(1)
#' X = data.frame(x1 = runif(200), x2 = runif(200))
#' fit = bartMachine(X, 3 * X$x1 + rnorm(200), seed = 1, verbose = FALSE)
#' check_extrapolation(fit, data.frame(x1 = c(0.5, 3), x2 = 0.5))
#' }
#' @export
check_extrapolation = function(bart_machine, new_data, plot = TRUE){
	assert_class(bart_machine, "bartMachine")
	assert_data_frame(new_data, min.rows = 1)
	assert_flag(plot)
	check_model(bart_machine, multiclass_ok = TRUE)
	need_training_data(bart_machine, "check_extrapolation()")
	if (bart_machine$n < 3){
		stop("check_extrapolation() needs at least 3 training rows.", call. = FALSE)
	}
	stop_if_incomplete(bart_machine, new_data)
	prepared = prepare_prediction_data(bart_machine, new_data)
	design = training_design_rows(bart_machine)
	forests = if (identical(bart_machine$pred_type, "multiclass")) bart_machine$fit$forests else list(bart_machine$fit$forest)
	weights = engine_row_means(matrix(unlist(lapply(forests, bart_inclusion_shares_cpp, count_trees = FALSE)), bart_machine$p, length(forests)))
	if (!any(weights > 0, na.rm = TRUE)){ #a model without any split
		weights = rep(1, bart_machine$p)
	}
	d = bart_dissimilarity_cpp(matrix(as.numeric(design), nrow(design), ncol(design)), matrix(as.numeric(prepared), nrow(prepared), ncol(prepared)), weights,
		as.integer(bart_machine_num_cores()))
	#the ranges of the numeric predictors, not of the dummies of factors
	training = training_data(bart_machine)
	numeric_ones = setdiff(names(training)[vapply(training, is.numeric, TRUE)], bart_machine$additions$group$name)
	outside = rep("", nrow(new_data))
	if (length(numeric_ones)){
		as_numbers = function(data) matrix(as.numeric(unlist(data[numeric_ones])), nrow(data), length(numeric_ones))
		outside = apply(bart_outside_range_cpp(as_numbers(training), as_numbers(new_data)), 1, function(beyond) paste(numeric_ones[beyond], collapse = ", "))
	}
	out = data.frame(dissimilarity = ifelse(is.nan(d$index), NA, d$index), flagged = d$flagged, nearest = d$nearest, outside = outside, stringsAsFactors = FALSE)
	attr(out, "threshold") = d$threshold
	attr(out, "training") = d$training
	attr(out, "weights") = setNames(weights, bart_machine$training_data_features_with_missing_features)
	attr(out, "plot") = extrapolation_plot(out, d$training, d$threshold)
	if (plot){
		print(attr(out, "plot"))
	}
	out
}

##private: the dissimilarity of the new and the training rows, as distribution functions
extrapolation_plot = function(rows, training, threshold){
	known = function(v) sort(v[!is.na(v)])
	groups = list(training = known(training), new = known(rows$dissimilarity))
	steps = do.call(rbind, lapply(names(groups), function(g) if (length(groups[[g]])) data.frame(x = groups[[g]], value = seq_along(groups[[g]]) / length(groups[[g]]), group = g)))
	ggplot2::ggplot(steps, ggplot2::aes(x = x, y = value, color = group)) +
		ggplot2::geom_step() +
		ggplot2::geom_point(size = 0.8) +
		ggplot2::geom_vline(xintercept = threshold, linetype = "dashed") +
		ggplot2::scale_color_manual(values = c(training = "gray50", new = "blue")) +
		ggplot2::labs(title = paste0("Assessment of Extrapolation\n", sum(rows$flagged, na.rm = TRUE), " of ", nrow(rows), " new rows are beyond the threshold"), #same bits: a count
			x = "Dissimilarity to the Nearest Training Row", y = "Share of the Rows up to It", color = NULL)
}
