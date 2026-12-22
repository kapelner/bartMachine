##function to permute columns of X and check BART's performance
#' Importance Test for Covariate(s) of Interest
#'
#' @description
#' This function tests the null hypothesis \eqn{H_0}: These covariates of interest
#' do not affect the response under the assumptions of the BART
#' model.
#'
#' @details
#' To test the importance of a covariate or a set of covariates of interest on the response, this function generates
#' \code{num_permutations} BART models with the covariate(s) of interest permuted (differently each time).
#' The rows of several covariates are permuted together, as a unit, which preserves the relations between them, such as collinearity
#' (before version 2.1.0 each covariate was permuted by itself).
#' On each run, a measure of fit is recorded. For regression, the metric is Pseudo-Rsq; for classification, it is
#' total misclassification error.\cr A
#' p-value can then be generated as follows. Let \eqn{b} be the number of permutation samples that fit at least as well as the
#' model: for regression, those with a Pseudo-Rsq at least as large as the observed Pseudo-Rsq; for classification, those with a
#' total misclassification error at most as large as the observed one. The p-value is \code{(b + 1) / (num_permutations + 1)}: the
#' model itself counts as one of the samples (Phipson and Smyth 2010). The smallest possible p-value is therefore
#' \code{1 / (num_permutations + 1)}, never 0. (Before version 2.1.0 it was \code{b / (num_permutations + 1)}.)
#'
#' With \code{stop_alpha}, permutations are made one after another until \eqn{h}, \code{stop_alpha * (num_permutations + 1)} rounded down, of them fit at least as well
#' as the model, or until there are \code{num_permutations}. If \eqn{m} permutations were made, \eqn{b} of them as good, the p-value is \code{(b + 1) / (m + 1)}
#' (the sequential p-value of Besag and Clifford 1991, counting the model itself). It is valid at every level, only less precise when it is large.
#'
#' The models built on permuted data have all the settings of \code{bart_machine}, also its number of chains and draws and its
#' \code{interaction_constraints}.
#' @param bart_machine An object of class ``bart_machine''.
#' @param covariates A vector of names of covariates of interest to be tested for having an effect on the response. A value of NULL
#'   indicates an omnibus test for all covariates having an effect on the response. If the name of a covariate is a factor,
#'   the entire factor will be permuted. We do not recommend entering the names of factor covariate dummies.
#' @param num_permutations The number of times to permute the covariates of interest and create a corresponding new BART model (see details).
#' @param stop_alpha Optional early stopping: a significance level such as 0.05. The test then ends as soon as so many permuted models fit at least as
#'   well as the model that it cannot reject at this level any more, which saves most of the time when there is no effect. The decision at this level is always that
#'   of the full test. Default is \code{NULL}, no early stopping.
#' @param plot If \code{TRUE}, this produces a histogram of the Pseudo-Rsq's / total misclassification error rates from
#'   the \code{num_permutations} BART models created with the \code{covariates} permuted. The plot also illustrates
#'   the observed Pseudo-Rsq's / total misclassification error rate from the original training data and indicates
#'   the test's p-value.
#' @param verbose If TRUE, prints progress and summary messages. The default is \code{getOption("bartMachine.verbose", TRUE)}, so \code{options(bartMachine.verbose = FALSE)} silences it for the session (see Quiet mode in \code{\link{bartMachine}}).
#' @param \dots Only accepts the names that arguments had before version 2.1.0, with a warning; they become errors in 4.0.0. Anything else is an error.
#'
#' @return
#' \item{permutation_samples_of_error}{A vector which records the error metric of the BART models with the covariates permuted (see details).}
#' \item{observed_error_estimate}{For regression, this is the Pseudo-Rsq on the original
#' training data set. For classification, this is the observed total misclassification error
#' on the original training data set.}
#' \item{pval}{The approximate p-value for this test (see details).
#' }
#'
#' @references
#' Adam Kapelner, Justin Bleich (2016). bartMachine: Machine Learning
#' with Bayesian Additive Regression Trees. Journal of Statistical
#' Software, 70(4), 1-40. \doi{10.18637/jss.v070.i04}
#'
#' Julian Besag, Peter Clifford (1991). Sequential Monte Carlo p-values. Biometrika, 78(2), 301-304. \doi{10.1093/biomet/78.2.301}
#'
#' Belinda Phipson, Gordon K. Smyth (2010). Permutation P-values Should Never Be Zero: Calculating Exact P-values When
#' Permutations Are Randomly Drawn. Statistical Applications in Genetics and Molecular Biology, 9(1), Article 39.
#' \doi{10.2202/1544-6115.1585}
#'
#' @seealso
#' \code{\link{bartMachine_multiclass}}
#'
#' @author
#' Adam Kapelner and Justin Bleich
#'
#' @note
#' This function is parallelized by the number of cores set in \code{\link{set_bart_machine_num_cores}}.
#'
#' @examples
#' \dontrun{
#' ##regression example
#' 
#' ##generate Friedman data
#' set.seed(11)
#' n  = 200
#' p = 5
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##build BART regression model
#' bart_machine = bartMachine(X, y)
#' 
#' ##now test if X[, 1] affects Y nonparametrically under the BART model assumptions
#' cov_importance_test(bart_machine, covariates = c(1))
#' ## note the plot and the printed p-value
#' 
#' }
#' @export
cov_importance_test = function(bart_machine, covariates = NULL, num_permutations = 100, plot = TRUE, verbose = getOption("bartMachine.verbose", TRUE), ..., stop_alpha = NULL){
  accept_old_names(list(...))
  assert_class(bart_machine, "bartMachine")
  # covariates can be numeric (indices) or character (names) or NULL
  assert(
    check_numeric(covariates, null.ok = TRUE, min.len = 1, lower = 1),
    check_character(covariates, null.ok = TRUE, min.len = 1),
    combine = "or"
  )
  assert_int(num_permutations, lower = 1)
  assert_flag(plot)
  assert_flag(verbose)
  assert_number(stop_alpha, lower = 0, upper = 1, null.ok = TRUE)

	check_model(bart_machine, multiclass_ok = TRUE)
	if (identical(bart_machine$pred_type, "multiclass")){
		return(cov_importance_test_multiclass(bart_machine, covariates, num_permutations, plot, verbose))
	}
	stop_if_sampler_additions(bart_machine, "cov_importance_test")
	need_training_data(bart_machine, "cov_importance_test()")
	#be able to handle regular expressions to find the covariates
	
	all_covariates = bart_machine$training_data_features_with_missing_features
	
	if (is.null(covariates)){
		title = "bartMachine omnibus test for covariate importance\n"
	} else if (length(covariates) <= 3){
		if (inherits(covariates[1], "numeric")){
			cov_names = paste(all_covariates[covariates], collapse = ", ")
		} else {
			cov_names = paste(covariates, collapse = ", ")
		}
		title = paste("bartMachine test for importance of covariate(s):", cov_names, "\n")
	} else {
		title = paste("bartMachine test for importance of", length(covariates), "covariates", "\n")
	}
	if (verbose){
		cat(title)
	}
	observed_error_estimate = ifelse(bart_machine$pred_type == "regression", bart_machine$PseudoRsq, bart_machine$misclassification_error)

	#the rows of all the covariates are permuted together, which keeps the relations between them (Kapelner and Bleich 2016); without
	#covariates the response is permuted
	#They are compared with the fit of the model itself, so they have its settings, also its number of chains (the fit of an average over
	#more chains, or over more draws, is another one even without any effect)
	settings = bart_machine$engine_settings
	#with stop_alpha the engine stops once so many permuted models are at least as good as the model that the p-value is above stop_alpha whatever
	#the others do (bart_permutation_stop_after() of the C interface)
	limit = observed_error_estimate
	if (bart_machine$pred_type == "classification"){ #compared after rounding, see below: the largest error that rounds to at most that of the model
		errors = (0 : bart_machine$n) / bart_machine$n
		limit = max(errors[round(errors, 3) <= observed_error_estimate])
	}
	permutation_samples_of_error = bart_permuted_fit_cpp(training_predictors(bart_machine), engine_response(bart_machine),
			settings, prior_variance_settings(bart_machine),
			as.integer(unlist(lapply(covariates, columns_of_covariate, bart_machine = bart_machine))) - 1L,
			as.integer(num_permutations), bart_machine$prob_rule_class, as.integer(bart_machine_num_cores()), verbose,
			if (is.null(stop_alpha)) NA_real_ else as.numeric(stop_alpha), limit)
	if (bart_machine$pred_type == "classification"){
		permutation_samples_of_error = round(permutation_samples_of_error, 3) #as the error of the model is
	}
	if (verbose){
		cat("\n")
	}

	##compute p-value
	#the share of the models, the null models and the model itself, that fit at least as well as the model. Counting the model itself keeps the
	#p-value above 0 and the test at its level (Phipson and Smyth 2010). Misclassification errors take few values, so ties are common and
	#leaving them out would make the test reject too often
	at_least_as_good = if (bart_machine$pred_type == "regression"){
		permutation_samples_of_error >= observed_error_estimate
	} else {
		permutation_samples_of_error <= observed_error_estimate
	}
	pval = (sum(at_least_as_good) + 1) / (length(permutation_samples_of_error) + 1) #same bits: a count of logicals
	
	plot_obj = NULL
	if (plot){
		#about 25 bars for 100 permutations, over the range of the null samples
		num_bins = min(50, max(10, round(length(permutation_samples_of_error) / 4)))
		null_range = range(permutation_samples_of_error, na.rm = TRUE)
		bin_width = diff(null_range) / num_bins
		if (bart_machine$pred_type == "classification"){
			#the errors are multiples of 1 / n: bars that hold different numbers of them would show gaps and peaks that are not there
			bin_width = max(1, ceiling(bin_width * bart_machine$n - 1e-8)) / bart_machine$n
		} else if (bin_width == 0){
			bin_width = max(abs(null_range[1]), 1) / 1000
		}
		x_limits = range(null_range, observed_error_estimate) + c(-1, 1) * bin_width
		plot_df = data.frame(error = permutation_samples_of_error)
		plot_obj = ggplot2::ggplot(plot_df, ggplot2::aes(x = error)) +
			ggplot2::geom_histogram(binwidth = bin_width, center = null_range[1], fill = "gray70", color = "white", linewidth = 0.2) +
			ggplot2::geom_vline(xintercept = observed_error_estimate, color = "blue", linewidth = 1) +
			ggplot2::coord_cartesian(xlim = x_limits) +
			ggplot2::labs(
				title = paste(title, "Null Samples of", ifelse(bart_machine$pred_type == "regression", "Pseudo-R^2's", "Misclassification Errors")),
				x = paste("permutation samples\n pval =", round(pval, 3)),
				y = "count"
			) +
			ggplot2::theme_minimal()
		if (verbose){
			print(plot_obj)
		}
	}
	if (verbose){
		cat("p_val = ", pval, "\n")
	}
	result = list(
		permutation_samples_of_error = permutation_samples_of_error,
		observed_error_estimate = observed_error_estimate,
		pval = pval
	)
	if (!is.null(plot_obj)){
		attr(result, "plot") = plot_obj
	}
	invisible(result)
}

##private: the columns of the model matrix that belong to a covariate: a column number is that column, the name of a predictor all
##its columns (the dummies of a factor and of its missing values), the name of a dummy that one
columns_of_covariate = function(bart_machine, covariate){
	features = bart_machine$training_data_features_with_missing_features
	columns = if (is.numeric(covariate)){
		intersect(covariate, seq_along(features))
	} else if (covariate %in% names(bart_machine$X)){
		which(bart_machine$data_column == match(covariate, names(bart_machine$X)) - 1)
	} else {
		which(features == covariate)
	}
	if (length(columns) == 0){
		stop("Covariate \"", covariate, "\" not found in design matrix.", call. = FALSE)
	}
	as.integer(columns)
}

#' Test of Linearity
#'
#' @description
#' Test to investigate \eqn{H_0:} the functional relationship between the response and the
#' regressors is linear. We fit a linear model and then test if the residuals are a function
#' of the regressors using the BART model (see Details).
#'
#' @details
#' BART is fitted to the residuals of the linear model, and \code{\link{cov_importance_test}} of all its covariates says whether
#' they explain the residuals. Permuting assumes that the residuals are exchangeable, which unequal variances break, so the test
#' takes heteroskedasticity for non-linearity. In the package's calibration study (\code{calibration/inference/linearity_study.R}:
#' 200 data sets per cell, 100 permutations, 50 trees), a response linear in its mean whose noise sd rises from 0.5 to 1.5 along one
#' predictor was rejected at n = 500 in 10.5\% of the data sets at the 5\% level and 17\% at the 10\% level, about twice the promised
#' rate (1\% and 2.5\% at n = 100). A rejection therefore says that the residuals are not exchangeable noise (non-linearity or
#' heteroskedasticity), not necessarily that the mean is non-linear: check the residuals' spread, e.g. plotted against the fitted
#' values, before concluding. With homoskedastic linear data the test is conservative (at most 4.5\% rejected at the 5\% level, 0 to
#' 1.5\% at n = 100), which costs it power against small departures, especially with few records.
#' @param lin_mod A linear model you can pass in if you do not want to use the default which is \code{lm(y ~ X)}. Default is \code{NULL} which should be used if you pass in \code{X} and \code{y}.
#' @param X Data frame of predictors. Factors are automatically converted to dummies internally. Default is \code{NULL} which should be used if you pass in \code{lin_mode}.
#' @param y Vector of response variable. If \code{y} is \code{numeric} or \code{integer}, a BART model for regression is built. If \code{y} is a factor with two levels, a BART model for classification is built.
#'   Default is \code{NULL} which should be used if you pass in \code{lin_mode}.
#' @param num_permutations This function relies on \code{\link{cov_importance_test}} (see documentation there for details).
#' @param plot This function relies on \code{\link{cov_importance_test}} (see documentation there for details).
#' @param verbose If TRUE, prints progress and summary messages. The default is \code{getOption("bartMachine.verbose", TRUE)}, so \code{options(bartMachine.verbose = FALSE)} silences it for the session (see Quiet mode in \code{\link{bartMachine}}).
#' @param ... Additional parameters to be passed to \code{bartMachine}, the model constructed on the residuals of the linear model.
#' @param stop_alpha This function relies on \code{\link{cov_importance_test}} (see documentation there for details).
#'
#' @return
#' \item{permutation_samples_of_error}{	This function relies on \code{\link{cov_importance_test}} (see documentation there for details).
#' }
#' \item{observed_error_estimate}{	This function relies on \code{\link{cov_importance_test}} (see documentation there for details).
#' }
#' \item{pval}{The approximate p-value for this test. See the documentation at \code{\link{cov_importance_test}}.
#' }
#'
#' @seealso
#' \code{\link{cov_importance_test}}
#'
#' @author
#' Adam Kapelner
#'
#' @examples
#' \dontrun{
#' ##regression example
#' 
#' ##generate Friedman data i.e. a nonlinear response model
#' set.seed(11)
#' n  = 200
#' p = 5
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##now test if there is a nonlinear relationship between X1, ..., X5 and y.
#' linearity_test(X = X, y = y)
#' ## note the plot and the printed p-value.. should be approx 0
#' 
#' #generate a linear response model
#' y = 1 * X[ ,1] + 3 * X[,2] + 5 * X[,3] + 7 * X[ ,4] + 9 * X[,5] + rnorm(n)
#' linearity_test(X = X, y = y)
#' ## note the plot and the printed p-value.. should be > 0.05
#' 
#' }
#' @export
linearity_test = function(lin_mod = NULL, X = NULL, y = NULL, ..., num_permutations = 100, plot = TRUE, verbose = getOption("bartMachine.verbose", TRUE), stop_alpha = NULL){
  args = accept_old_names(list(...), pass_on = TRUE)
  assert_class(lin_mod, "lm", null.ok = TRUE)
  assert_data_frame(X, null.ok = TRUE)
  if (!is.null(y)) assert_atomic_vector(y)
  assert_int(num_permutations, lower = 1)
  assert_flag(plot)
  assert_flag(verbose)
  if (is.null(lin_mod) && (is.null(X) || is.null(y))) {
      stop("Give lin_mod, or both X and y.", call. = FALSE)
  }

	residuals = if (is.null(lin_mod)){
		as.numeric(bart_ols_residuals_cpp(unname(pre_process_training_data(X)$data), as.numeric(y)))
	} else {
		y - predict(lin_mod, X)
	}
	bart_mod = do.call(bartMachine, c(list(X, residuals, verbose = verbose), args))
	cov_importance_test(bart_mod, num_permutations = num_permutations, plot = plot, verbose = verbose, stop_alpha = stop_alpha)
}
