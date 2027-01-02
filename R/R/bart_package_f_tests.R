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
#' total misclassification error; for ordinal models (an ordered factor with three or more levels), it is the ranked probability score of the
#' in-sample class probabilities, the sum over the cutpoints of the Brier scores of \eqn{P(y \le k)}{P(y <= k)}, which is smaller for a better fit.\cr A
#' p-value can then be generated as follows. Let \eqn{b} be the number of permutation samples that fit at least as well as the
#' model: for regression, those with a Pseudo-Rsq at least as large as the observed Pseudo-Rsq; for classification, those with a
#' total misclassification error (for ordinal models a ranked probability score) at most as large as the observed one. The p-value is \code{(b + 1) / (num_permutations + 1)}: the
#' model itself counts as one of the samples (Phipson and Smyth 2010). The smallest possible p-value is therefore
#' \code{1 / (num_permutations + 1)}, never 0. (Before version 2.1.0 it was \code{b / (num_permutations + 1)}.)
#'
#' With \code{stop_alpha}, permutations are made one after another until \eqn{h}, \code{stop_alpha * (num_permutations + 1)} rounded down, of them fit at least as well
#' as the model, or until there are \code{num_permutations}. If \eqn{m} permutations were made, \eqn{b} of them as good, the p-value is \code{(b + 1) / (m + 1)}
#' (the sequential p-value of Besag and Clifford 1991, counting the model itself). It is valid at every level, only less precise when it is large.
#'
#' The models built on permuted data have all the settings of \code{bart_machine}, also its number of chains and draws and its
#' \code{interaction_constraints}.
#'
#' For an ordinal model, \code{covariates} can also name \code{linear_covariates} and the column of the \code{random_intercepts}. The rows of the latter are permuted as
#' those of a covariate, which tests whether the groups matter given the other covariates. Without \code{covariates} the response is permuted against
#' everything, the groups included.
#'
#' This is the test for whether a column matters given the others. The \eqn{p}-value does not say how much it matters: for that, compare the error of
#' \code{\link{k_fold_cv}} with and without the column. \code{\link{var_selection_by_permute}} asks another question, and can leave out a column whose
#' test rejects.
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
#' on the original training data set. For ordinal models, it is the ranked probability score on the original training data set.}
#' \item{pval}{The approximate p-value for this test (see details).
#' }
#' \item{statistic}{Only for multiclass and ordinal models: the name of the error metric.}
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
#' \code{\link{var_selection_by_permute}}, \code{\link{investigate_var_importance}}, \code{\link{bartMachine_multiclass}}
#'
#' @author
#' Adam Kapelner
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
	importance_test_of(bart_machine, covariates, num_permutations, plot, verbose, stop_alpha)
}

##private: cov_importance_test() and, with sign_flip_design, linearity_test(): the design whose least-squares residuals the response of the model
##is, for the null draws of the sign-flip test (permuted_fit in bart_refits.h) in place of permutations
importance_test_of = function(bart_machine, covariates, num_permutations, plot, verbose, stop_alpha, sign_flip_design = NULL){
	check_model(bart_machine, multiclass_ok = TRUE)
	if (identical(bart_machine$pred_type, "multiclass")){
		return(cov_importance_test_multiclass(bart_machine, covariates, num_permutations, plot, verbose))
	}
	stop_if_sampler_additions(bart_machine, "cov_importance_test", ordinal_ok = TRUE)
	is_ordinal = bart_machine$pred_type == "ordinal"
	need_training_data(bart_machine, "cov_importance_test()")
	if (!is_ordinal) need_in_sample_fit(bart_machine, "cov_importance_test()")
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
	observed_error_estimate = if (is_ordinal) observed_loss_ordinal(bart_machine) else
		ifelse(bart_machine$pred_type == "regression", bart_machine$PseudoRsq, bart_machine$misclassification_error)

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
	columns = if (is_ordinal) ordinal_test_columns(bart_machine, covariates) else
		as.integer(unlist(lapply(covariates, columns_of_covariate, bart_machine = bart_machine)))
	permutation_samples_of_error = if (is_ordinal) permuted_losses_ordinal(bart_machine, columns, num_permutations, stop_alpha, limit, verbose) else
		bart_permuted_fit_cpp(training_predictors(bart_machine), engine_response(bart_machine),
			settings, prior_variance_settings(bart_machine), columns - 1L,
			as.integer(num_permutations), bart_machine$prob_rule_class, as.integer(bart_machine_num_cores()), verbose,
			if (is.null(stop_alpha)) NA_real_ else as.numeric(stop_alpha), limit, sign_flip_design)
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
				title = paste(title, "Null Samples of", switch(bart_machine$pred_type, regression = "Pseudo-R^2's", ordinal = "Ranked Probability Scores",
					"Misclassification Errors")),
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
	if (is_ordinal){
		result$statistic = "ranked probability score (in-sample)"
	}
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
#' BART is fitted to the residuals \eqn{r = (I - H) y} of the linear model, and its pseudo-\eqn{R^2} is compared with that of BART models of
#' \code{num_permutations} null draws of the residuals, as in \code{\link{cov_importance_test}}. Since version 2.3.0 the null draws are not
#' permutations of \eqn{r} but sign flips: draw \eqn{b} is \eqn{r^{(b)} = (I - H)\,\mathrm{diag}(s^{(b)})\,D r}, with independent random signs
#' \eqn{s_i^{(b)} = \pm 1}, \eqn{D = \mathrm{diag}(1 / \sqrt{1 - h_i})} and \eqn{h_i} the leverages (the diagonal of the hat matrix \eqn{H}).
#' Each part has a reason:
#' \itemize{
#'   \item Under the null the mean of \eqn{y} is linear, so \eqn{r = (I - H)\varepsilon} depends only on the noise. If the noise is independent and
#'   symmetric about 0, flipping the sign of \eqn{\varepsilon_i} does not change its distribution, whatever its variance: \eqn{s_i\varepsilon_i}
#'   keeps the size of record \eqn{i}'s noise on record \eqn{i}. That is the wild bootstrap (Wu 1986; Liu 1988; Mammen 1993); with the
#'   observed data counted as one of the draws, flipping the signs of the noise gives an exact test (Hemerik, Goeman and Finos 2020). The test
#'   flips those of the residuals, the noise less its projection on the design, so it is exact only approximately, the closer the smaller the
#'   leverages (about \eqn{p / n}). A permutation instead moves the size of one
#'   record's noise to another's, so with unequal variances (heteroskedasticity) the permuted residuals no longer look like the observed ones and
#'   the test rejected linear data too often.
#'   \item The leverage scaling: \eqn{\mathrm{Var}(r_i) = (1 - h_i)\sigma_i^2}, smaller than that of the noise, most of all for records far
#'   from the others; dividing by \eqn{\sqrt{1 - h_i}} gives every record about the variance of its noise again (as the HC3 correction does,
#'   Davidson and Flachaire 2008).
#'   \item The projection \eqn{I - H}: the observed residuals are orthogonal to every column of the design, so the linear part of any model of
#'   them is 0. Permuted or sign-flipped residuals are not, and BART fitted part of the linear trend they then have, which made the null draws fit
#'   better than the observed residuals and the test conservative. Taking the residuals of the regression once more gives the draws the same
#'   orthogonality (Freedman and Lane 1983).
#' }
#' In simulations for version 2.3.0 (100 data sets per cell, 19 null draws, so 5\% is the smallest p-value), linear data with homoskedastic noise
#' were rejected at the 5\% level in 5\% (n = 100) and 3\% (n = 500) of the data sets, against 0\% and 1\% with permutations, and with noise
#' whose sd rises from 0.5 to 1.5 along one predictor in 7\% and 8\% (permutations: 2\% and 8\%; in the calibration study,
#' \code{calibration/inference/linearity_study.R}, 10.5\% at n = 500). The power against the Friedman function at n = 100 doubled, to 41\% from
#' 20\%. The test still assumes independent noise that is symmetric about 0: strongly skewed noise, or noise whose spread depends on the predictors
#' in a way
#' that its sign does not undo, can still look like non-linearity, so a rejection says that the residuals are not such noise. With \code{lin_mod},
#' the projection uses the model matrix of \code{lin_mod} evaluated at \code{X}, so \code{lin_mod} should be the least-squares fit of
#' \code{y} on \code{X}. Neither \code{X} nor \code{y} may have missing values.
#'
#' References: Freedman, D. and Lane, D. (1983), A nonstochastic interpretation of reported significance levels, \emph{Journal of Business and
#' Economic Statistics} 1(4), 292--298. Wu, C. F. J. (1986), Jackknife, bootstrap and other resampling methods in regression analysis,
#' \emph{The Annals of Statistics} 14(4), 1261--1295. Liu, R. Y. (1988), Bootstrap procedures under some non-i.i.d. models, \emph{The Annals of
#' Statistics} 16(4), 1696--1708. Mammen, E. (1993), Bootstrap and wild bootstrap for high dimensional linear models, \emph{The Annals of
#' Statistics} 21(1), 255--285. Davidson, R. and Flachaire, E. (2008), The wild bootstrap, tamed at last, \emph{Journal of Econometrics} 146(1),
#' 162--169. Hemerik, J., Goeman, J. J. and Finos, L. (2020), Robust testing in generalized linear models by sign flipping score contributions,
#' \emph{Journal of the Royal Statistical Society: Series B} 82(3), 841--864.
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
  if (isFALSE(args$wait)){
    stop("linearity_test() has no wait = FALSE: it tests with the model, so it has to wait for it.", call. = FALSE)
  }
  assert_class(lin_mod, "lm", null.ok = TRUE)
  assert_data_frame(X, null.ok = TRUE)
  if (!is.null(y)) assert_atomic_vector(y)
  assert_int(num_permutations, lower = 1)
  assert_flag(plot)
  assert_flag(verbose)
  if (is.null(lin_mod) && (is.null(X) || is.null(y))) {
      stop("Give lin_mod, or both X and y.", call. = FALSE)
  }

  assert_number(stop_alpha, lower = 0, upper = 1, null.ok = TRUE)

	if (!is.null(X) && !is.null(y) && length(y) != nrow(X)){
		stop("y has ", length(y), " values but X has ", nrow(X), " rows: give one response per row.", call. = FALSE)
	}
	#the design of the linear model, on whose columns (and an intercept) the null draws are projected
	if (is.null(lin_mod)){
		design = unname(pre_process_training_data(X)$data)
		residuals = as.numeric(bart_ols_residuals_cpp(design, as.numeric(y)))
	} else {
		lin_terms = delete.response(terms(lin_mod))
		design = model.matrix(lin_terms, model.frame(lin_terms, X, xlev = lin_mod$xlevels, na.action = na.pass))
		design = unname(design[, colnames(design) != "(Intercept)", drop = FALSE])
		residuals = as.numeric(y - predict(lin_mod, X))
	}
	if (anyNA(design) || anyNA(residuals)){
		stop("linearity_test() needs X and y without missing values.", call. = FALSE)
	}
	storage.mode(design) = "double"
	bart_mod = do.call(bartMachine, c(list(X, residuals, verbose = verbose), args))
	importance_test_of(bart_mod, NULL, num_permutations, plot, verbose, stop_alpha, sign_flip_design = design)
}
