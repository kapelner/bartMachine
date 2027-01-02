##The additions to the sampler of version 2.3.0 (src/bart_augment.h): a linear part with random intercepts, censored responses,
##ordinal responses and heteroskedastic BART. build_bart_machine sets them up with setup_sampler_additions; the prediction
##functions call the engine's posterior of such models (bart::augmented_posterior) through additions_posterior. All computation is in the engine:
##R checks the arguments, converts the data and names the results.

##private: the additions that build_bart_machine was asked for, checked, with what they need of the data. NULL if none.
setup_sampler_additions = function(X, y, linear_covariates, random_intercepts, censored, y_upper, heteroskedastic, num_variance_trees,
		ordinal_link = "probit", quantile = NULL, nonparametric_errors = FALSE, error_prior = NULL, response_transform = "none", variance_prior_sd = 1.5){
	assert_choice(ordinal_link, c("probit", "cloglog"))
	assert_character(linear_covariates, min.len = 1, unique = TRUE, any.missing = FALSE, null.ok = TRUE)
	assert_string(random_intercepts, null.ok = TRUE)
	assert_logical(censored, any.missing = FALSE, null.ok = TRUE)
	assert_numeric(y_upper, any.missing = FALSE, null.ok = TRUE)
	assert_flag(heteroskedastic)
	assert_int(num_variance_trees, lower = 1)
	ordinal = is.ordered(y) && nlevels(y) > 2
	if (ordinal_link != "probit" && !ordinal){
		stop("ordinal_link is for ordered factors with three or more levels.", call. = FALSE)
	}
	error_prior = check_error_prior(nonparametric_errors, error_prior, y, random_intercepts, !is.null(censored) || !is.null(y_upper), heteroskedastic, response_transform, quantile)
	if (is.null(linear_covariates) && is.null(random_intercepts) && is.null(censored) && is.null(y_upper) && !heteroskedastic && !ordinal && is.null(quantile) && !nonparametric_errors){
		return(NULL)
	}
	out = list(ordinal = ordinal, heteroskedastic = heteroskedastic, num_variance_trees = as.integer(num_variance_trees))
	if (heteroskedastic){
		out$variance_prior_sd = as.double(variance_prior_sd)
	}
	if (ordinal_link != "probit"){ #only then, so that models with the probit link are the objects of 2.3.0
		out$ordinal_link = ordinal_link
	}
	if (!is.null(quantile)){ #likewise only for quantile models (bart_package_quantile.R)
		out$quantile = as.double(quantile)
	}
	if (nonparametric_errors){
		out$nonparametric_errors = TRUE
		out$error_prior = error_prior
	}
	if (!is.null(X) && !inherits(X, "data.frame")){
		stop("The training data X must be a data frame.", call. = FALSE)
	}
	if (!is.null(linear_covariates)){
		absent = setdiff(linear_covariates, colnames(X))
		if (length(absent) > 0){
			stop("linear_covariates names columns that X does not have: ", paste(absent, collapse = ", "), call. = FALSE)
		}
		for (name in linear_covariates){
			if (length(which(colnames(X) == name)) > 1){
				stop("linear_covariates names \"", name, "\", but X has several columns of that name: rename them.", call. = FALSE)
			}
			if (!is.numeric(X[[name]]) || anyNA(X[[name]]) || any(!is.finite(X[[name]]))){
				stop("The linear covariate \"", name, "\" must be numeric, without missing or infinite values.", call. = FALSE)
			}
		}
		out$linear = list(names = linear_covariates)
	}
	if (!is.null(random_intercepts)){
		if (!(random_intercepts %in% colnames(X))){
			stop("random_intercepts must name a column of X.", call. = FALSE)
		}
		if (length(which(colnames(X) == random_intercepts)) > 1){
			stop("random_intercepts names \"", random_intercepts, "\", but X has several columns of that name: rename them.", call. = FALSE)
		}
		if (random_intercepts %in% linear_covariates){
			stop("The column of the random intercepts cannot be a linear covariate too.", call. = FALSE)
		}
		g = X[[random_intercepts]]
		if (anyNA(g)){
			stop("The groups of the random intercepts have missing values.", call. = FALSE)
		}
		out$group = list(name = random_intercepts, levels = levels(factor(g)))
	}
	if (!is.null(censored) || !is.null(y_upper)){
		if (!is.null(censored) && !is.null(y_upper)){
			stop("Give censored (right censoring) or y_upper (interval censoring), not both.", call. = FALSE)
		}
		if (!is.numeric(y)){
			stop("Censoring needs a numeric response.", call. = FALSE)
		}
		upper = if (!is.null(censored)) ifelse(censored, Inf, y) else y_upper
		if (length(upper) != length(y)){
			stop("censored and y_upper need one value for every row.", call. = FALSE)
		}
		if (any(upper < y)){
			stop("y_upper must not be below y.", call. = FALSE)
		}
		out$upper = as.double(upper)
	}
	if (heteroskedastic && !is.numeric(y)){
		stop("heteroskedastic needs a numeric response.", call. = FALSE)
	}
	out
}

##private: what the engine needs of prepared rows (the model matrix, with the groups as its attribute "groups", see prepare_prediction_data):
##the raw linear covariates (a column each) and the group codes (0-based; -1: a level not in the training data)
additions_design = function(additions, processed_data){
	L = matrix(0, nrow(processed_data), 0)
	if (!is.null(additions$linear)){
		L = attr(processed_data, "linear")
	}
	groups = integer(0)
	if (!is.null(additions$group)){
		groups = attr(processed_data, "groups")
		if (is.null(groups)){
			stop("The data have no column \"", additions$group$name, "\" with the groups of the random intercepts.", call. = FALSE)
		}
	}
	list(L = unname(L), groups = as.integer(groups))
}

##private: the training data as the user gave them: X, which has the predictors of the trees only, with the linear covariates and the column of
##the random intercepts. For the functions that predict at the training rows
training_data = function(bart_machine){
	if (is.null(bart_machine$X_additions)) bart_machine$X else cbind(bart_machine$X, bart_machine$X_additions)
}

##private: the group codes of the values of the column of the random intercepts
group_codes = function(additions, values){
	codes = match(as.character(values), additions$group$levels) - 1L
	codes[is.na(codes)] = -1L
	codes
}

##private: the list the engine takes (bart_build_augmented_cpp, bart::Augmentation) for the training data
additions_for_engine = function(additions, processed_data, ordinal_levels){
	design = additions_design(additions, processed_data)
	out = list()
	if (ncol(design$L) > 0){
		out$linear_x = design$L
	}
	if (length(design$groups) > 0){
		out$group = design$groups
		out$num_groups = length(additions$group$levels)
	}
	if (!is.null(additions$upper)){
		out$upper = additions$upper
	}
	if (isTRUE(additions$ordinal)){
		out$level = as.integer(ordinal_levels) - 1L
		out$num_levels = nlevels(ordinal_levels)
		if (identical(additions$ordinal_link, "cloglog")){
			out$ordinal_link = 1L
		}
	}
	if (isTRUE(additions$heteroskedastic)){
		out$variance_trees = additions$num_variance_trees
		out$variance_prior_sd = variance_prior_sd_of(additions)
	}
	if (!is.null(additions$quantile)){
		out$quantile = additions$quantile
	}
	if (isTRUE(additions$nonparametric_errors)){
		out$errors = additions$error_prior
	}
	out
}

##private: stops unless the prior of the variance forest is valid and there is such a forest
check_variance_prior_sd = function(variance_prior_sd, heteroskedastic){
	assert_flag(heteroskedastic)
	assert_number(variance_prior_sd, lower = 0.01, upper = 10) #the range of the engine (bart_augment.h)
	if (!heteroskedastic && variance_prior_sd != DEFAULT_VARIANCE_PRIOR_SD){
		stop("variance_prior_sd is the prior of the variance forest: it needs heteroskedastic = TRUE.", call. = FALSE)
	}
}
DEFAULT_VARIANCE_PRIOR_SD = 1.5

##private: the prior standard deviation of log s^2(x) of a heteroskedastic model. The objects and files of versions before 2.4.0, which had no other, do not have it,
##and neither do files of models with the default
variance_prior_sd_of = function(additions) if (is.null(additions$variance_prior_sd)) DEFAULT_VARIANCE_PRIOR_SD else additions$variance_prior_sd

##private: the engine's posterior of a model with additions at prepared rows (bart::augmented_posterior): draws (of the response, P(y = 1) or the
##latent mean), mean, noise_variance and noise_sd_mean (regression), class_probs (ordinal) and, if asked for, class_draws
additions_posterior = function(bart_machine, processed_data, class_draws = FALSE){
	design = additions_design(bart_machine$additions, processed_data)
	bart_augmented_posterior_cpp(bart_machine$fit$forest, if (isTRUE(bart_machine$additions$heteroskedastic)) bart_machine$fit$second_forest,
		bart_machine$fit$augmented, unname(processed_data), design$L, design$groups, class_draws, as.integer(bart_machine_num_cores()))
}

##private: predictions of an ordinal model: the posterior means of the class probabilities (a matrix, a column per level), or the most probable class
predict_ordinal = function(bart_machine, new_data, type){
	probs = additions_posterior(bart_machine, prepare_prediction_data(bart_machine, new_data))$class_probs
	dimnames(probs) = list(NULL, bart_machine$y_levels)
	if (type == "prob"){
		return(probs)
	}
	ordinal_labels(bart_machine, probs)
}

##private: prediction intervals of a model with additions: the engine's quantiles of the mixture over the kept samples of N(prediction, noise
##variance of the row), or with nonparametric errors of the prediction plus an error of the sample's distribution
additions_prediction_intervals = function(bart_machine, processed_data, conf_level){
	post = additions_posterior(bart_machine, processed_data)
	if (has_nonparametric_errors(bart_machine)){
		return(bart_error_intervals_cpp(bart_machine$fit$forest, bart_machine$fit$augmented, post$draws, as.double(conf_level), as.integer(bart_machine_num_cores())))
	}
	bart_mixture_intervals_cpp(post$draws, post$noise_variance, as.double(conf_level), as.integer(bart_machine_num_cores()))
}

##private: functions that refit the model or read its trees alone do not know the additions, some of them (ordinal_ok) but those of ordinal models
stop_if_sampler_additions = function(bart_machine, what, ordinal_ok = FALSE){
	if (ordinal_ok && identical(bart_machine$pred_type, "ordinal")){
		return(invisible(bart_machine))
	}
	stop_if_quantile(bart_machine, what)
	if (!is.null(bart_machine$additions)){
		way_out = if (isTRUE(bart_machine$additions$heteroskedastic)) " Use a model of the same data without heteroskedastic = TRUE for it."
		if (ordinal_ok){
			stop(what, " does not support models with linear_covariates, random_intercepts, censoring, heteroskedastic = TRUE or nonparametric_errors = TRUE, unless the response is ordinal.", way_out, call. = FALSE)
		}
		stop(what, " does not support models with linear_covariates, random_intercepts, censoring, ordinal responses, heteroskedastic = TRUE or nonparametric_errors = TRUE.", way_out, call. = FALSE)
	}
}

#' Posterior Draws of the Linear Part and the Random Intercepts
#'
#' @description
#' For a model built with \code{linear_covariates} or \code{random_intercepts} (see \code{\link{build_bart_machine}}), the posterior draws
#' of the coefficients of the linear part, of the random intercepts and of their variance, on the scale of the response (for classification,
#' on the probit scale). The draws belong to the same kept samples as the trees, in the same order.
#' @param bart_machine An object of class ``bartMachine''.
#'
#' @return A list with \code{beta}, a matrix with a row per kept sample and a column per linear covariate (the change of the response per unit
#'   of the covariate); \code{random_intercepts}, a matrix with a column per group; and \code{tau_sq}, the draws of the variance of the random
#'   intercepts. Components that the model does not have are \code{NULL}.
#'
#' @seealso \code{\link{build_bart_machine}}
#'
#' @examples
#' \dontrun{
#' set.seed(1)
#' n = 200
#' X = data.frame(x1 = runif(n), x2 = runif(n), g = factor(sample(letters[1:5], n, TRUE)))
#' y = 3 * X$x1 + sin(4 * X$x2) + c(a = -1, b = 0, c = 1, d = 0.5, e = -0.5)[as.character(X$g)] +
#'   rnorm(n, 0, 0.3)
#' bart_machine = build_bart_machine(X, y, linear_covariates = "x1", random_intercepts = "g")
#' draws = get_linear_part(bart_machine)
#' colMeans(draws$beta)
#' }
#' @export
get_linear_part = function(bart_machine){
	assert_class(bart_machine, "bartMachine")
	check_model(bart_machine)
	additions = bart_machine$additions
	if (is.null(additions$linear) && is.null(additions$group)){
		stop("This model has neither a linear part nor random intercepts.", call. = FALSE)
	}
	draws = bart_linear_part_cpp(bart_machine$fit$forest, bart_machine$fit$augmented)
	out = list(beta = NULL, random_intercepts = NULL, tau_sq = NULL)
	if (!is.null(additions$linear)){
		out$beta = draws$beta
		colnames(out$beta) = additions$linear$names
	}
	if (!is.null(additions$group)){
		out$random_intercepts = draws$random_intercepts
		colnames(out$random_intercepts) = additions$group$levels
		out$tau_sq = draws$tau_sq
	}
	out
}

#' Posterior of the Standard Deviation of the Noise of a Heteroskedastic Model
#'
#' @description
#' For a model built with \code{heteroskedastic = TRUE}, the posterior draws of \eqn{s(x)}, the standard deviation of the noise at each row of
#' \code{new_data}, on the scale of the response.
#'
#' These are the estimates of the noise of such a model; the \eqn{\sigma^2} of \code{\link{get_sigsqs}} is a constant without a
#' meaning of its own. \code{\link{summary.bartMachine}} gives the range of \code{sd_hat} over the training rows.
#' @param bart_machine An object of class ``bartMachine''.
#' @param new_data A data frame of rows with the columns of the training data.
#'
#' @return A list with \code{sd_hat}, the posterior means of \eqn{s(x)}, and \code{sd_posterior_samples}, a matrix with a row per row of
#'   \code{new_data} and a column per kept sample.
#'
#' @seealso \code{\link{build_bart_machine}}, \code{\link{calc_prediction_intervals}}
#'
#' @examples
#' \dontrun{
#' set.seed(1)
#' n = 500
#' X = data.frame(x1 = runif(n), x2 = runif(n))
#' y = 4 * X$x1 + rnorm(n, 0, 0.1 + X$x2)
#' bart_machine = build_bart_machine(X, y, heteroskedastic = TRUE)
#' s = bart_machine_get_sd_posterior(bart_machine, data.frame(x1 = 0.5, x2 = c(0, 0.5, 1)))
#' s$sd_hat
#' }
#' @export
bart_machine_get_sd_posterior = function(bart_machine, new_data){
	assert_class(bart_machine, "bartMachine")
	assert_data_frame(new_data)
	check_model(bart_machine)
	if (!isTRUE(bart_machine$additions$heteroskedastic)){
		stop("This model was not built with heteroskedastic = TRUE.", call. = FALSE)
	}
	on.exit(forget_large_prediction_data())
	post = additions_posterior(bart_machine, prepare_prediction_data(bart_machine, new_data))
	list(sd_hat = post$noise_sd_mean, sd_posterior_samples = sqrt(post$noise_variance))
}

#' Posterior Draws of the Cutpoints of an Ordinal Model
#'
#' @description
#' For a model of an ordered factor with \eqn{K \ge 3} levels (a cumulative probit model, see \code{\link{build_bart_machine}}), the posterior
#' draws of the cutpoints \eqn{c_1 = 0 < c_2 < \dots < c_{K-1}} on the latent scale: level \eqn{k} is observed when
#' \eqn{c_{k-1} < f(x) + \epsilon \le c_k}, \eqn{\epsilon \sim N(0, 1)}.
#' @param bart_machine An object of class ``bartMachine''.
#'
#' @return A matrix with a row per kept sample and a column per cutpoint.
#'
#' @references
#' JH Albert and S Chib. Bayesian Analysis of Binary and Polychotomous Response Data. Journal of the American Statistical Association,
#' 88(422): 669--679, 1993. \doi{10.1080/01621459.1993.10476321}
#'
#' MK Cowles. Accelerating Monte Carlo Markov Chain Convergence for Cumulative-Link Generalized Linear Models. Statistics and Computing,
#' 6(2): 101--111, 1996. \doi{10.1007/BF00162520}
#'
#' @seealso \code{\link{build_bart_machine}}
#'
#' @examples
#' \dontrun{
#' set.seed(1)
#' n = 500
#' X = data.frame(x1 = runif(n), x2 = runif(n))
#' latent = 3 * X$x1 + X$x2 + rnorm(n)
#' y = cut(latent, c(-Inf, 1, 2, 3, Inf), labels = c("low", "mid", "high", "top"),
#'   ordered_result = TRUE)
#' bart_machine = build_bart_machine(X, y)
#' cutpoints = get_cutpoints(bart_machine)
#' colMeans(cutpoints)
#' head(predict(bart_machine, X))
#' }
#' @export
get_cutpoints = function(bart_machine){
	assert_class(bart_machine, "bartMachine")
	check_model(bart_machine)
	if (bart_machine$pred_type != "ordinal"){
		stop("This model is not an ordinal model.", call. = FALSE)
	}
	cuts = bart_cutpoints_cpp(bart_machine$fit$forest, bart_machine$fit$augmented)
	colnames(cuts) = paste0("c_", seq_len(ncol(cuts)))
	cuts
}

##private: whether the errors of a model are a Dirichlet-process mixture (src/bart_dpm.h)
has_nonparametric_errors = function(bart_machine){
	isTRUE(bart_machine$additions$nonparametric_errors)
}

##the parts of error_prior and the defaults of the engine (bart::ErrorPrior)
ERROR_PRIOR_NAMES = c("nu", "q", "mean_scale", "max_clusters", "power", "concentration")

##private: the arguments nonparametric_errors and error_prior checked, with what they are combined with: error_prior as the engine takes it
check_error_prior = function(nonparametric_errors, error_prior, y, random_intercepts, censoring, heteroskedastic, response_transform, quantile = NULL){
	assert_flag(nonparametric_errors)
	assert_list(error_prior, null.ok = TRUE)
	if (!nonparametric_errors){
		if (length(error_prior) > 0){
			stop("error_prior is only used with nonparametric_errors = TRUE.", call. = FALSE)
		}
		return(NULL)
	}
	if (!is.numeric(y)){
		stop("nonparametric_errors needs a numeric response.", call. = FALSE)
	}
	refused = c(if (heteroskedastic) "heteroskedastic = TRUE (the mixture and s(x) would both give the scale of the errors)",
		if (!is.null(random_intercepts)) "random_intercepts", if (censoring) "censored or y_upper", if (!is.null(quantile)) "quantile (its errors are asymmetric Laplace)",
		if (response_transform != "none") paste0("response_transform = \"", response_transform, "\" (the errors have t-like tails, so E(y | x) would be infinite)"))
	if (length(refused) > 0){
		stop("nonparametric_errors = TRUE does not go with ", paste(refused, collapse = ", nor with "), ".", call. = FALSE)
	}
	unknown = if (length(error_prior) > 0 && is.null(names(error_prior))) "(a part without a name)" else setdiff(names(error_prior), ERROR_PRIOR_NAMES)
	if (length(unknown) > 0 || anyDuplicated(names(error_prior)) > 0){
		stop("error_prior is a list with some of the parts ", paste(ERROR_PRIOR_NAMES, collapse = ", "), ", each once",
			if (length(unknown) > 0) paste0("; it has ", paste(unknown, collapse = ", ")), ".", call. = FALSE)
	}
	assert_number(error_prior$nu, finite = TRUE, null.ok = TRUE, .var.name = "error_prior$nu")
	if (!is.null(error_prior$nu) && error_prior$nu <= 2){
		stop("error_prior$nu must be above 2, as the errors have no variance otherwise.", call. = FALSE)
	}
	assert_number(error_prior$q, lower = .Machine$double.eps, upper = 1 - .Machine$double.eps, null.ok = TRUE, .var.name = "error_prior$q")
	assert_number(error_prior$mean_scale, lower = .Machine$double.eps, finite = TRUE, null.ok = TRUE, .var.name = "error_prior$mean_scale")
	assert_int(error_prior$max_clusters, lower = 2, null.ok = TRUE, .var.name = "error_prior$max_clusters")
	assert_number(error_prior$power, lower = 0, finite = TRUE, null.ok = TRUE, .var.name = "error_prior$power")
	assert_number(error_prior$concentration, lower = .Machine$double.eps, finite = TRUE, null.ok = TRUE, .var.name = "error_prior$concentration")
	out = lapply(as.list(error_prior), as.double)
	names(out)[names(out) == "max_clusters"] = "most_clusters" #the engine's name
	out
}

#' Posterior of the Distribution of the Errors of a Model with Nonparametric Errors
#'
#' @description
#' For a model built with \code{nonparametric_errors = TRUE} (see \code{\link{build_bart_machine}}), the estimated density of the errors
#' \eqn{y - E(y | x)} with its pointwise credible intervals, on the scale of the response, and the number of clusters of the Dirichlet-process
#' mixture in every kept sample.
#'
#' In a kept sample the density is that of the error of a new record: the normal densities of the clusters, weighted by their sizes
#' \eqn{c_j / (n + \alpha)}, and the t density of a new cluster with the weight \eqn{\alpha / (n + \alpha)}, shifted so that the mean of the errors is 0
#' (their mean is part of \eqn{E(y | x)}, which is what \code{predict} gives). Nothing is truncated or simulated.
#' @param bart_machine An object of class ``bartMachine'' built with \code{nonparametric_errors = TRUE}.
#' @param grid The errors at which the density is wanted. \code{NULL} (the default) takes 201 equally spaced points between the 0.001 and the 0.999
#'   quantile of the predictive distribution of an error.
#' @param conf_level The level of the credible intervals of the density.
#'
#' @return A list with \code{grid}; \code{density}, the posterior mean of the density at the grid, which is the predictive density of an error;
#'   \code{intervals}, a matrix with the ends \code{ci_lower_bd} and \code{ci_upper_bd} of its credible intervals, a row per point;
#'   \code{density_posterior_samples}, a matrix with a row per point and a column per kept sample; \code{num_clusters}, the number of clusters of the
#'   training records in every kept sample; and \code{concentration}, the draws of \eqn{\alpha}.
#'
#' @references
#' E George, P Laud, B Logan, R McCulloch, and R Sparapani. Fully Nonparametric Bayesian Additive Regression Trees. Topics in Identification,
#' Limited Dependent Variables, Partial Observability, Experimentation, and Flexible Modeling: Part B (Advances in Econometrics, 40B), 89--110,
#' 2019. \doi{10.1108/S0731-90532019000040B006}
#'
#' @seealso \code{\link{build_bart_machine}}, \code{\link{calc_prediction_intervals}}, \code{\link{get_sigsqs}}
#'
#' @examples
#' \dontrun{
#' set.seed(1)
#' n = 500
#' X = data.frame(x1 = runif(n), x2 = runif(n))
#' y = 4 * X$x1 + rexp(n) #skewed errors
#' bart_machine = build_bart_machine(X, y, nonparametric_errors = TRUE)
#' errors = get_error_density(bart_machine)
#' plot(errors$grid, errors$density, type = "l")
#' lines(errors$grid, dexp(errors$grid + 1), lty = 2) #the truth: its mean is 1
#' table(errors$num_clusters)
#' }
#' @export
get_error_density = function(bart_machine, grid = NULL, conf_level = 0.95){
	assert_class(bart_machine, "bartMachine")
	check_model(bart_machine)
	assert_numeric(grid, finite = TRUE, any.missing = FALSE, min.len = 1, null.ok = TRUE)
	assert_number(conf_level, lower = .Machine$double.eps, upper = 1 - .Machine$double.eps)
	if (!has_nonparametric_errors(bart_machine)){
		stop("This model was not built with nonparametric_errors = TRUE.", call. = FALSE)
	}
	d = bart_error_density_cpp(bart_machine$fit$forest, bart_machine$fit$augmented, if (is.null(grid)) NULL else as.double(grid), as.double(conf_level),
		as.integer(bart_machine_num_cores()))
	colnames(d$intervals) = c("ci_lower_bd", "ci_upper_bd")
	list(grid = d$grid, density = d$mean, intervals = d$intervals, density_posterior_samples = d$draws, num_clusters = d$num_clusters,
		concentration = d$concentration)
}
