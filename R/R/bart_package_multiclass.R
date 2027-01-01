##Multiclass classification: a factor response with K > 2 levels.

MULTICLASS_METHODS = c("sequential", "probit_independent", "probit", "logit")

##the number of fixed normal vectors with which the full-covariance probit simulates each class probability (see src/bart_multinomial.h)
PROBIT_NUM_MC_DEFAULT = 500L

#' Multiclass Classification with BART
#'
#' @name bartMachine_multiclass
#' @description
#' When the response \code{y} of \code{\link{build_bart_machine}} (or \code{\link{bartMachine}}) is a factor with K > 2 levels,
#' a multiclass model is built. Its predictions are class probabilities: \code{predict(model, new_data)} returns an
#' \eqn{n \times K}{n x K} matrix whose columns are named by the levels and whose rows sum to one, \code{type = "class"} the most probable
#' level, and \code{\link{bart_machine_get_posterior}} also the posterior draws of the probabilities, an \eqn{n \times}{n x}
#' \code{num_samples} \eqn{\times K}{x K} array. Both are in the same form for all methods.
#'
#' @details
#' Four methods are offered (argument \code{multiclass_method}; the default is \code{"probit_independent"}, which treats all classes alike):
#' \describe{
#'   \item{\code{"sequential"}}{K - 1 binary probit BART models, as in \code{BART::mbart}. With the classes in the order
#'     \code{class_order} (by default that of \code{levels(y)}), model k is fit to the records of classes k, ..., K and gives
#'     \eqn{q_k(x) = P(y = k \mid y \ge k, x)}{q_k(x) = P(y = k | y >= k, x)}. Then
#'     \eqn{P(y = k \mid x) = q_k(x) \prod_{j < k} (1 - q_j(x))}{P(y = k | x) = q_k(x) prod_{j < k} (1 - q_j(x))} and
#'     \eqn{P(y = K \mid x) = \prod_{j < K} (1 - q_j(x))}{P(y = K | x) = prod_{j < K} (1 - q_j(x))}. The binary models have
#'     independent priors and likelihoods, so their posteriors are independent and every combination of their draws is a draw
#'     from the posterior of the class probabilities, which sum to one without renormalising. The fit depends on the order of
#'     the classes.}
#'   \item{\code{"probit_independent"}}{Multinomial probit (Kindo, Wang and Pena 2016) with independent utilities: record i has latent
#'     utilities \eqn{W_{ik} \sim N(G_k(x_i), 1)}{W_ik ~ N(G_k(x_i), 1)}, one sum of trees per class, and its class is the one with the largest
#'     utility. Every class is treated alike: there is no order and no reference class. Each forest is updated by an ordinary BART step given
#'     the utilities, which are drawn from truncated normals.}
#'   \item{\code{"probit"}}{Multinomial probit with K - 1 correlated utilities relative to \code{reference_class} (whose utility is 0),
#'     \eqn{W_i \sim N(G(x_i), \Sigma)}{W_i ~ N(G(x_i), Sigma)} with a full covariance matrix whose first diagonal element is fixed at 1.
#'     \eqn{\Sigma}{Sigma} is drawn exactly from its full conditional in the parameterisation of McCulloch, Polson and Rossi (2000), with a
#'     prior whose mean has a unit diagonal. A class probability is then a (K - 1)-dimensional integral, which is simulated with
#'     \code{model$probit_num_mc} (500) normal vectors, fixed for each posterior sample and different between samples, so the draws of the probabilities carry a simulation error
#'     (standard deviation up to 0.022) that their posterior means average away. Meant for few classes: with many, \eqn{\Sigma}{Sigma} is large and
#'     weakly identified, and the fit is slower. The posterior draws of \eqn{\Sigma}{Sigma} are in \code{model$fit$covariances}.}
#'   \item{\code{"logit"}}{Multinomial logistic regression with log-linear BART (Murray 2021):
#'     \eqn{P(y = k \mid x) = f_k(x) / \sum_l f_l(x)}{P(y = k | x) = f_k(x) / sum_l f_l(x)}, one sum of trees \eqn{\log f_k}{log f_k} per class. Every
#'     class is treated alike, and the class probabilities need no integral. Only the ratios of the \eqn{f_k} are identified by the data; the prior
#'     identifies the rest, so interpret the probabilities or the log odds \eqn{\log f_k - \log f_l}{log f_k - log f_l}, not one forest alone.
#'     Each \eqn{\log f_k(x)}{log f_k(x)} has the prior mean 0 (equal class probabilities) and the standard deviation \eqn{7 / \sqrt{2}}{7 / sqrt(2)} divided by the
#'     setting \code{k}, which at \code{k = 2} is Murray's default: the log odds of any two classes then have the standard deviation 3.5. One exponential
#'     latent variable per record makes the forests independent of each other given it, and their leaf values, whose exponentials have a
#'     gamma prior, are integrated out of every Metropolis-Hastings step. Murray's own leaf prior is the even mixture of this gamma
#'     distribution and that of its reciprocal; see the details of \code{\link{bart_machine_count}} for the difference, which is small unless there are only
#'     a few trees. \code{sample_k = TRUE}, \code{num_warm_start} and \code{dispersed_starts} are not available.}
#' }
#'
#' Which method to use: see the vignette's section on multiclass classification for the first three, and the section
#' \dQuote{What to expect from "logit"} below for \code{"logit"}.
#'
#' All settings of \code{\link{build_bart_machine}} apply to every forest (\code{num_trees} trees each), \code{sparse = TRUE} (the default) included, with
#' split probabilities of its own in every forest. The exception is \code{sample_k}: its default (\code{NULL}) draws \code{k} for binary
#' classification only, so the forests of a multiclass model keep \code{k} fixed unless \code{sample_k = TRUE} is given (drawing it was
#' studied, and checked against the exact posterior, for binary models only). The whole fit and the
#' probabilities are computed by the C++ engine (\code{src/bart_multiclass.h}), which the package's other language bindings share.
#' The forests are in \code{model$fit$forests}; \code{model$fit$forest_class} gives the class (0-based) each belongs to.
#'
#' What the other functions do with a multiclass model: \code{predict}, \code{\link{bart_machine_get_posterior}},
#' \code{\link{bart_predict_for_test_data}} (which adds the multiclass Brier score and log loss), \code{\link{calc_credible_intervals}}
#' (an n x 2 x K array: the interval of every class probability), \code{summary}, \code{print},
#' \code{\link{investigate_var_importance}} (the inclusion proportions of every forest and their average; no refits) and saving with
#' \code{saveRDS} support it. Also, all computed by the engine:
#' \itemize{
#'   \item \code{\link{bartMachineCV}} cross-validates a grid of \code{num_trees_cvs}, \code{k_cvs} and \code{alpha_cvs} by the
#'     out-of-fold class probabilities (\code{loss_function}: \code{"Brier"}, the multiclass Brier score, the default; \code{"Log"}; or
#'     \code{"misclassification"}); \code{multiclass_method}, \code{class_order} and \code{reference_class} go in \code{...}. Grid search only.
#'   \item \code{\link{cov_importance_test}} compares the model's in-sample multiclass Brier score with those of models fit with the covariates
#'     (or, with none, the classes) permuted: one test for all classes. \code{stop_alpha} is not used.
#'   \item \code{\link{pd_plot}} shows the partial dependence of every class probability, one panel per class, with credible bands; it averages
#'     over all training rows (\code{prop_data = 1}). The values are in \code{bart_avg_predictions_by_quantile} (quantiles x classes) and its bands.
#'   \item \code{\link{bart_machine_convergence_diagnostics}} gives R-hat, ESS and Geweke z of the number of leaves of every forest and of the
#'     probability of every class at the rows checked (quantities \code{"P(class | x_i)"}).
#' }
#' \code{\link{plot_y_vs_yhat}} stops, as for binary classification. Prediction intervals, variable selection by permutation,
#' \code{\link{plot_convergence_diagnostics}} and the node functions stop with a message.
#'
#' @section What to expect from "logit":
#' \code{"logit"} is an alternative to the default, not an upgrade of it. The package's calibration study (December 2026;
#' \code{calibration/study_multiclass.R} in the package's repository) compared it with \code{"probit_independent"}, both at their defaults with 200 trees per class
#' and 1000 posterior draws: in seven simulations with known class probabilities (500 training rows, 3 to 26 classes, 100 replicates) and by 10-fold
#' cross-validation on seven real data sets (at most 2000 rows). Log loss: lower is better.
#' \itemize{
#'   \item Real data: \code{"logit"} had the lower log loss on five of the seven data sets: letter recognition with 26 classes (1.013 against 1.072), glass (0.781
#'     against 0.814), vehicle (0.521 against 0.552), handwritten digits (0.192 against 0.214) and iris (0.146 against 0.160). On wine quality there was no clear
#'     difference, and on waveform it was slightly worse (0.333 against 0.329).
#'   \item Simulations: \code{"logit"} was slightly but consistently worse in six of the seven, by 0.005 to 0.009 in log loss, also in the two where
#'     the data came from a multinomial logistic model. With 26 classes there was no clear difference.
#'   \item The gain is in the probabilities, not in the predicted classes: on no real data set did the accuracy differ clearly
#'     (by less than 0.01 on each).
#'   \item Credible intervals of the class probabilities: with 26 classes the 95\% intervals of \code{"logit"} held the true probability only 90\%
#'     of the time, against 98\% for the default, so do not rely on them with many classes. With 3 to 6 classes they held it 95 to 99\%
#'     of the time (the default 97 to 99\%), and were 8 to 12\% wider.
#'   \item Time: about 10 to 15\% more than the default in the simulations, but 1.3 to 1.9 times as much on the real data. In return its chains mixed
#'     better: with 26 classes the effective sample size of a class probability was about 480 of 1000 draws, against 100.
#'   \item Other methods: \code{"probit"}, which the study fits with at most 6 classes, had a lower log loss than \code{"logit"} on glass (0.746) and vehicle (0.487), and
#'     in all the simulations it was fit to. A random forest (\pkg{ranger}) had a lower one than \code{"logit"} on five of the seven real data sets, letter recognition
#'     (0.836) included.
#' }
#' So consider \code{"logit"} when good class probabilities for new data matter most, above all with many classes, and keep the default when you need
#' credible intervals with many classes, or speed. These are averages over a few data sets, and the folds of one data set share training rows, so small differences mean
#' little: on your own data, compare the methods by their out-of-sample log loss (\code{\link{bart_predict_for_test_data}}).
#'
#' @references
#' Kindo, B. P., Wang, H. and Pena, E. A. (2016). Multinomial probit Bayesian additive regression trees. Stat 5, 119--131.
#' \doi{10.1002/sta4.110}
#'
#' Murray, J. S. (2021). Log-linear Bayesian additive regression trees for multinomial logistic and count regression models. Journal of the
#' American Statistical Association 116, 756--769. \doi{10.1080/01621459.2020.1813587}
#'
#' McCulloch, R. E., Polson, N. G. and Rossi, P. E. (2000). A Bayesian analysis of the multinomial probit model with fully identified
#' parameters. Journal of Econometrics 99, 173--193. \doi{10.1016/S0304-4076(00)00034-8}
#'
#' Xu, Y., Hogan, J., Daniels, M., Kantor, R. and Mwangi, A. (2025). Augmentation samplers for multinomial probit Bayesian additive
#' regression trees. Journal of Computational and Graphical Statistics 34, 498--508. \doi{10.1080/10618600.2024.2388605}
#'
#' @examples
#' \dontrun{
#' model = bartMachine(iris[, 1 : 4], iris$Species, seed = 1, num_chains = 1)
#' head(predict(model, iris[, 1 : 4]))
#' model_probit = bartMachine(iris[, 1 : 4], iris$Species, multiclass_method = "probit_independent",
#'   seed = 1, num_chains = 1)
#' table(predict(model_probit, iris[, 1 : 4], type = "class"), iris$Species)
#' }
NULL

##private: the arguments of build_bart_machine that every forest of a multiclass model uses
multiclass_passed_arguments = function(){
	setdiff(names(formals(build_bart_machine)), c("X", "y", "Xy", "...", "multiclass_method", "class_order", "reference_class"))
}

##private: builds a multiclass model; args are the other arguments of build_bart_machine. The preprocessing and the settings are those of a
##binary classification model; the fit is one call of the engine (src/bart_multiclass.h)
build_bart_machine_multiclass = function(X, y, method, class_order, reference_class, args){
	t0 = Sys.time()
	if (!inherits(X, "data.frame")){
		stop("The training data X must be a data frame.", call. = FALSE)
	}
	if (anyNA(y)){
		stop("y has missing values: drop those rows (e.g. with complete.cases()) before fitting.", call. = FALSE)
	}
	if (length(y) != nrow(X)){
		stop("y has ", length(y), " values but X has ", nrow(X), " rows: give one response per row.", call. = FALSE)
	}
	y_levels = levels(y)
	K = length(y_levels)
	counts = table(factor(y, levels = y_levels))
	if (any(counts == 0)){
		stop("The response has levels without records (", paste(y_levels[counts == 0], collapse = ", "), "): remove them with droplevels().", call. = FALSE)
	}
	if (!is.null(class_order) && method != "sequential"){
		stop("class_order is only used by multiclass_method = \"sequential\".", call. = FALSE)
	}
	if (!is.null(reference_class) && method != "probit"){
		stop("reference_class is only used by multiclass_method = \"probit\".", call. = FALSE)
	}
	if (!is.null(args$linear_covariates) || !is.null(args$random_intercepts) || !is.null(args$censored) || !is.null(args$y_upper) || isTRUE(args$heteroskedastic)){
		stop("Multiclass models do not support linear_covariates, random_intercepts, censoring or heteroskedastic = TRUE.", call. = FALSE)
	}
	if (!is.null(args$quantile)){
		stop("quantile is for regression: y must be numeric.", call. = FALSE)
	}
	if (isTRUE(args$print_tree_illustrations)){
		stop("print_tree_illustrations is not available for multiclass models.", call. = FALSE)
	}
	if (method == "logit"){
		stop_log_linear_settings(args, "multiclass_method = \"logit\"")
	}
	class_order = if (method == "sequential") multiclass_class_order(y_levels, class_order) else NULL
	reference_class = if (method == "probit") multiclass_reference_class(y_levels, reference_class) else NULL
	verbose = args$verbose
	if (verbose){
		cat("bartMachine building a multiclass model of ", K, " classes with method \"", method, "\"...\n", sep = "")
	}
	args_template = args
	args_template$verbose = FALSE
	args_template$wait = TRUE #nothing is sampled for the template
	if (is.null(args_template$sample_k)){ #the default draws k for binary classification only (the engine's multiclass_options)
		args_template$sample_k = FALSE
	}
	model = do.call(build_bart_machine_without_gibbs_sampling,
		c(list(X = X, y = factor(ifelse(y == y_levels[1], 1, 0), levels = c(1, 0))), args_template))
	inputs = list(x = training_predictors(model), y = as.integer(y) - 1L, settings = model$engine_settings, num_classes = K, method = method,
		class_order = if (is.null(class_order)) integer(0) else match(class_order, y_levels) - 1L,
		reference_class = if (is.null(reference_class)) -1L else match(reference_class, y_levels) - 1L)
	fit = if (planning_build()) list(id = inputs, num_samples = inputs$settings$num_samples) else
		do.call(bart_multiclass_build_cpp, c(inputs, list(prior = list(), num_cores = as.integer(bart_machine_num_cores()), verbose = verbose, background = isFALSE(args$wait))))
	#the rest needs the draws. built: the chains and draws of a model that was stopped early
	complete = function(fit, built = NULL){
		if (!is.null(built)){
			model$num_chains = model$engine_settings$num_chains = built$num_chains
			model$num_iterations_after_burn_in = model$engine_settings$num_samples = built$num_samples
			model$num_gibbs = model$num_burn_in + built$num_samples
		}
		fit$id = bart_fresh_id_cpp()
		if (!is.null(fit$covariances)){
			utility_classes = y_levels[fit$forest_class + 1L]
			dimnames(fit$covariances) = list(utility_classes, utility_classes, NULL)
		}
		model$fit = fit
		model$y = y
		model$y_levels = y_levels
		model$pred_type = "multiclass"
		model$multiclass_method = method
		model$class_order = class_order
		model$reference_class = reference_class
		model$probit_num_mc = PROBIT_NUM_MC_DEFAULT
		model$run_in_sample = args$run_in_sample
		model$confusion_matrix = NULL
		model$misclassification_error = NULL
		if (args$run_in_sample){
			p_hat_train = multiclass_posterior(model, X, with_draws = FALSE)$y_hat
			model$p_hat_train = p_hat_train
			model$y_hat_train = multiclass_labels(model, p_hat_train)
			errors = multiclass_errors(model, y, p_hat_train)
			model$confusion_matrix = errors$confusion_matrix
			model$misclassification_error = errors$misclassification_error
		}
		model
	}
	if (isFALSE(args$wait)){
		sizes = if (method == "sequential") rev(cumsum(rev(as.numeric(counts[class_order]))))[-K] #same bits: a sum of counts, exact. The records of each binary model
		return(new_background_fit(fit, function(fit, built, seconds){
			model = complete(fit, built)
			model$time_to_build = seconds
			model
		}, models = if (method == "sequential") paste(class_order[-K], "vs later"), work = if (is.null(sizes)) 1 else sizes))
	}
	model = complete(fit)
	model$time_to_build = Sys.time() - t0
	model
}

##private: the order of the classes of the sequential method
multiclass_class_order = function(y_levels, class_order){
	if (is.null(class_order)){
		return(y_levels)
	}
	class_order = as.character(class_order)
	if (anyDuplicated(class_order) || !all(class_order %in% y_levels) || length(class_order) < length(y_levels) - 1){
		stop("class_order must name every level of y once (or all but the last one).", call. = FALSE)
	}
	c(class_order, setdiff(y_levels, class_order))
}

##private: the reference class of the full probit
multiclass_reference_class = function(y_levels, reference_class){
	if (is.null(reference_class)){
		return(y_levels[length(y_levels)])
	}
	reference_class = as.character(reference_class)
	if (length(reference_class) != 1 || !(reference_class %in% y_levels)){
		stop("reference_class must be one level of y.", call. = FALSE)
	}
	reference_class
}

##private: the posterior means (y_hat, n x K) of the class probabilities at new_data and, if asked for, their draws (n x num_samples x K)
multiclass_posterior = function(bart_machine, new_data, with_draws = TRUE){
	y_levels = bart_machine$y_levels
	processed = prepare_prediction_data(bart_machine, new_data)
	num_mc = if (is.null(bart_machine$probit_num_mc)) PROBIT_NUM_MC_DEFAULT else bart_machine$probit_num_mc
	probs = bart_multiclass_probabilities_cpp(bart_machine$fit, processed, as.integer(num_mc), as.integer(bart_machine_num_cores()), with_draws)
	colnames(probs$mean) = y_levels
	if (!is.null(probs$draws)){
		dimnames(probs$draws) = list(NULL, NULL, y_levels)
	}
	list(y_hat = probs$mean, X = processed, y_hat_posterior_samples = probs$draws)
}

##private: the most probable class of every row
multiclass_labels = function(bart_machine, probabilities){
	factor(bart_machine$y_levels[max.col(probabilities, ties.method = "first")], levels = bart_machine$y_levels)
}

##private: the confusion matrix (actual in rows, predicted in columns, the error rates in the margins), the share misclassified, the
##multiclass Brier score and the log loss of probabilities (n x K) for the classes y
multiclass_errors = function(bart_machine, y, probabilities){
	y_levels = bart_machine$y_levels
	K = length(y_levels)
	e = bart_multiclass_errors_cpp(match(as.character(y), y_levels) - 1L, unname(probabilities))
	counts = e$counts
	m = matrix(0, K + 1, K + 1, dimnames = list(c(paste("actual", y_levels), "use errors"), c(paste("predicted", y_levels), "model errors")))
	m[1 : K, 1 : K] = counts
	correct = diag(counts)
	m[K + 1, 1 : K] = round(1 - correct / pmax(colSums(counts), 1), 3) #same bits: sums of integer counts, exact
	m[1 : K, K + 1] = round(1 - correct / pmax(rowSums(counts), 1), 3) #same bits: sums of integer counts, exact
	m[K + 1, K + 1] = round(e$misclassified, 3)
	list(confusion_matrix = as.data.frame(m), misclassification_error = m[K + 1, K + 1], brier_score = e$brier_score, log_loss = e$log_loss)
}

##private: the multiclass versions of the user functions

predict_multiclass = function(object, new_data, type){
	probabilities = multiclass_posterior(object, new_data, with_draws = FALSE)$y_hat
	if (type == "prob") probabilities else multiclass_labels(object, probabilities)
}

predict_for_test_data_multiclass = function(bart_machine, new_data, new_y){
	if (!is.factor(new_y)){
		stop("new_y must be a factor.")
	}
	if (!all(levels(droplevels(new_y)) %in% bart_machine$y_levels)){
		stop("new_y has levels the model was not trained on: ", paste(setdiff(levels(droplevels(new_y)), bart_machine$y_levels), collapse = ", "), ". Drop those rows.", call. = FALSE)
	}
	p_hat = predict_multiclass(bart_machine, new_data, "prob")
	errors = multiclass_errors(bart_machine, new_y, p_hat)
	c(list(y_hat = multiclass_labels(bart_machine, p_hat), p_hat = p_hat), errors)
}

##the central credible intervals of every class probability: an n x 2 x K array
credible_intervals_multiclass = function(bart_machine, new_data, conf_level){
	draws = multiclass_posterior(bart_machine, new_data, with_draws = TRUE)$y_hat_posterior_samples
	intervals = bart_multiclass_intervals_cpp(draws, as.double(conf_level), as.integer(bart_machine_num_cores()))
	dimnames(intervals) = list(NULL, c("ci_lower", "ci_upper"), bart_machine$y_levels)
	intervals
}

##the inclusion proportions of every forest of the model (a binary model or a utility, by class) and their average
var_importance_multiclass = function(bart_machine, type, plot, num_var_plot, bottom_margin, verbose){
	features = bart_machine$training_data_features_with_missing_features
	y_levels = bart_machine$y_levels
	props = lapply(bart_machine$fit$forests, function(f){
		v = bart_inclusion_shares_cpp(f, type == "trees")
		names(v) = features
		v
	})
	names(props) = if (bart_machine$multiclass_method == "sequential") paste(y_levels[bart_machine$fit$forest_class + 1L], "vs later") else
		y_levels[bart_machine$fit$forest_class + 1L]
	features = unique(unlist(lapply(props, names)))
	#a forest per row: built explicitly, since vapply returns a vector, not a matrix, when the model has one predictor
	by_forest = matrix(vapply(props, function(v){
		out = setNames(rep(0, length(features)), features)
		out[names(v)] = v
		out
	}, numeric(length(features))), nrow = length(props), ncol = length(features), byrow = TRUE, dimnames = list(names(props), features))
	#the mean over the forests, summed in forest order in the engine (colMeans sums in long double, whose bits differ between platforms)
	avg_var_props = sort(setNames(bart_summarize_rows_cpp(t(by_forest), 0.95, as.integer(bart_machine_num_cores()))$mean, features), decreasing = TRUE)
	if (num_var_plot == Inf){
		num_var_plot = length(avg_var_props)
	}
	avg_var_props = avg_var_props[seq_len(min(num_var_plot, length(avg_var_props)))]
	plot_obj = NULL
	if (plot){
		plot_df = data.frame(variable = factor(names(avg_var_props), levels = names(avg_var_props)), value = as.numeric(avg_var_props))
		plot_obj = ggplot2::ggplot(plot_df, ggplot2::aes(x = variable, y = value)) +
			ggplot2::geom_col(fill = "gray") +
			ggplot2::labs(y = "Inclusion Proportion (average over the forests)", x = NULL) +
			ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, vjust = 0.5, hjust = 1),
				plot.margin = ggplot2::margin(t = 5.5, r = 5.5, b = bottom_margin, l = 5.5))
		if (verbose){
			print(plot_obj)
		}
	}
	invisible(list(avg_var_props = avg_var_props, sd_var_props = NULL, by_forest = by_forest[, names(avg_var_props), drop = FALSE], plot = plot_obj))
}

summary_multiclass = function(object, verbose, held_out = NULL){
	if (verbose){
		cat(paste("bartMachine v", packageVersion("bartMachine"), " for multiclass classification (", length(object$y_levels), " classes, method \"",
			object$multiclass_method, "\")\n\n", sep = ""))
		if (object$multiclass_method == "sequential"){
			cat("class order:", paste(object$class_order, collapse = ", "), "\n")
		}
		if (identical(object$multiclass_method, "probit")){
			cat("reference class:", object$reference_class, "\n")
			cat("posterior mean of the covariance of the utilities:\n")
			print(round(apply(object$fit$covariances, 1 : 2, mean), 3))
		}
		cat("training data size: n =", object$n, "\n")
		cat("built in", round(as.numeric(object$time_to_build, units = "secs"), 2), "secs with", object$num_trees, "trees per forest,",
			object$num_burn_in, "burn-in and", object$num_iterations_after_burn_in, "post. samples\n\n")
		if (!is.null(object$confusion_matrix)){
			cat("confusion matrix:\n\n")
			print(object$confusion_matrix)
		}
		cat(held_out_text(object, held_out))
	}
	invisible(c(list(version = as.character(packageVersion("bartMachine")), pred_type = "multiclass", classes = object$y_levels,
		multiclass_method = object$multiclass_method, n = object$n, num_trees = object$num_trees, num_burn_in = object$num_burn_in,
		num_samples = object$num_iterations_after_burn_in,
		time_to_build = if (is.null(object$time_to_build)) NA_real_ else as.numeric(object$time_to_build, units = "secs"),
		confusion_matrix = object$confusion_matrix), held_out))
}

##private: stops a function that has no multiclass version
stop_multiclass = function(call){
	what = if (is.null(call)) "This function" else paste0(deparse(call[[1]]), "()")
	stop(what, " is not available for multiclass models (see ?bartMachine_multiclass).", call. = FALSE)
}

##private: what the engine's multiclass entry points take about a fitted model's method and classes
multiclass_engine_args = function(bart_machine){
	y_levels = bart_machine$y_levels
	list(num_classes = length(y_levels), method = bart_machine$multiclass_method,
		class_order = if (is.null(bart_machine$class_order)) integer(0) else match(bart_machine$class_order, y_levels) - 1L,
		reference = if (is.null(bart_machine$reference_class)) -1L else match(bart_machine$reference_class, y_levels) - 1L,
		num_mc = as.integer(if (is.null(bart_machine$probit_num_mc)) PROBIT_NUM_MC_DEFAULT else bart_machine$probit_num_mc))
}

MULTICLASS_LOSSES = c(Brier = 0L, Log = 1L, misclassification = 2L)

##the permutation test of covariate importance for a multiclass model: the in-sample multiclass Brier score of the model against those of
##models fit with the covariates (or the classes) permuted, all in the engine (multiclass_permuted_losses)
cov_importance_test_multiclass = function(bart_machine, covariates, num_permutations, plot, verbose){
	need_training_data(bart_machine, "cov_importance_test()")
	all_covariates = bart_machine$training_data_features_with_missing_features
	title = if (is.null(covariates)) "bartMachine omnibus test for covariate importance (multiclass)\n" else
		paste("bartMachine test for importance of covariate(s):", paste(if (is.numeric(covariates)) all_covariates[covariates] else covariates, collapse = ", "), "(multiclass)\n")
	if (verbose){
		cat(title)
	}
	p_hat = if (!is.null(bart_machine$p_hat_train)) bart_machine$p_hat_train else multiclass_posterior(bart_machine, bart_machine$X, with_draws = FALSE)$y_hat
	observed = multiclass_errors(bart_machine, bart_machine$y, p_hat)$brier_score
	a = multiclass_engine_args(bart_machine)
	columns = as.integer(unlist(lapply(covariates, columns_of_covariate, bart_machine = bart_machine))) - 1L
	null_samples = bart_multiclass_permuted_losses_cpp(training_predictors(bart_machine), as.integer(bart_machine$y) - 1L, bart_machine$engine_settings,
		a$num_classes, a$method, a$class_order, a$reference, columns, as.integer(num_permutations), MULTICLASS_LOSSES[["Brier"]], a$num_mc,
		as.integer(bart_machine_num_cores()), verbose)
	pval = (sum(null_samples <= observed) + 1) / (length(null_samples) + 1) #same bits: a count of comparisons
	plot_obj = NULL
	if (plot){
		plot_obj = ggplot2::ggplot(data.frame(error = null_samples), ggplot2::aes(x = error)) +
			ggplot2::geom_histogram(bins = min(50, max(10, round(length(null_samples) / 4))), fill = "gray70", color = "white", linewidth = 0.2) +
			ggplot2::geom_vline(xintercept = observed, color = "blue", linewidth = 1) +
			ggplot2::labs(title = paste(title, "Null Samples of Multiclass Brier Scores"), x = paste("permutation samples\n pval =", round(pval, 3)), y = "count") +
			ggplot2::theme_minimal()
		if (verbose){
			print(plot_obj)
		}
	}
	if (verbose){
		cat("p_val = ", pval, "\n")
	}
	result = list(permutation_samples_of_error = null_samples, observed_error_estimate = observed, pval = pval, statistic = "multiclass Brier score (in-sample)")
	if (!is.null(plot_obj)){
		attr(result, "plot") = plot_obj
	}
	invisible(result)
}

##partial dependence of a multiclass model: for every class, the class probability averaged over the training rows with the predictor set to
##each quantile, with credible bands; one panel per class
pd_plot_multiclass = function(bart_machine, j, levs, lower_ci, upper_ci, prop_data, verbose){
	need_training_data(bart_machine, "pd_plot()")
	if (prop_data < 1){
		stop("prop_data must be 1 for a multiclass model: its partial dependence averages over all training rows.", call. = FALSE)
	}
	features = bart_machine$training_data_features_with_missing_features
	column = if (is.character(j)) match(j, features) else as.integer(j)
	if (is.na(column) || column < 1 || column > bart_machine$p){
		stop("j must be the number or the name of a column of the model matrix (see \"<bart_model>$training_data_features\").", call. = FALSE)
	}
	x = training_predictors(bart_machine)
	x_j_quants = unique(quantile(x[, column], levs, na.rm = TRUE))
	if (length(x_j_quants) <= 1){
		warning("There must be more than one unique value among the quantiles selected. PD plot not generated.")
		return()
	}
	a = multiclass_engine_args(bart_machine)
	pd = bart_multiclass_partial_dependence_cpp(bart_machine$fit, x, as.integer(column - 1L), as.numeric(x_j_quants), a$num_mc,
		as.integer(bart_machine_num_cores()))
	class_partial_dependence(pd, x_j_quants, bart_machine$y_levels, features[column], lower_ci, upper_ci, verbose)
}

##private: the plot and the result of pd_plot() from pd, the average class probabilities: values of the predictor x draws x classes
class_partial_dependence = function(pd, x_j_quants, y_levels, var_name, lower_ci, upper_ci, verbose){
	avg = apply(pd, c(1, 3), engine_mean) #the same bits on every platform
	lower = apply(pd, c(1, 3), quantile, lower_ci, names = FALSE)
	upper = apply(pd, c(1, 3), quantile, upper_ci, names = FALSE)
	dimnames(avg) = dimnames(lower) = dimnames(upper) = list(NULL, y_levels)
	pd_df = data.frame(quantile = rep(x_j_quants, length(y_levels)), class = factor(rep(y_levels, each = length(x_j_quants)), levels = y_levels),
		avg = as.vector(avg), lower = as.vector(lower), upper = as.vector(upper))
	plot_obj = ggplot2::ggplot(pd_df, ggplot2::aes(x = quantile, y = avg)) +
		ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper), fill = "gray87") +
		ggplot2::geom_line() + ggplot2::geom_point() +
		ggplot2::facet_wrap(~ class) +
		ggplot2::labs(x = paste(var_name, "plotted at specified quantiles"), y = "Partial Effect (class probability)") +
		ggplot2::theme_minimal()
	if (verbose){
		print(plot_obj)
	}
	invisible(list(x_j_quants = x_j_quants, bart_avg_predictions_by_quantile = avg, bart_avg_predictions_lower = lower,
		bart_avg_predictions_upper = upper, bart_avg_predictions_by_quantile_by_gibbs = pd, plot = plot_obj))
}

##the convergence diagnostics of a multiclass model: the number of leaves of every forest, and the probability of every class at the rows
##checked; R-hat, ESS and Geweke z by the engine (bart_convergence_cpp), as for the other models
convergence_quantities_multiclass = function(bart_machine, rows){
	y_levels = bart_machine$y_levels
	forest_labels = if (bart_machine$multiclass_method == "sequential") paste0(y_levels[bart_machine$fit$forest_class + 1L], " vs later") else
		y_levels[bart_machine$fit$forest_class + 1L]
	leaves = lapply(bart_machine$fit$num_leaves, function(record) after_burn_in_by_chain(bart_machine, record))
	names(leaves) = paste0("num_leaves[", forest_labels, "]")
	f_layout = kept_draws_chain_layout(bart_machine)
	probs = list()
	if (length(rows) > 0){
		draws = multiclass_posterior(bart_machine, bart_machine$X[rows, , drop = FALSE], with_draws = TRUE)$y_hat_posterior_samples
		for (k in seq_along(y_levels)){
			for (i in seq_along(rows)){
				probs[[paste0("P(", y_levels[k], " | x_", rows[i], ")")]] = kept_draws_to_chains(draws[i, , k], f_layout)
			}
		}
	}
	list(leaves = leaves, probs = probs, prob_rows = rep(rows, length(y_levels)), prob_classes = rep(y_levels, each = length(rows)), f_layout = f_layout)
}

##bartMachineCV for a multiclass response: a grid of num_trees, k and alpha, each cross-validated in the engine (multiclass_cross_validate,
##the out-of-fold class probabilities scored by loss_function: the multiclass Brier score, the log loss or the misclassification error),
##then the model of the best setting built on all the data
build_bart_machine_cv_multiclass = function(X, y, dots, num_trees_cvs, k_cvs, nu_q_cvs, k_folds, folds_vec, verbose, loss_function,
		num_chains, dispersed_starts, thin, alpha_cvs, search, num_cuts_cvs, sample_k_cvs = NULL, sparse_cvs = NULL){
	if (!is.null(nu_q_cvs)){
		stop("For classification, \"nu_q_cvs\" must be set to NULL (the default).", call. = FALSE)
	}
	if (search != "grid"){
		stop("Multiclass models are cross-validated on a grid only (search = \"grid\").", call. = FALSE)
	}
	if (length(num_cuts_cvs) > 1 || !is.null(num_cuts_cvs[[1]])){
		stop("num_cuts_cvs is not available for multiclass models: give num_cuts instead.", call. = FALSE)
	}
	if (length(sample_k_cvs) > 1 || length(sparse_cvs) > 1){
		stop("sample_k_cvs and sparse_cvs are not available for multiclass models: give sample_k or sparse instead.", call. = FALSE)
	}
	counts = table(y)
	if (any(counts == 0)){
		stop("The response has levels without records: remove them with droplevels().", call. = FALSE)
	}
	mc_names = c("multiclass_method", "class_order", "reference_class")
	mc = dots[intersect(mc_names, names(dots))]
	build_dots = dots[setdiff(names(dots), mc_names)]
	common = c(list(num_chains = num_chains, dispersed_starts = dispersed_starts, thin = thin), build_dots)
	#the preprocessing and the settings of the engine, as build_bart_machine_multiclass makes them
	y_levels = levels(y)
	method = if (is.null(mc$multiclass_method)) "probit_independent" else mc$multiclass_method
	assert_choice(method, MULTICLASS_METHODS)
	if (method == "logit"){
		stop_log_linear_settings(common, "multiclass_method = \"logit\"")
	}
	if (is.null(common$sample_k)){ #the template is a binary model, whose default draws k; the model that is built in the end, and so those of the folds, keep it fixed
		common$sample_k = FALSE
	}
	template = do.call(build_bart_machine_without_gibbs_sampling,
		c(list(X = X, y = factor(ifelse(y == y_levels[1], 1, 0), levels = c(1, 0)), verbose = FALSE), common))
	class_order = if (method == "sequential") multiclass_class_order(y_levels, mc$class_order) else NULL
	reference_class = if (method == "probit") multiclass_reference_class(y_levels, mc$reference_class) else NULL
	if (is.null(k_cvs)){ #logit: about the prior standard deviations that Murray (2021) cross-validates over
		k_cvs = if (method == "logit") c(1, 2, 3.5) else if (isTRUE(template$engine_settings$sample_k)) 2 else c(0.5, 1, 2) #with sample_k, k is only the start of the chains
	}
	grid = expand.grid(num_trees = num_trees_cvs, k = k_cvs, alpha = alpha_cvs)
	settings = lapply(seq_len(nrow(grid)), function(g){
		s = template$engine_settings
		s$num_trees = as.integer(grid$num_trees[g])
		s$k = grid$k[g]
		s$alpha = grid$alpha[g]
		s
	})
	folds_vec = check_or_draw_folds(folds_vec, k_folds, nrow(X), dots$seed)
	if (verbose){
		cat("  bartMachine CV (multiclass, ", method, "): ", nrow(grid), " settings x ", length(unique(folds_vec)), " folds\n", sep = "")
	}
	errors = cross_validate_by_engine("bart_multiclass_cross_validate_cpp", template, unname(template$model_matrix_training_data[, seq_len(template$p), drop = FALSE]), as.integer(y) - 1L,
		settings, length(y_levels), method, if (is.null(class_order)) integer(0) else match(class_order, y_levels) - 1L,
		if (is.null(reference_class)) -1L else match(reference_class, y_levels) - 1L, as.integer(folds_vec), PROBIT_NUM_MC_DEFAULT,
		as.integer(bart_machine_num_cores()))
	loss_column = switch(loss_function, Brier = "brier_score", Log = "log_loss", misclassification = "misclassification_error")
	oos_errors = unname(errors[, loss_column])
	best = which.min(oos_errors)
	if (verbose){
		cat("  bartMachine CV win: k: ", grid$k[best], " m: ", grid$num_trees[best], if (length(alpha_cvs) > 1) paste0(" alpha: ", grid$alpha[best]), "\n", sep = "")
	}
	model = build_chosen_model(c(list(X = X, y = y, num_trees = grid$num_trees[best], k = grid$k[best], alpha = grid$alpha[best],
		verbose = verbose), common, mc))
	cv_stats = cbind(k = grid$k, num_trees = grid$num_trees, alpha = grid$alpha, errors, oos_error = oos_errors,
		`% diff with lowest` = (oos_errors - oos_errors[best]) / oos_errors[best] * 100)
	cv_stats = cv_stats[order(oos_errors), , drop = FALSE]
	rownames(cv_stats) = NULL
	model$cv_stats = cv_stats
	model$cv_loss_function = loss_function
	model$folds = folds_vec
	model
}
