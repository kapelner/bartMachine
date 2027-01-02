##give summary info about bart
#' Summarizes information about a \code{bartMachine} object.
#'
#' @description
#' Provides a quick summary of the BART model.
#'
#' @details
#' Gives the version number of the \code{bartMachine} package used to build this \code{additiveBartMachine} object and if the object
#' models either ``regression'' or ``classification.'' Gives the amount of training data and the dimension of feature space. Prints
#' the amount of time it took to build the model, how many processor cores were used to during its construction, as well as the
#' number of burn-in and posterior Gibbs samples were used.
#' 
#' If the model is for regression, it prints the estimate of \eqn{\sigma^2} before the model was constructed as well as after so
#' the user can inspect how much variance was explained.
#'
#' For a model with \code{heteroskedastic = TRUE}, whose \eqn{\sigma^2} is a constant without a meaning of its own, it prints the noise instead: the smallest, the
#' largest and the median posterior mean of \eqn{s(x)}, the standard deviation of the noise, over the training rows, in the units of \eqn{y} (with
#' \code{response_transform = "log"} those of \eqn{\log(y)}{log(y)}). The estimate beforehand, a variance, is that around which the prior of \eqn{s^2(x)} lies.
#' A model built with \code{run_in_sample = FALSE} has the noise of up to 50 evenly spaced rows only, as the line says; one loaded from a file has no training data, so the line
#' is \code{NA}. \code{\link{bart_machine_get_sd_posterior}} gives the noise at any rows. The Shapiro-Wilk test
#' asks whether all residuals together look like draws from one normal distribution; if their variance differs from row to row they do not, even if each
#' is normal, so for such a model a \eqn{p}-value of 0 is no sign of a fault.
#'
#' It also prints the largest rank-normalised split \eqn{\hat{R}}{R-hat} over the MCMC chains of \eqn{f(x)} at 50 evenly spaced training rows
#' (regression and classification), those that \code{\link{bart_machine_convergence_diagnostics}} checks by default, with a note if it is above 1.01.
#' That is common for BART at the default chain lengths and no reason by itself for a longer burn-in, which can predict better or worse (see there). Up to version
#' 2.2.0 it was the \eqn{\hat{R}}{R-hat} of \eqn{\sigma^2} or of the number of leaves. With \code{linear_covariates} or \code{random_intercepts},
#' \eqn{f(x)} includes them. It is \code{NA}, with the reason in the printed line, for a model loaded from a file, which has no training data, and
#' with fewer than 4 draws per chain.
#'
#' The sampling error of the mean prediction tells how much the posterior means still depend on the finite number of chains and draws: it is the average squared difference from the mean of infinitely many such chains, as a share of the variance of \eqn{y}, so its square root is a share of
#' the standard deviation. It is estimated from the variance between the chains' mean predictions, divided by the number of chains, on average over the same 50 rows. For classification
#' the predictions are the probabilities and \eqn{y} is 0 or 1; with \code{response_transform = "log"} both are on the logarithmic scale; for a quantile model the prediction is the
#' quantile. It falls as chains or draws are added. It is not a sign of convergence: chains with the same burn-in can all be off in the same direction, which it does not
#' see, nor does it say how precise the ends of intervals are. With few chains it is itself uncertain (4 chains leave 3 degrees of freedom per row, and the rows are
#' correlated). It is \code{NA}, with the reason in the printed line, with one chain, which cannot show it, with a censored response, whose variance is not known, and where
#' \eqn{\hat{R}}{R-hat} is.
#'
#' A fitted model has no held-out data. Given \code{new_data} and \code{new_y}, rows that the model was not fitted to (this is not checked),
#' \code{summary} and \code{print} also give the errors of \code{\link{bart_predict_for_test_data}} there: for regression the RMSE and the share of
#' \code{new_y} within its 95\% interval of \code{\link{calc_prediction_intervals}}, both on the scale of \code{y} (also with
#' \code{response_transform = "log"}); for classification the share misclassified and the Brier score (more than two classes: the multiclass Brier
#' score, the sum over the classes). The predictions of a regression are posterior means: for a model of \code{log(y)} a warning says if a few extreme draws
#' rule some of them, and so the RMSE (\code{\link{bart_predict_for_test_data}} can take the median). Without test data, \code{\link{k_fold_cv}} estimates such errors. They are not available for models
#' with a censored response.
#' 
#' If the model was built using the \code{run_in_sample = TRUE} parameter in \code{\link{build_bart_machine}} and is for regression, the summary L1,
#' L2, rmse, Pseudo-\eqn{R^2} are printed as well as the p-value for the tests of normality and zero-mean noise. If the model is for classification, a confusion matrix is printed.
#' @param object An object of class ``bartMachine''.
#' @param verbose If TRUE, prints summary output.
#' @param new_data Optional: a data frame of rows that the model was not fitted to, with the columns of the training data, for the held-out errors.
#' @param new_y The responses of the rows of \code{new_data}, as in \code{\link{bart_predict_for_test_data}}: a factor for classification.
#' @param ... Parameters that are ignored.
#'
#' @return
#' Invisibly, a list of what is printed (since 2.3.0; before, the model): \code{version} (of the package), \code{pred_type}, \code{n},
#' \code{p}, \code{num_trees}, \code{num_burn_in}, \code{num_samples}, \code{num_chains}, \code{num_cores}, \code{thin},
#' \code{time_to_build} (seconds; \code{NA} for a model loaded from a file), \code{use_missing_data}, \code{k} (the posterior mean and 95\%
#' interval of \eqn{k}, if it was sampled), \code{rhat} and \code{rhat_of} (the split \eqn{\hat{R}}{R-hat} of the summary line and what it
#' is of, \code{"f(x)"}) and \code{sampling_error} (that of the mean prediction, as a share of the variance of \eqn{y}; both not for ordinal models). A heteroskedastic model with another \code{variance_prior_sd} than the default has this value too. For regression also \code{sig_sq_est} (the estimate of \eqn{\sigma^2} beforehand) and \code{sigsq_mean} (its posterior mean;
#' \code{NA} for a heteroskedastic model, which has \code{noise_sd_min}, \code{noise_sd_median} and \code{noise_sd_max} instead: the smallest, the median and the largest of the line about its noise),
#' and with in-sample statistics \code{L1_err}, \code{L2_err}, \code{rmse}, \code{PseudoRsq}, \code{normality_p_val} and
#' \code{zero_mean_p_val} (for a quantile model instead \code{quantile}, \code{prior_k} (the \code{k} it was built with), \code{check_loss}, \code{PseudoR1} and \code{share_below}, and \eqn{\sigma^2} is the
#' variance of its working errors; see \code{\link{bartMachine}}); for classification \code{confusion_matrix} and \code{misclassification_error}. A multiclass model returns
#' \code{version}, \code{pred_type}, \code{classes}, \code{multiclass_method}, \code{n}, \code{num_trees}, \code{num_burn_in},
#' \code{num_samples}, \code{time_to_build} and \code{confusion_matrix}. With \code{new_data} and \code{new_y} there are also \code{held_out_n} (their
#' rows) and, for regression, \code{held_out_rmse} and \code{held_out_coverage}, else \code{held_out_misclassification_error} and
#' \code{held_out_brier_score}. These names are part of the API. \code{print} returns the model.
#'
#' @author
#' Adam Kapelner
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
#' ##print out details
#' summary(bart_machine)
#' 
#' ##Also, the default print works too
#' bart_machine
#'
#' ##with the errors at rows the model was not fitted to
#' bart_machine = bartMachine(X[1 : 150, ], y[1 : 150])
#' summary(bart_machine, new_data = X[151 : 200, ], new_y = y[151 : 200])
#' }
#' @export
summary.bartMachine = function(object, verbose = TRUE, new_data = NULL, new_y = NULL, ...){	
  assert_class(object, "bartMachine")
  assert_flag(verbose)
	check_model(object, multiclass_ok = TRUE, soft_ok = TRUE)
	held_out = held_out_errors(object, new_data, new_y)
	if (identical(object$pred_type, "multiclass")){
		return(summary_multiclass(object, verbose, held_out))
	}

	#the numbers summary() prints, computed once: printed if verbose, and returned
	n_unknown = is.null(object$n) || is.na(object$n)
	ttb = if (is.null(object$time_to_build)) NA_real_ else as.numeric(object$time_to_build, units = "secs")
	k_draws = if (is.null(object$fit$ks)) NULL else after_burn_in_by_chain(object, object$fit$ks)
	convergence = if (object$pred_type %in% c("regression", "classification")) convergence_summary_stats(object) else NULL
	result = list(version = as.character(packageVersion("bartMachine")), pred_type = object$pred_type,
		n = if (n_unknown) NA_integer_ else as.integer(object$n), p = object$p, num_trees = object$num_trees,
		num_burn_in = if (is.null(object$num_burn_in)) NA_integer_ else object$num_burn_in, num_samples = object$num_iterations_after_burn_in,
		num_chains = object$num_chains, num_cores = object$num_cores, thin = bart_machine_get_thin(object), time_to_build = ttb,
		use_missing_data = isTRUE(object$use_missing_data),
		k = if (is.null(k_draws)) NULL else unlist(bart_summarize_rows_cpp(matrix(as.numeric(k_draws), nrow = 1), 0.95, as.integer(bart_machine_num_cores()))[c("mean", "lower", "upper")]), #the engine's mean and 95% interval
		rhat = if (is.null(convergence)) NULL else convergence$rhat, rhat_of = if (is.null(convergence)) NULL else convergence$name,
		sampling_error = if (is.null(convergence)) NULL else convergence$sampling_error$value)
	if (models_log_response(object)){
		result$response_transform = object$response_transform
	}
	if (has_own_variance_prior(object)){
		result$variance_prior_sd = object$additions$variance_prior_sd
	}
	if (object$pred_type == "regression"){
		result$sig_sq_est = if (is.numeric(object$sig_sq_est)) object$sig_sq_est else NULL
		if (isTRUE(object$additions$heteroskedastic)){ #its sigma^2 is a constant that says nothing of the noise
			noise = noise_summary_stats(object)
			result$sigsq_mean = NA_real_
			result$noise_sd_min = noise$min
			result$noise_sd_median = noise$median
			result$noise_sd_max = noise$max
		} else {
			result$sigsq_mean = sigsq_est(object)
		}
		if (has_nonparametric_errors(object)){
			result$num_clusters_mean = engine_mean(as.numeric(object$fit$augmented$errors$error_num_clusters))
		}
		if (!is.null(model_quantile(object))){
			result$quantile = model_quantile(object)
			result$prior_k = object$k
			result$check_loss = object$check_loss_train
			result$PseudoR1 = object$PseudoR1
			result$share_below = object$share_below_train
		} else if (isTRUE(object$run_in_sample)){
			es = object$residuals
			result$L1_err = object$L1_err_train
			result$L2_err = object$L2_err_train
			result$rmse = object$rmse_train
			result$PseudoRsq = object$PseudoRsq
			if (!has_nonparametric_errors(object)){
				result$normality_p_val = p_value_or_na(shapiro.test(normality_sample(es)))
			}
			result$zero_mean_p_val = p_value_or_na(t.test(es))
		}
	} else if (object$pred_type == "classification" && isTRUE(object$run_in_sample)){
		result$confusion_matrix = object$confusion_matrix
		result$misclassification_error = object$misclassification_error
	} else if (object$pred_type == "ordinal" && isTRUE(object$run_in_sample)){
		result$misclassification_error = object$misclassification_error
	}

	result = c(result, held_out)

	if (verbose){
		cat(paste("bartMachine v", packageVersion("bartMachine"), paste0(" for ", object$pred_type), "\n\n", sep = ""))
		if (models_log_response(object)){
			cat("Model of log(y): predictions are on the scale of y, the statistics below on that of log(y)\n")
		}
		if (is_soft(object)){
			cat(sprintf("Soft splits ON (a prototype): mean bandwidth %.3f of the predictors' unit scale\n", mean(object$fit$forest$bandwidth))) #same bits: printed to 3 digits only
		}
		if (!is.null(model_quantile(object))){
			cat("Model of the", model_quantile(object), "quantile of y", if (!is.null(object$k)) paste0("with k = ", object$k), "\nsigsq is the variance of its asymmetric Laplace errors\n")
		}
		if (has_own_variance_prior(object)){
			cat("Prior of the noise: standard deviation of log s^2(x) =", object$additions$variance_prior_sd, "\n")
		}
		if (object$use_missing_data){
			cat("Missing data feature ON\n")
		}
		if (isTRUE(object$dispersed_starts)){
			cat("Dispersed starting trees ON\n")
		}
		if (bart_machine_get_thin(object) > 1){
			cat("Thinning ON: 1 of every", bart_machine_get_thin(object), "sweeps after burn-in kept\n")
		}
		if (!is.null(k_draws)){
			cat(sprintf("k sampled: posterior mean %.2f, 95%% interval %.2f to %.2f\n", mean(k_draws), quantile(k_draws, 0.025), quantile(k_draws, 0.975))) #same bits: printed to 2 digits only
		}
		if (!is.null(object$num_cuts)){
			cat("Split point grid ON:", object$num_cuts, "evenly spaced cuts per predictor\n")
		}
		#first print out characteristics of the training data
		#a model loaded from a model file does not know its training data size or build time
		n_text = if (n_unknown) "unknown (loaded from a model file)" else object$n
		if (!is.null(object$interaction_constraints)){
			cat(paste0("number of specified covariate interactivity constraints = ", length(object$interaction_constraints), ".\ntraining data size: n = ", n_text, " and p = ", object$p, "\n"))
		} else {
			cat(paste("training data size: n =", n_text, "and p =", object$p, "\n"))
		}	
		
		no_in_sample_text = if (n_unknown) "\nno in-sample information available (a model file does not keep it)\n" else
			"\nno in-sample information available (use option run_in_sample = TRUE next time)\n"
		##build time (a model loaded from a model file knows neither its build time nor its cores nor its burn-in)
		cores_text = if (is.null(object$num_cores)) "" else paste(object$num_cores, ifelse(object$num_cores == 1, "core,", "cores,"))
		#the number of chains is only shown when the user set it (by default there is one chain per core), or when a build without OpenMP used one core for all of them
		if (isFALSE(object$chains_follow_cores) || (!is.null(object$num_cores) && !is.null(object$num_chains) && object$num_chains != object$num_cores)){
			cores_text = trimws(paste(cores_text, object$num_chains, ifelse(object$num_chains == 1, "chain,", "chains,")))
		}
		burn_in_text = if (is.null(object$num_burn_in) || is.na(object$num_burn_in)) "" else paste(object$num_burn_in, "burn-in and")
		sample_text = c(cores_text, paste(object$num_trees, "trees,"), burn_in_text, paste(object$num_iterations_after_burn_in, "post. samples"))
		sample_text = paste(sample_text[nzchar(sample_text)], collapse = " ")
		if (is.na(ttb)){
			cat(paste("built on", sample_text, "\n"))
		} else if (ttb > 60){
			cat(paste("built in", round(as.numeric(object$time_to_build, units = "mins"), 2), "mins on", sample_text, "\n"))
		} else {
			cat(paste("built in", round(ttb, 1), "secs on", sample_text, "\n"))
		}
		
		if (object$pred_type == "regression"){
			sigsq_est = result$sigsq_mean
			if (is.numeric(object$sig_sq_est)){
				cat(paste("\nsigsq est for y beforehand:", round(object$sig_sq_est, 3), "\n"))
			}
			if (isTRUE(object$additions$heteroskedastic)){
				cat(noise_summary_line(noise, models_log_response(object)), "\n")
			} else if (has_nonparametric_errors(object)){
				cat(paste("nonparametric errors: avg variance after burn-in:", round(sigsq_est, 5), "with avg number of clusters:", round(result$num_clusters_mean, 1), "\n"))
			} else {
				cat(paste("avg sigsq estimate after burn-in:", round(sigsq_est, 5), "\n"))
			}
			cat(convergence_summary_line(convergence, held_out = !has_censored_response(object)), "\n")
			cat(sampling_error_line(convergence$sampling_error), "\n")
			
			if (isTRUE(object$run_in_sample) && !is.null(model_quantile(object))){
				cat("\nin-sample statistics:\n check loss =", signif(object$check_loss_train, 4), "\n Pseudo-R1 =", round(object$PseudoR1, 4),
					"\n share of y at most their fitted value =", round(object$share_below_train, 4), "\n")
			} else if (isTRUE(object$run_in_sample)){
				cat("\nin-sample statistics:\n")
				cat(paste(" L1 =", round(object$L1_err_train, 2), "\n",
								"L2 =", round(object$L2_err_train, 2), "\n",
								"rmse =", round(object$rmse_train, 2), "\n"),
						"Pseudo-Rsq =", round(object$PseudoRsq, 4))
				
				normal_p_val = result$normality_p_val
				if (is.null(normal_p_val)){
					cat("\n")
				} else {
					cat("\np-val for shapiro-wilk test of normality of residuals:", round(normal_p_val, 5), "\n")
				}
				
				centered_p_val = result$zero_mean_p_val
				cat("p-val for zero-mean noise:", round(centered_p_val, 5), "\n")	
			} else {
				cat(no_in_sample_text)
			}		
		} else if (object$pred_type == "classification"){
			cat("\n", convergence_summary_line(convergence), "\n", sampling_error_line(convergence$sampling_error), "\n", sep = "")
			if (isTRUE(object$run_in_sample)){
				cat("\nconfusion matrix:\n\n")
				print(object$confusion_matrix)
			} else {
				cat(no_in_sample_text)
			}		
		} else if (object$pred_type == "ordinal" && isTRUE(object$run_in_sample)){
			cat("\nin-sample misclassification error (most probable level):", round(object$misclassification_error, 4), "\n")
		}
		cat(held_out_text(object, held_out), "\n", sep = "")
	}
	invisible(result)
}

##private: whether the model is heteroskedastic with another variance_prior_sd than the default, which the summary then names
has_own_variance_prior = function(bart_machine){
	isTRUE(bart_machine$additions$heteroskedastic) && variance_prior_sd_of(bart_machine$additions) != DEFAULT_VARIANCE_PRIOR_SD
}

##private: the noise of a heteroskedastic model: the smallest, the median and the largest posterior mean of s(x) (min, median, max) over num_rows training rows: all
##of them, which the fit computed with the in-sample predictions, or without these (run_in_sample = FALSE) those of the convergence line, as all could take long;
##NA with a reason if there are none
noise_summary_stats = function(bart_machine){
	unavailable = function(reason) list(min = NA_real_, median = NA_real_, max = NA_real_, reason = reason)
	reason = no_f_at_training_rows(bart_machine)
	if (!is.null(reason)){
		return(unavailable(paste0(reason, "; bart_machine_get_sd_posterior() gives it at any rows")))
	}
	tryCatch({
		found = bart_machine$noise_sd_train
		if (is.null(found)){ #also of a model that an earlier version built
			rows = training_data(bart_machine)[convergence_rows(bart_machine$n), , drop = FALSE]
			found = bart_noise_range_cpp(keeping_prediction_cache(additions_posterior(bart_machine, prepare_prediction_data(bart_machine, rows)))$noise_sd_mean)
		}
		as.list(found)
	}, error = function(e) unavailable(conditionMessage(e)))
}

##private: the line of it in summary()
noise_summary_line = function(stats, of_log = FALSE){
	of = if (of_log) "noise sd s(x) of log(y)" else "noise sd s(x)"
	if (is.na(stats$min)){
		return(paste0(of, ": NA (", stats$reason, ")"))
	}
	number = function(v) format(signif(v, 3), digits = 7) #as cat() prints it
	paste0(of, " over ", as.integer(stats$num_rows), " training rows: from ", number(stats$min), " to ", number(stats$max), ", median ", number(stats$median))
}

##private: whether responses of the training data are censored; a loaded model has only the flag
has_censored_response = function(bart_machine){
	!is.null(bart_machine$additions$upper) || isTRUE(bart_machine$additions$censored)
}

##private: whether k_fold_cv() supports models like this one, as build_bart_machine_without_gibbs_sampling() decides there
supports_k_fold_cv = function(bart_machine){
	a = bart_machine$additions
	identical(bart_machine$pred_type, "ordinal") || is.null(a$linear) && is.null(a$group) && !isTRUE(a$nonparametric_errors) && !has_censored_response(bart_machine)
}

##private: the p-value of a test; NA if it cannot be done, as with too few residuals or residuals that are all the same
p_value_or_na = function(test) tryCatch(test$p.value, error = function(e) NA_real_)

##private: the errors of the model at test data, as summary() returns them; NULL without test data
held_out_errors = function(bart_machine, new_data, new_y){
	if (is.null(new_data) && is.null(new_y)){
		return(NULL)
	}
	if (is.null(new_data) || is.null(new_y)){
		stop("The held-out error needs both new_data and new_y.", call. = FALSE)
	}
	assert_data_frame(new_data)
	assert_atomic_vector(new_y)
	if (has_censored_response(bart_machine)){
		stop("The held-out error is not available for a model with a censored response: the error at a censored value is not that of the prediction.", call. = FALSE)
	}
	stop_if_quantile(bart_machine, "The held-out error of summary()", "bart_predict_for_test_data() gives the check loss at test data.")
	n = nrow(new_data)
	if (length(new_y) != n || n == 0){
		stop("new_y needs one value for every row of new_data, and at least one row.", call. = FALSE)
	}
	if (anyNA(new_y)){
		stop("new_y has missing values: drop those rows of new_data and new_y.", call. = FALSE)
	}
	if (anyNA(new_data) && !bart_machine$use_missing_data && is.null(bart_machine$x_j_bar)){
		stop("new_data has missing values, which this model does not take (see use_missing_data): drop those rows of new_data and new_y.", call. = FALSE)
	}
	if (bart_machine$pred_type == "regression"){
		if (!is.numeric(new_y)){
			stop("new_y must be numeric.", call. = FALSE)
		}
		rmse = bart_predict_for_test_data(bart_machine, new_data, new_y, verbose = FALSE)$rmse
		ends = calc_prediction_intervals(bart_machine, new_data, conf_level = 0.95)
		covered = sum(new_y >= ends[, 1] & new_y <= ends[, 2]) #same bits: a count, exact
		return(list(held_out_n = n, held_out_rmse = rmse, held_out_coverage = covered / n))
	}
	if (!is.factor(new_y)){
		stop("new_y must be a factor.", call. = FALSE)
	}
	new_y = droplevels(new_y)
	unknown = setdiff(levels(new_y), bart_machine$y_levels)
	if (length(unknown) > 0){
		stop("new_y has levels the model was not trained on: ", paste(unknown, collapse = ", "), ". Drop those rows.", call. = FALSE)
	}
	if (bart_machine$pred_type == "ordinal"){
		errors = ordinal_errors(new_y, bart_machine$y_levels, predict(bart_machine, new_data, type = "prob", verbose = FALSE))
		wrong = errors[["misclassification"]]
		brier = errors[["Brier"]]
	} else {
		test = bart_predict_for_test_data(bart_machine, new_data, new_y, verbose = FALSE)
		wrong = sum(as.character(test$y_hat) != as.character(new_y)) / n #same bits: a count, exact
		brier = if (bart_machine$pred_type == "multiclass") test$brier_score else
			bart_errors_cpp(as.numeric(as.character(new_y) == bart_machine$y_levels[1]), test$p_hat, TRUE, bart_machine$prob_rule_class)$brier_score
	}
	list(held_out_n = n, held_out_misclassification_error = wrong, held_out_brier_score = brier)
}

##private: the last part of summary(): these errors or, without them, a line that says how to get them
held_out_text = function(bart_machine, held_out){
	if (is.null(held_out)){
		if (has_censored_response(bart_machine)){
			return("")
		}
		if (!is.null(model_quantile(bart_machine))){
			return("\nheld-out check loss: bart_predict_for_test_data(), or k_fold_cv()\n")
		}
		return(paste0("\nheld-out error: summary(model, new_data = , new_y = )", if (supports_k_fold_cv(bart_machine)) ", or k_fold_cv()", "\n"))
	}
	value = function(name) as.character(round(held_out[[name]], 4))
	paste0("\nheld-out statistics (n = ", held_out$held_out_n, if (models_log_response(bart_machine)) ", on the scale of y", "):\n",
		if (bart_machine$pred_type == "regression") paste0(" rmse = ", value("held_out_rmse"), "\n coverage of 95% prediction intervals = ", value("held_out_coverage"), "\n") else
			paste0(" misclassification error = ", value("held_out_misclassification_error"), "\n Brier score = ", value("held_out_brier_score"), "\n"))
}

#alias for summary
#' Summarizes information about a \code{bartMachine} object.
#'
#' @description
#' This is an alias for the \code{\link{summary.bartMachine}} function. See description in that section.
#' @param x An object of class ``bartMachine''.
#' @param verbose If TRUE, prints summary output.
#' @param new_data,new_y Optional: test data, for the held-out errors (see \code{\link{summary.bartMachine}}).
#' @param ... Parameters that are ignored.
#'
#' @return
#' The model, invisibly. \code{summary} returns the printed numbers as a list.
#'
#' @author
#' Adam Kapelner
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
#' ##print out details
#' print(bart_machine)
#' 
#' ##Also, the default print works too
#' bart_machine
#' }
#' @export
print.bartMachine = function(x, verbose = TRUE, new_data = NULL, new_y = NULL, ...){
  assert_class(x, "bartMachine")
  assert_flag(verbose)

	summary(x, verbose = verbose, new_data = new_data, new_y = new_y, ...)
	invisible(x)
}
