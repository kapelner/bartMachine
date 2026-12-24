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
#' It also prints the rank-normalised split \eqn{\hat{R}}{R-hat} over the MCMC chains of \eqn{\sigma^2} (regression) or of the
#' number of leaves of the sum of trees (classification), which is quick to compute, with a note if it is above 1.01. See
#' \code{\link{bart_machine_convergence_diagnostics}} for the full diagnostics, including the posterior draws of \eqn{f(x)}.
#' 
#' If the model was built using the \code{run_in_sample = TRUE} parameter in \code{\link{build_bart_machine}} and is for regression, the summary L1,
#' L2, rmse, Pseudo-\eqn{R^2} are printed as well as the p-value for the tests of normality and zero-mean noise. If the model is for classification, a confusion matrix is printed.
#' @param object An object of class ``bartMachine''.
#' @param verbose If TRUE, prints summary output.
#' @param ... Parameters that are ignored.
#'
#' @return
#' Invisibly, a list of what is printed (since 2.3.0; before, the model): \code{version} (of the package), \code{pred_type}, \code{n},
#' \code{p}, \code{num_trees}, \code{num_burn_in}, \code{num_samples}, \code{num_chains}, \code{num_cores}, \code{thin},
#' \code{time_to_build} (seconds; \code{NA} for a model loaded from a file), \code{use_missing_data}, \code{k} (the posterior mean and 95\%
#' interval of \eqn{k}, if it was sampled), \code{rhat} and \code{rhat_of} (the split \eqn{\hat{R}}{R-hat} of the summary line and what it
#' is of). For regression also \code{sig_sq_est} (the estimate of \eqn{\sigma^2} beforehand) and \code{sigsq_mean} (its posterior mean),
#' and with in-sample statistics \code{L1_err}, \code{L2_err}, \code{rmse}, \code{PseudoRsq}, \code{normality_p_val} and
#' \code{zero_mean_p_val} (for a quantile model instead \code{quantile}, \code{prior_k} (the \code{k} it was built with), \code{check_loss}, \code{PseudoR1} and \code{share_below}, and \eqn{\sigma^2} is the
#' variance of its working errors; see \code{\link{bartMachine}}); for classification \code{confusion_matrix} and \code{misclassification_error}. A multiclass model returns
#' \code{version}, \code{pred_type}, \code{classes}, \code{multiclass_method}, \code{n}, \code{num_trees}, \code{num_burn_in},
#' \code{num_samples}, \code{time_to_build} and \code{confusion_matrix}. These names are part of the API. \code{print} returns the model.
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
#' }
#' @export
summary.bartMachine = function(object, verbose = TRUE, ...){	
  assert_class(object, "bartMachine")
  assert_flag(verbose)
	check_model(object, multiclass_ok = TRUE)
	if (identical(object$pred_type, "multiclass")){
		return(summary_multiclass(object, verbose))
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
		rhat = if (is.null(convergence)) NULL else convergence$rhat, rhat_of = if (is.null(convergence)) NULL else convergence$name)
	if (models_log_response(object)){
		result$response_transform = object$response_transform
	}
	if (object$pred_type == "regression"){
		result$sig_sq_est = if (is.numeric(object$sig_sq_est)) object$sig_sq_est else NULL
		result$sigsq_mean = sigsq_est(object)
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
			result$normality_p_val = shapiro.test(normality_sample(es))$p.value
			result$zero_mean_p_val = t.test(es)$p.value
		}
	} else if (object$pred_type == "classification" && isTRUE(object$run_in_sample)){
		result$confusion_matrix = object$confusion_matrix
		result$misclassification_error = object$misclassification_error
	} else if (object$pred_type == "ordinal" && isTRUE(object$run_in_sample)){
		result$misclassification_error = object$misclassification_error
	}

	if (verbose){
		cat(paste("bartMachine v", packageVersion("bartMachine"), paste0(" for ", object$pred_type), "\n\n", sep = ""))
		if (models_log_response(object)){
			cat("Model of log(y): predictions are on the scale of y, the statistics below on that of log(y)\n")
		}
		if (!is.null(model_quantile(object))){
			cat("Model of the", model_quantile(object), "quantile of y", if (!is.null(object$k)) paste0("with k = ", object$k), "\nsigsq is the variance of its asymmetric Laplace errors\n")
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
		#the number of chains is only shown when the user set it (by default there is one chain per core)
		if (isFALSE(object$chains_follow_cores)){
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
			cat(paste("avg sigsq estimate after burn-in:", round(sigsq_est, 5), "\n"))
			convergence_line = convergence_summary_line(object, stats = convergence)
			if (!is.null(convergence_line)){
				cat(convergence_line, "\n")
			}
			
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
				cat("\np-val for shapiro-wilk test of normality of residuals:", round(normal_p_val, 5), "\n")
				
				centered_p_val = result$zero_mean_p_val
				cat("p-val for zero-mean noise:", round(centered_p_val, 5), "\n")	
			} else {
				cat(no_in_sample_text)
			}		
		} else if (object$pred_type == "classification"){
			convergence_line = convergence_summary_line(object, stats = convergence)
			if (!is.null(convergence_line)){
				cat("\n", convergence_line, "\n", sep = "")
			}
			if (isTRUE(object$run_in_sample)){
				cat("\nconfusion matrix:\n\n")
				print(object$confusion_matrix)
			} else {
				cat(no_in_sample_text)
			}		
		} else if (object$pred_type == "ordinal" && isTRUE(object$run_in_sample)){
			cat("\nin-sample misclassification error (most probable level):", round(object$misclassification_error, 4), "\n")
		}
		cat("\n")
	}
	invisible(result)
}

#alias for summary
#' Summarizes information about a \code{bartMachine} object.
#'
#' @description
#' This is an alias for the \code{\link{summary.bartMachine}} function. See description in that section.
#' @param x An object of class ``bartMachine''.
#' @param verbose If TRUE, prints summary output.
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
print.bartMachine = function(x, verbose = TRUE, ...){
  assert_class(x, "bartMachine")
  assert_flag(verbose)

	summary(x, verbose = verbose, ...)
	invisible(x)
}
