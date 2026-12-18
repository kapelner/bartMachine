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
#' None.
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

	if (verbose){
		cat(paste("bartMachine v", packageVersion("bartMachine"), paste0(" for ", object$pred_type), "\n\n", sep = ""))
		if (object$use_missing_data){
			cat("Missing data feature ON\n")
		}
		if (isTRUE(object$dispersed_starts)){
			cat("Dispersed starting trees ON\n")
		}
		if (bart_machine_get_thin(object) > 1){
			cat("Thinning ON: 1 of every", bart_machine_get_thin(object), "sweeps after burn-in kept\n")
		}
		if (!is.null(object$fit$ks)){
			k_draws = after_burn_in_by_chain(object, object$fit$ks)
			cat(sprintf("k sampled: posterior mean %.2f, 95%% interval %.2f to %.2f\n", mean(k_draws), quantile(k_draws, 0.025), quantile(k_draws, 0.975))) #same bits: printed to 2 digits only
		}
		if (!is.null(object$num_cuts)){
			cat("Split point grid ON:", object$num_cuts, "evenly spaced cuts per predictor\n")
		}
		#first print out characteristics of the training data
		#a model loaded from a model file does not know its training data size or build time
		n_unknown = is.null(object$n) || is.na(object$n)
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
		ttb = if (is.null(object$time_to_build)) NA_real_ else as.numeric(object$time_to_build, units = "secs")
		if (is.na(ttb)){
			cat(paste("built on", sample_text, "\n"))
		} else if (ttb > 60){
			cat(paste("built in", round(as.numeric(object$time_to_build, units = "mins"), 2), "mins on", sample_text, "\n"))
		} else {
			cat(paste("built in", round(ttb, 1), "secs on", sample_text, "\n"))
		}
		
		if (object$pred_type == "regression"){
			sigsq_est = sigsq_est(object) ##call private function
			if (is.numeric(object$sig_sq_est)){
				cat(paste("\nsigsq est for y beforehand:", round(object$sig_sq_est, 3), "\n"))
			}
			cat(paste("avg sigsq estimate after burn-in:", round(sigsq_est, 5), "\n"))
			convergence_line = convergence_summary_line(object)
			if (!is.null(convergence_line)){
				cat(convergence_line, "\n")
			}
			
			if (isTRUE(object$run_in_sample)){
				cat("\nin-sample statistics:\n")
				cat(paste(" L1 =", round(object$L1_err_train, 2), "\n",
								"L2 =", round(object$L2_err_train, 2), "\n",
								"rmse =", round(object$rmse_train, 2), "\n"),
						"Pseudo-Rsq =", round(object$PseudoRsq, 4))
				
				es = object$residuals
				if (length(es) > 5000){
					normal_p_val = shapiro.test(sample(es, 5000))$p.value
				} else {
					normal_p_val = shapiro.test(es)$p.value
				}
				cat("\np-val for shapiro-wilk test of normality of residuals:", round(normal_p_val, 5), "\n")
				
				centered_p_val = t.test(es)$p.value
				cat("p-val for zero-mean noise:", round(centered_p_val, 5), "\n")	
			} else {
				cat(no_in_sample_text)
			}		
		} else if (object$pred_type == "classification"){
			convergence_line = convergence_summary_line(object)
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
	invisible(object)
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
#' None.
#'
#' @author
#' Adam Kapelner and Justin Bleich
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
