##Models that are built in the background: wait = FALSE of bartMachine(). src/bart_background.h has the thread, bart::build_model() what a stop does

##private: stops for the models that cannot be built in the background, before anything is fitted
stop_if_not_for_background = function(y, soft_splits){
	if (isTRUE(get0("SKIP_GIBBS_SAMPLING", envir = bartMachine_globals, inherits = FALSE))){
		stop("wait = FALSE is only for bartMachine() and build_bart_machine(), not for cross-validation.", call. = FALSE)
	}
	if (soft_splits){
		stop("wait = FALSE does not go with soft_splits = TRUE.", call. = FALSE)
	}
	if (is.factor(y) && !is.ordered(y) && nlevels(y) > 2){
		stop("wait = FALSE does not go with a response of more than two unordered classes.", call. = FALSE)
	}
}

##private: the handle. complete(result, seconds) makes the model from what the engine returns. An environment, as all copies are the same build
new_background_build = function(id, num_burn_in, num_samples, num_chains, thin, complete){
	build = new.env(parent = emptyenv())
	build$id = id
	build$num_burn_in = num_burn_in
	build$num_samples = num_samples
	build$num_chains = num_chains
	build$thin = thin
	build$complete = complete
	build$stopped = FALSE
	build$model = NULL #once bart_machine_wait() made it
	reg.finalizer(build, function(build) bart_background_forget_cpp(build$id), onexit = TRUE)
	class(build) = "bartMachineBuild"
	build
}

##private
assert_build = function(build){
	if (!inherits(build, "bartMachineBuild")){
		stop("build must be what bartMachine(..., wait = FALSE) returns", if (inherits(build, "bartMachine")) "; this model is complete already", ".", call. = FALSE)
	}
}

##private: a time for a message: seconds up to two minutes
duration_text = function(minutes) if (minutes < 2) paste(round(60 * minutes), "seconds") else paste(round(minutes, 1), "minutes")

#' Models built in the background
#'
#' With \code{wait = FALSE}, \code{\link{bartMachine}} and \code{build_bart_machine} return at once and the Gibbs chains run in the background, while R is free for other
#' work. \code{bart_machine_progress} tells how far they are, \code{bart_machine_stop} ends them early and \code{bart_machine_wait} waits for
#' the end and returns the model.
#'
#' What \code{bartMachine(..., wait = FALSE)} returns is not yet a model: it has no predictions before \code{bart_machine_wait} made the model of it, as in
#' \code{bart_machine = bart_machine_wait(build)}. With a \code{seed} this is the same model as with \code{wait = TRUE}. The chains use as many
#' threads as \code{\link{set_bart_machine_num_cores}} set when the build began, so other work at the same time shares the cores with them. A build ends with the
#' R session, or when nothing refers to it any more, and cannot be saved; the model can.
#'
#' @section Stopping:
#' A stopped model has the draws that were made after the burn-in, the same number from every chain: the chains that are behind the furthest one first catch
#' up with it, so \code{bart_machine_wait} can still take a moment. Chains that are less than half as far as the furthest one, such as those waiting for a
#' free core, are left out, unless a later chain is kept (then they catch up, so that the seed gives the same chains again). If no chain was past its burn-in, there are no draws and \code{bart_machine_wait} stops with an error.
#'
#' The result is the model that a shorter run gives: with the \code{seed}, \code{num_chains} and \code{num_samples} of the stopped model,
#' \code{bartMachine} builds it again (with a second forest, as with \code{heteroskedastic = TRUE}, only if no chain was left out). Its \code{num_iterations_after_burn_in} and \code{num_chains}
#' are what it has, not what was asked for, and \code{stopped_early} is \code{TRUE}. Functions that refit the model use these too.
#'
#' Fewer draws make the posterior means and intervals less precise: see \code{\link{bart_machine_convergence_diagnostics}}.
#'
#' @param build What \code{\link{bartMachine}} or \code{build_bart_machine} returned with \code{wait = FALSE}.
#' @param verbose Whether to print a message. The default is \code{getOption("bartMachine.verbose", TRUE)}.
#' @param x The same as \code{build}, for \code{print}.
#' @param ... Ignored.
#'
#' @return \code{bart_machine_progress}: invisibly, a list with \code{iterations} (how many each chain has done, burn-in included), \code{num_iterations} (how many each will do),
#'   \code{num_samples_completed} (the draws after the burn-in so far, of all chains), \code{progress} (the share of the iterations that is done), \code{done} (whether nothing
#'   runs any more), \code{stopped} (whether \code{bart_machine_stop} was called), \code{time_elapsed_in_min} and \code{time_remaining_estimate} (in
#'   minutes; \code{NA} before the first iteration, after a stop and when done).
#'
#'   \code{bart_machine_stop}: \code{build}, invisibly, at once.
#'
#'   \code{bart_machine_wait}: the model, a \code{bartMachine} object. An error if the build failed. Interrupting it ends the waiting, not the build.
#'
#' @seealso \code{\link{bartMachine}}
#' @author Adam Kapelner
#' @examples
#' \dontrun{
#' X = data.frame(matrix(runif(5000), ncol = 5))
#' y = 10 * sin(pi * X[, 1] * X[, 2]) + 5 * X[, 5] + rnorm(1000)
#' build = bartMachine(X, y, num_samples = 20000, wait = FALSE)
#' bart_machine_progress(build)
#' bart_machine_stop(build) #enough: use the draws that there are
#' bart_machine = bart_machine_wait(build)
#' summary(bart_machine)
#' }
#' @rdname bart_machine_progress
#' @export
bart_machine_progress = function(build, verbose = getOption("bartMachine.verbose", TRUE)){
	assert_build(build)
	assert_flag(verbose)
	status = if (is.null(build$status)) bart_background_status_cpp(build$id) else build$status
	total = as.numeric(status$num_iterations) * build$num_chains
	progress = sum(as.numeric(status$iterations)) / total #same bits: a sum of whole numbers, exact
	#as the engine counts them: every thin-th iteration after the burn-in
	num_samples_completed = min(build$num_samples, sum(pmax(0, (status$iterations + 1 - build$num_burn_in) %/% build$thin))) #same bits: a sum of whole numbers, exact
	elapsed = status$seconds / 60
	remaining = if (progress > 0 && status$running && !build$stopped) elapsed * (1 - progress) / progress else NA_real_
	if (nzchar(status$error)){
		warning("The build failed: ", status$error, call. = FALSE)
	} else if (verbose){
		cat(num_samples_completed, " / ", build$num_samples, " draws after the burn-in, ", round(100 * progress, 1), "% of the iterations in ", duration_text(elapsed),
			if (build$stopped) if (status$running) " (stopping)" else " (stopped)" else if (!status$running) " (done)", ".\n", sep = "")
		if (!is.na(remaining)){
			cat("Estimated time until completion: ", duration_text(remaining), ".\n", sep = "")
		}
	}
	invisible(list(iterations = status$iterations, num_iterations = status$num_iterations, num_samples_completed = num_samples_completed, progress = progress,
		done = !status$running, stopped = build$stopped, time_elapsed_in_min = elapsed, time_remaining_estimate = remaining))
}

#' @rdname bart_machine_progress
#' @export
bart_machine_stop = function(build, verbose = getOption("bartMachine.verbose", TRUE)){
	assert_build(build)
	assert_flag(verbose)
	running = is.null(build$status) && bart_background_status_cpp(build$id)$running
	if (running){
		bart_background_stop_cpp(build$id)
		build$stopped = TRUE
	}
	if (verbose){
		cat(if (running) "Stopping: bart_machine_wait() returns the model with the draws that there are.\n" else "Nothing to stop: the build has ended.\n")
	}
	invisible(build)
}

#' @rdname bart_machine_progress
#' @export
bart_machine_wait = function(build){
	assert_build(build)
	if (!is.null(build$model)){
		return(build$model)
	}
	while (bart_background_status_cpp(build$id)$running){
		Sys.sleep(0.02)
	}
	status = bart_background_status_cpp(build$id)
	result = bart_background_result_cpp(build$id) #an error if the build failed
	if (is.null(result$fit)){
		stop("The build was stopped before the burn-in was over, so there are no draws to make a model of.", call. = FALSE)
	}
	build$model = build$complete(result, as.difftime(status$seconds, units = "secs"))
	build$status = status
	build$complete = NULL
	bart_background_forget_cpp(build$id) #the engine's copy of the draws
	build$model
}

#' @rdname bart_machine_progress
#' @export
print.bartMachineBuild = function(x, ...){
	cat("A bartMachine model built in the background; bart_machine_wait() returns the model.\n")
	bart_machine_progress(x, verbose = TRUE)
	invisible(x)
}
