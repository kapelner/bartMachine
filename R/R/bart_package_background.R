##Models that are built in the background: wait = FALSE of bartMachine(). src/bart_background.h has the thread, bart::build_model() what a stop does

##private: stops for the models that cannot be built in the background, before anything is fitted
stop_if_not_for_background = function(){
	if (isTRUE(get0("SKIP_GIBBS_SAMPLING", envir = bartMachine_globals, inherits = FALSE))){
		stop("wait = FALSE is for functions that build a model, not for cross-validation.", call. = FALSE)
	}
}

##private: starts the chains of a model and returns the identifier of the build; for plan_of_build(), only says what is to be built
start_in_background = function(x, y, settings, augment, num_cores, in_sample){
	if (planning_build()){
		return(list(x = x, y = y, settings = settings, augment = augment, in_sample = in_sample))
	}
	bart_background_start_cpp(x, y, settings, augment, num_cores, in_sample)
}

planning_build = function() isTRUE(get0("PLAN_BUILD", envir = bartMachine_globals, inherits = FALSE))

##private: what build_bart_machine(...) gives to the engine (inputs) and complete(result, seconds), which makes the model from what the engine returns, without
##building anything: for a build in the background that has other models to fit first
plan_of_build = function(...){
	assign("PLAN_BUILD", TRUE, bartMachine_globals)
	on.exit(assign("PLAN_BUILD", FALSE, bartMachine_globals))
	build_bart_machine(..., wait = FALSE)
}

##private: the handle. complete(result, seconds) makes the model from what the engine returns. An environment, as all copies are the same build.
##models: the names of the models that are built, if there are several; work: the cost of an iteration of each, relative to the others; counted: which of
##them have the draws that are counted, those with this num_burn_in, num_samples and thin; cross_validation_work: that of a cross-validation before them,
##relative to all of them
new_background_build = function(id, num_burn_in, num_samples, num_chains, thin, complete, models = NULL, work = rep(1, max(1, length(models))),
		counted = seq_along(work), cross_validation_work = NULL){
	if (is.list(id)){ #from plan_of_build()
		return(list(inputs = id, complete = complete))
	}
	build = new.env(parent = emptyenv())
	build$id = id
	build$num_burn_in = num_burn_in
	build$num_samples = num_samples
	build$num_chains = num_chains
	build$thin = thin
	build$complete = complete
	build$models = models
	build$work = work
	build$counted = counted
	build$cross_validation_work = cross_validation_work
	build$stopped = FALSE
	build$model = NULL #once bart_machine_wait() made it
	reg.finalizer(build, function(build) bart_background_forget_cpp(build$id), onexit = TRUE)
	class(build) = "bartMachineBuild"
	build
}

##private: the handle of a fit that the engine started with background = TRUE. started: what it returned; complete(fit, built, seconds) makes the model from
##what the engine returns without it; built: NULL, or, if the build was stopped early, a list with the num_chains and num_samples that there are
new_background_fit = function(started, complete, ...){
	new_background_build(started$id, num_burn_in = started$num_burn_in, num_samples = started$num_samples, num_chains = started$num_chains, thin = started$thin,
		complete = function(result, seconds){
			built = if (result$num_samples < started$num_samples) result[c("num_chains", "num_samples")]
			model = complete(result$fit, built, seconds)
			if (!is.null(built)){ #absent otherwise
				model$stopped_early = TRUE
			}
			model
		}, ...)
}

##Cross-validation in the background. The engine cross-validates, chooses and builds the model on its thread; everything in R is done by build_bart_machine_cv() itself,
##called twice with the CROSS_VALIDATION of bartMachine_globals set, an environment: before the start, to learn what the engine is to do (cross_validate_by_engine() and
##build_chosen_model() note it, without doing it), and in bart_machine_wait(), where they return what the engine did.

##private: calls a routine of the engine that cross-validates. template: the model whose settings the last one has too, but for those that are tried
cross_validate_by_engine = function(routine, template, ...){
	step = get0("CROSS_VALIDATION", envir = bartMachine_globals, inherits = FALSE)
	if (is.null(step)){
		return(match.fun(routine)(...))
	}
	step$at = step$at + 1
	if (!is.null(step$result)){
		return(step$result$cross_validations[[step$at]])
	}
	args = list(...)
	names(args) = names(formals(match.fun(routine)))[seq_along(args)]
	step$plans[[step$at]] = list(routine = routine, args = args, settings = template$engine_settings)
	step$prob_rule_class = template$prob_rule_class
	#any valid result, to see how it goes on
	switch(routine,
		bart_cross_validate_cpp = matrix(0.5, nrow(args$x), nrow(args$grid)),
		bart_ordinal_cross_validate_cpp = array(1 / args$augment$num_levels, c(nrow(args$x), args$augment$num_levels, nrow(args$grid))),
		bart_multiclass_cross_validate_cpp = matrix(0, length(args$settings), 3, dimnames = list(NULL, c("brier_score", "log_loss", "misclassification_error"))),
		matrix(c(args$ranges[1, ], share = 1, error = 1, round = 1), 1))
}

##private: builds the model with the setting that a cross-validation chose; arguments: those of build_bart_machine
build_chosen_model = function(arguments){
	step = get0("CROSS_VALIDATION", envir = bartMachine_globals, inherits = FALSE)
	if (is.null(step)){
		return(do.call(build_bart_machine, arguments))
	}
	plan = do.call(plan_of_build, arguments)
	if (is.null(step$result)){
		step$final = plan$inputs
		stop(structure(class = c("bartMachine_planned", "error", "condition"), list(message = "planned", call = NULL)))
	}
	#the engine chose too: it must have been this
	settings = step$plans[[step$result$chosen]]$settings
	tried = c("num_trees", "k", "alpha", if (!settings$classification) c("nu", "chisq_quantile"))
	settings[tried] = step$result$setting[tried]
	if (!identical(settings, plan$inputs$settings)){
		stop("Internal error: the engine built a model with other settings than those that the cross-validation chose. Please report this.", call. = FALSE)
	}
	plan$complete(list(fit = step$result$fit, num_chains = step$num_chains, num_samples = step$num_samples), as.difftime(step$result$seconds, units = "secs"))
}

##private: build_bart_machine_cv(wait = FALSE); arguments: those it was called with
cross_validate_in_background = function(arguments, verbose){
	arguments$wait = TRUE
	arguments$verbose = FALSE
	with_step = function(step){
		step$at = 0
		assign("CROSS_VALIDATION", step, bartMachine_globals)
		on.exit(assign("CROSS_VALIDATION", NULL, bartMachine_globals))
		do.call(build_bart_machine_cv, arguments)
	}
	step = new.env(parent = emptyenv())
	step$plans = list()
	tryCatch(with_step(step), bartMachine_planned = function(condition) NULL)
	multiclass = !is.null(step$final$num_classes)
	if (multiclass){ #here the models of the folds and the last one can differ in more than what is tried
		step$plans[[1]]$settings = step$final$settings
	}
	#the folds are drawn only once, and a model has a chain per core if num_chains is not given
	drawn = step$plans[[1]]$args[[if (multiclass) "folds" else "fold"]]
	if (is.null(arguments$folds_vec)){
		arguments$folds_vec = drawn
	}
	num_cores = bart_machine_num_cores()
	n = nrow(step$final$x)
	loss = if (is.null(arguments$loss_function)) (if (is.null(step$final$augment$num_levels)) "Brier" else "RPS") else arguments$loss_function
	if (!step$final$settings$classification){
		loss = "rmse"
	}
	started = bart_background_cv_cpp(step$plans, loss, step$prob_rule_class, round((0 : n) / n, 3), step$final, as.integer(num_cores))
	if (verbose){
		cat("bartMachine cross-validates in the background...\n")
	}
	new_background_build(started$id, num_burn_in = started$num_burn_in, num_samples = started$num_samples, num_chains = started$num_chains, thin = started$thin,
		cross_validation_work = started$work, models = if (identical(step$final$method, "sequential")) paste("model", seq_len(step$final$num_classes - 1)),
		complete = function(result, seconds){
			cores_now = bart_machine_num_cores()
			on.exit(assign("BART_NUM_CORES", cores_now, bartMachine_globals))
			assign("BART_NUM_CORES", num_cores, bartMachine_globals)
			step$result = result$fit
			step$num_chains = result$num_chains
			step$num_samples = result$num_samples
			model = with_step(step)
			model$verbose = verbose
			model
		})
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
#' With \code{wait = FALSE}, \code{\link{bartMachine}}, \code{build_bart_machine} and the other functions that build models return at once and the Gibbs chains run in the
#' background, while R is free for other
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
#' @section Models with several forests or steps:
#' These functions have \code{wait = FALSE} too: \code{\link{bartMachine}} for more than two classes (\code{\link{bartMachine_multiclass}}) and with
#' \code{soft_splits = TRUE}, \code{\link{bartMachineCV}}, \code{\link{bart_machine_causal}}, \code{\link{bart_machine_bcf}}, \code{\link{bart_machine_survival}},
#' \code{\link{bart_machine_competing_risks}}, \code{\link{bart_machine_recurrent}}, \code{\link{bart_machine_hurdle}} and \code{\link{bart_machine_count}}.
#' \code{bart_machine_wait} returns what they return with \code{wait = TRUE}. The number of draws of a stopped model is in its \code{settings} (\code{engine_settings}
#' of \code{bart_machine_bcf}). What a stop leaves depends on how the forests belong together:
#' \describe{
#'   \item{Forests whose draws are combined}{The forests of all classes, of all types of event and of both parts of a hurdle model have the same draws after a stop,
#'     as in the shorter run. Models that are fitted one after the other with \code{wait = TRUE} (\code{multiclass_method = "sequential"}, competing risks, hurdle) advance together
#'     in the background, so that this is possible at any time after the burn-in, and no chain is left out.}
#'   \item{Causal effects}{The effects need the propensity scores. A stop while these are still estimated is an error in \code{bart_machine_wait}. Later, the propensity
#'     model is complete and only the outcome model has fewer draws: the effects are those of a shorter run that is given the scores
#'     (\code{propensity = model$propensity}).}
#'   \item{Cross-validation}{A stop during the cross-validation is an error in \code{bart_machine_wait}: a setting chosen from some of the folds or settings would not be the
#'     one asked for. Later, \code{cv_stats} is complete and only the last model, the one with the best setting, has fewer draws.}
#' }
#' \code{\link{k_fold_cv}} has no \code{wait}: it returns errors, not a model, and some of the folds alone would give none.
#'
#' @param build What \code{\link{bartMachine}} or \code{build_bart_machine} returned with \code{wait = FALSE}.
#' @param verbose Whether to print a message. The default is \code{getOption("bartMachine.verbose", TRUE)}.
#' @param x The same as \code{build}, for \code{print}.
#' @param ... Ignored.
#'
#' @return \code{bart_machine_progress}: invisibly, a list with \code{iterations} (how many each chain has done, burn-in included; with several models, a matrix with a row per
#'   chain and a named column per model), \code{num_iterations} (how many each will do, a number per model),
#'   \code{num_samples_completed} (the draws after the burn-in so far, of all chains; with several models, those that all of them have, and for causal effects those of the
#'   outcome model), \code{progress} (the share of the iterations that is done; with several models or a cross-validation, about the share of all the work), \code{done} (whether nothing
#'   runs any more), \code{stopped} (whether \code{bart_machine_stop} was called), \code{time_elapsed_in_min} and \code{time_remaining_estimate} (in
#'   minutes; \code{NA} before the first iteration, after a stop and when done). For a cross-validation, also \code{cross_validated} (about the share of it that is done);
#'   \code{iterations} and \code{num_samples_completed} are then those of the last model, which starts after it.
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
	iterations = matrix(status$iterations, ncol = length(status$num_iterations), dimnames = if (!is.null(build$models)) list(NULL, build$models)) #chains x models
	share = colSums(iterations) / (as.numeric(status$num_iterations) * build$num_chains) #same bits: sums of whole numbers, exact
	size = build$work * status$num_iterations
	num_samples = build$num_samples
	if (!is.null(status$cross_validated)){ #one share for the models after it
		share = c(status$cross_validated, sum(share * size) / sum(size)) #same bits: for a message
		size = c(build$cross_validation_work, 1)
		num_samples = if (is.null(status$num_samples)) num_samples else status$num_samples #can depend on what is chosen
	}
	progress = if (length(share) == 1) share[[1]] else sum(share * size) / sum(size) #same bits: for a message
	#as the engine counts them: every thin-th iteration after the burn-in
	draws = colSums(pmax((iterations[, build$counted, drop = FALSE] + 1 - build$num_burn_in) %/% build$thin, 0)) #same bits: sums of whole numbers, exact
	num_samples_completed = min(num_samples, draws)
	elapsed = status$seconds / 60
	remaining = if (progress > 0 && status$running && !build$stopped) elapsed * (1 - progress) / progress else NA_real_
	if (nzchar(status$error)){
		warning("The build failed: ", status$error, call. = FALSE)
	} else if (verbose){
		cat(num_samples_completed, " / ", num_samples, " draws after the burn-in, ", round(100 * progress, 1), if (length(share) == 1) "% of the iterations in " else "% of the work in ", duration_text(elapsed),
			if (build$stopped) if (status$running) " (stopping)" else " (stopped)" else if (!status$running) " (done)", ".\n", sep = "")
		if (!is.na(remaining)){
			cat("Estimated time until completion: ", duration_text(remaining), ".\n", sep = "")
		}
	}
	invisible(list(iterations = if (is.null(build$models)) status$iterations else iterations, num_iterations = status$num_iterations, num_samples_completed = num_samples_completed, progress = progress,
		done = !status$running, stopped = build$stopped, time_elapsed_in_min = elapsed, time_remaining_estimate = remaining,
		cross_validated = status$cross_validated)[c(1 : 8, if (!is.null(status$cross_validated)) 9)])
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
		stop(if (nzchar(result$nothing)) result$nothing else "The build was stopped before the burn-in was over, so there are no draws to make a model of.",
			call. = FALSE)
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
