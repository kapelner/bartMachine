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
	bart_background_start_cpp(x, y, settings, augment, num_cores, in_sample, convergence_rows(nrow(x)))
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
##relative to all of them; watched: whether the draws so far can be seen (start_in_background())
new_background_build = function(id, num_burn_in, num_samples, num_chains, thin, complete, models = NULL, work = rep(1, max(1, length(models))),
		counted = seq_along(work), cross_validation_work = NULL, watched = FALSE){
	if (is.list(id)){ #from plan_of_build()
		return(list(inputs = id, complete = complete))
	}
	build = new.env(parent = emptyenv())
	build$id = id
	build$watched = watched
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

##private: calls a routine of the engine that cross-validates. template: the model whose settings and additions the last one has too, but for those that are tried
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
	step$plans[[step$at]] = list(routine = routine, args = args, settings = template$engine_settings,
		augment = if (!is.null(template$additions)) ordinal_parts(template))
	step$prob_rule_class = template$prob_rule_class
	#any valid result, to see how it goes on
	switch(routine,
		bart_cross_validate_cpp = structure(matrix(0.5, nrow(args$x), nrow(args$grid)), ln_density = if (args$density) matrix(0, nrow(args$x), nrow(args$grid))),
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
	chosen = step$plans[[step$result$chosen]]
	settings = chosen$settings
	tried = c("num_trees", "k", "alpha", if (!settings$classification) c("nu", "chisq_quantile"))
	settings[tried] = step$result$setting[tried]
	if (!identical(settings, plan$inputs$settings) || !identical(chosen$augment, plan$inputs$augment)){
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
	#the folds are drawn only once, and a model has a chain per core if num_chains is not given
	drawn = step$plans[[1]]$args[[if (multiclass) "folds" else "fold"]]
	if (is.null(arguments$folds_vec)){
		arguments$folds_vec = drawn
	}
	num_cores = bart_machine_num_cores()
	n = nrow(step$final$x)
	loss = if (is.null(arguments$loss_function)) (if (is.null(step$final$augment$num_levels)) "Brier" else "RPS") else arguments$loss_function
	if (!step$final$settings$classification){
		first = step$plans[[1]]$args #the loss that build_bart_machine_cv() settled on: a grid has the densities if it is theirs, a search is given it
		loss = if (isTRUE(first$density) || identical(first$loss, "log_density")) "log_density" else "rmse"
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

##private: the convergence of the draws after the burn-in so far, for bart_machine_progress(); NULL for a kind of model that does not show its draws
background_convergence = function(build, done){
	seen = build$convergence #of the complete model
	if (is.null(seen)){
		#after bart_machine_wait() the engine's draws are gone, but the model has them
		seen = if (is.null(build$model)) bart_background_convergence_cpp(build$id, as.integer(bart_machine_num_cores())) else convergence_of_model(build$model)
		if (is.null(seen)){
			return(NULL)
		}
		if (done){
			build$convergence = seen
		}
	}
	reason = switch(seen$state,
		known = if (is.na(seen$f[["rhat"]])) "the draws do not vary" else NA_character_,
		"too few" = "too few draws after the burn-in",
		behind = paste("chain", seen$behind, "has far fewer draws than another"))
	quantities = rbind("f(x)" = seen$f, "sigma^2" = seen$sigsq)
	list(diagnostics = data.frame(quantity = rownames(quantities), quantities, row.names = NULL), num_rows = seen$num_rows, num_chains = seen$num_chains,
		num_draws_per_chain = seen$num_draws, every = seen$every, reason = reason,
		sampling_error = if (seen$response != "ordinal") sampling_error_stats(seen$sampling_error, seen$num_chains, seen$response == "censored", if (seen$state == "known") NA_character_ else reason))
}

##private: the same from a complete model, in the form of bart_background_convergence_cpp()
convergence_of_model = function(bart_machine){
	rows = convergence_rows(bart_machine$n)
	layout = kept_draws_chain_layout(bart_machine)
	found = keeping_prediction_cache(diagnose_f(bart_machine, rows, layout, sampling_error = TRUE))
	stats = found$stats
	extreme = function(v, f) if (all(is.na(v))) NA_real_ else f(v, na.rm = TRUE)
	has_sigsq = bart_machine$pred_type == "regression" && !isTRUE(bart_machine$additions$heteroskedastic)
	list(state = if (layout$length < 4) "too few" else "known", num_chains = length(layout$chains), num_draws = layout$length, every = 1L, num_rows = length(rows),
		f = c(rhat = extreme(stats[, 1], max), ess_bulk = extreme(stats[, 2], min), ess_tail = extreme(stats[, 3], min)),
		sigsq = if (has_sigsq) convergence_stats(get_sigsqs_by_chain(bart_machine)), sampling_error = found$sampling_error,
		response = if (bart_machine$pred_type == "ordinal") "ordinal" else if (has_censored_response(bart_machine)) "censored" else "")
}

##private: the line of it, without its end. It judges nothing: a limit for R-hat would look like a rule for when to stop
background_convergence_line = function(convergence){
	if (!is.na(convergence$reason)){
		return(paste0("Split R-hat: not known (", convergence$reason, ")"))
	}
	d = convergence$diagnostics
	paste0("Split R-hat (ESS): ", paste0(d$quantity, " ", fmt_num(d$rhat, 3), " (", fmt_num(d$ess_bulk, 0), ")", collapse = ", "), "; ",
		if (convergence$num_chains == 1) "the halves of 1 chain" else paste(convergence$num_chains, "chains"), " of ", convergence$num_draws_per_chain, " draws",
		if (convergence$every > 1) paste0(", 1 of every ", convergence$every, " used"))
}

##private: the draws of every iteration so far, burn-in included, with a row per iteration and chain
background_draws = function(build){
	if (is.null(build$model)){
		draws = bart_background_draws_cpp(build$id)
		return(if (!is.null(draws)) as.data.frame(draws))
	}
	fit = build$model$fit
	draws = data.frame(chain = as.vector(col(fit$num_leaves)), iteration = as.vector(row(fit$num_leaves)) - 1L)
	if (build$model$pred_type == "regression" && !isTRUE(build$model$additions$heteroskedastic)){
		draws$sigsq = as.vector(fit$sigsqs)
	}
	draws$num_leaves = as.vector(fit$num_leaves)
	draws
}

#' Models built in the background
#'
#' With \code{wait = FALSE}, \code{\link{bartMachine}}, \code{build_bart_machine} and the other functions that build models return at once and the Gibbs chains run in the
#' background, while R is free for other work. \code{bart_machine_progress} tells how far they are and how well they agree so far, \code{bart_machine_watch} plots
#' their draws until they are done, \code{bart_machine_stop} ends them early and \code{bart_machine_wait} waits for the end and returns the model.
#'
#' What \code{bartMachine(..., wait = FALSE)} returns is not yet a model: it has no predictions before \code{bart_machine_wait} made the model of it, as in
#' \code{bart_machine = bart_machine_wait(build)}. With a \code{seed} this is the same model as with \code{wait = TRUE}. The chains use as many
#' threads as \code{\link{set_bart_machine_num_cores}} set when the build began, so other work at the same time shares the cores with them. A build ends with the
#' R session, or when nothing refers to it any more, and cannot be saved; the model can.
#'
#' @section Convergence while the model is built:
#' \code{bart_machine_progress} gives the split \eqn{\hat{R}}{R-hat} and the effective sample sizes (ESS) of \code{\link{bart_machine_convergence_diagnostics}}, of the draws
#' made after the burn-in so far, using the same number of draws from every chain. For \eqn{f(x)} these are the largest \eqn{\hat{R}}{R-hat} and the smallest ESS of 50
#' evenly spaced training rows, the same rows as in \code{\link{summary.bartMachine}}: when the build is done, the \eqn{\hat{R}}{R-hat} is the one that \code{summary}
#' reports. (\code{summary} has none for ordinal models, whose \eqn{f(x)} is on the latent scale here.) For \eqn{\sigma^2} they are given if the model has a single one: not for
#' classification and ordinal models, nor with \code{heteroskedastic = TRUE}. With \code{quantile} and \code{nonparametric_errors} it is the variance of the errors. All are
#' \code{NA}, with the reason, while a chain has fewer than 20 draws or less than half as many as another, as when it still waits for a free core. While the chains run, at most 20,000 draws in all, evenly
#' spaced, are compared, so that a look does not take long; the ESS is that of these draws. Once they are done, all are.
#'
#' The message has the \eqn{\hat{R}}{R-hat} and, in parentheses, the bulk ESS.
#'
#' They only inform, and nothing stops by itself. A small \eqn{\hat{R}}{R-hat} does not prove that the chains have converged, and a large one does not mean that the model
#' predicts badly. In a study of the package (calibration/auto_burn_in/ in its repository), rules that ended the burn-in by the convergence of the chains hardly ever ended it except where the
#' chains were already good after the default 250 iterations. Where they never did, the longer burn-in made the predictions worse for one function and better for another,
#' which \eqn{\hat{R}}{R-hat} did not tell apart. To stop when \eqn{\hat{R}}{R-hat} looks good is optional stopping: the \eqn{\hat{R}}{R-hat} of the stopped
#' model is then too optimistic.
#'
#' @section Sampling error while the model is built:
#' The last line of the message is the sampling error of the mean prediction so far, as a share of the variance of \eqn{y}, of all draws after the burn-in, the same number from every
#' chain. When the build is done it is the one of \code{\link{summary.bartMachine}}, which explains it: it falls as chains or draws are added, and is not a sign of
#' convergence, as it does not see what is left of the burn-in. It needs two chains or more. Ordinal models have none.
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
#' @param convergence Whether to calculate the convergence and the sampling error. The default is \code{TRUE}. It takes a second or two when there are many draws
#'   and, like \code{\link{summary.bartMachine}}, longer once a build with many more than 20,000 is done.
#' @param draws Whether to return the draws so far too, for your own plots. The default is \code{FALSE}.
#' @param time_delay_in_seconds The time between two plots. The default is \code{5} seconds and the minimum 0.1. \code{NULL} plots once and returns.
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
#'   With \code{convergence = TRUE} also \code{convergence} (\code{NULL} for a kind of model that does
#'   not show its draws), a list with \code{diagnostics} (a data frame with the columns \code{quantity}, \code{rhat}, \code{ess_bulk} and \code{ess_tail}), \code{num_rows} (of
#'   the training data, for \eqn{f(x)}), \code{num_chains} and \code{num_draws_per_chain} (what was compared), \code{every} (if more than 1, only 1 of every so many of these draws was used) and \code{reason} (why there are no numbers, else \code{NA}),
#'   and \code{sampling_error}, that of the mean prediction as a share of the variance of \eqn{y} (absent for ordinal models).
#'   With \code{draws = TRUE} also \code{draws}, a data frame with a row for every iteration of every chain so far, the burn-in included: \code{chain}, \code{iteration} (0
#'   is the start), \code{sigsq} (if the model has a single \eqn{\sigma^2}) and \code{num_leaves}, the number of leaves of all trees.
#'
#'   \code{bart_machine_watch}: the same list with the draws, invisibly, as of the last plot. It plots \eqn{\sigma^2}, or the number of leaves if there is no single \eqn{\sigma^2}, of
#'   every chain by iteration, and renews the plot and the message until the build has ended. Interrupting it ends the watching, not the build.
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
#' bart_machine_watch(build, time_delay_in_seconds = 1) #interrupt it when you have seen enough
#' bart_machine_stop(build) #enough: use the draws that there are
#' bart_machine = bart_machine_wait(build)
#' summary(bart_machine)
#' }
#' @rdname bart_machine_progress
#' @export
bart_machine_progress = function(build, verbose = getOption("bartMachine.verbose", TRUE), convergence = TRUE, draws = FALSE){
	assert_build(build)
	assert_flag(verbose)
	assert_flag(convergence)
	assert_flag(draws)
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
	kept = colSums(pmax((iterations[, build$counted, drop = FALSE] + 1 - build$num_burn_in) %/% build$thin, 0)) #same bits: sums of whole numbers, exact
	num_samples_completed = min(num_samples, kept)
	elapsed = status$seconds / 60
	remaining = if (progress > 0 && status$running && !build$stopped) elapsed * (1 - progress) / progress else NA_real_
	result = list(iterations = if (is.null(build$models)) status$iterations else iterations, num_iterations = status$num_iterations, num_samples_completed = num_samples_completed, progress = progress,
		done = !status$running, stopped = build$stopped, time_elapsed_in_min = elapsed, time_remaining_estimate = remaining)
	if (!is.null(status$cross_validated)){
		result$cross_validated = status$cross_validated
	}
	if (draws && build$watched){ #first, as the other takes its time
		result$draws = background_draws(build)
	}
	if (convergence && build$watched){
		seen = background_convergence(build, done = !status$running)
		sampling_error = seen$sampling_error #apart from the convergence, of which it is no sign
		result$convergence = seen[names(seen) != "sampling_error"]
		result$sampling_error = sampling_error$value
	}
	if (nzchar(status$error)){
		warning("The build failed: ", status$error, call. = FALSE)
	} else if (verbose){
		cat(num_samples_completed, " / ", num_samples, " draws after the burn-in, ", round(100 * progress, 1), if (length(share) == 1) "% of the iterations in " else "% of the work in ", duration_text(elapsed),
			if (build$stopped) if (status$running) " (stopping)" else " (stopped)" else if (!status$running) " (done)", ".\n", sep = "")
		if (!is.na(remaining)){
			cat("Estimated time until completion: ", duration_text(remaining), ".\n", sep = "")
		}
		if (!is.null(result$convergence)){
			cat(background_convergence_line(result$convergence), ".\n", sep = "")
			if (!is.null(sampling_error)){
				cat(sub("^s", "S", sampling_error_line(sampling_error)), ".\n", sep = "")
			}
		}
	}
	invisible(result)
}

##private: the plot of bart_machine_watch(): at most max_points of every chain
plot_background_draws = function(draws, num_burn_in, convergence, max_points = 1000){
	quantity = if (is.null(draws$sigsq)) "num_leaves" else "sigsq"
	last = max(draws$iteration)
	draws = draws[draws$iteration %% ceiling((last + 1) / max_points) == 0, ]
	plot_df = data.frame(iter = draws$iteration, value = draws[[quantity]], chain = factor(draws$chain))
	p = ggplot2::ggplot(plot_df, ggplot2::aes(x = iter, y = value, color = chain)) +
		ggplot2::geom_line(alpha = 0.7, linewidth = 0.3) +
		ggplot2::coord_cartesian(ylim = quantile(plot_df$value, c(0.01, 0.99), names = FALSE)) + #the start is far off
		ggplot2::labs(
			title = if (quantity == "sigsq") "Sigsq by MCMC Iteration" else "Number of Leaves by MCMC Iteration",
			subtitle = if (!is.null(convergence)) paste(strwrap(background_convergence_line(convergence), 90), collapse = "\n"),
			x = "MCMC Iteration (gray line: the end of the burn-in)",
			y = if (quantity == "sigsq") "Sigsq" else "Number of leaves of all trees",
			color = "Chain"
		)
	if (last >= num_burn_in){
		p = p + ggplot2::geom_vline(xintercept = num_burn_in, color = "gray")
	}
	p
}

#' @rdname bart_machine_progress
#' @export
bart_machine_watch = function(build, time_delay_in_seconds = 5, verbose = getOption("bartMachine.verbose", TRUE)){
	assert_build(build)
	assert_number(time_delay_in_seconds, lower = 0.1, finite = TRUE, null.ok = TRUE)
	assert_flag(verbose)
	repeat {
		progress = bart_machine_progress(build, verbose = verbose, draws = TRUE)
		if (is.null(progress$draws)){
			stop("There is nothing to plot: this kind of model does not show its draws while it is built.", call. = FALSE)
		}
		if (nrow(progress$draws) > 0){
			print(plot_background_draws(progress$draws, build$num_burn_in, progress$convergence))
		}
		if (progress$done || is.null(time_delay_in_seconds)){
			break
		}
		Sys.sleep(time_delay_in_seconds)
	}
	invisible(progress)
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
