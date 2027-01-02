##variable selection procedures from Bleich et al. (2014)
#' Perform Variable Selection using Three Threshold-based Procedures
#'
#' @description
#' Performs variable selection using the three thresholding methods introduced in Bleich et al. (2014).
#'
#' @details
#' See Bleich et al. (2014) for a complete description of the procedures outlined above as well as the corresponding vignette for a brief summary with examples.
#'
#' Every model built to estimate the ``true'' and ``null'' variable inclusion proportions has the \code{interaction_constraints}
#' of \code{bart_machine}. For regression these models are built many at a time, each with one Gibbs chain. For
#' classification and ordinal models each has one chain per core (see
#' \code{\link{set_bart_machine_num_cores}}), whatever \code{num_chains} was for \code{bart_machine}. They always have uniform split probabilities
#' (\code{sparse = FALSE}), whatever the prior of \code{bart_machine}: the sparse prior piles the splits of every model, null ones included, onto a few
#' variables, which raises the cutoffs until hardly anything is selected (before version 2.3.0 the models inherited it).
#'
#' An ordinal model may have \code{linear_covariates} and \code{random_intercepts}. The selection is then among the predictors of the trees only: the other parts
#' are in every model built, and the null models' responses are permuted against them too.
#'
#' A variable is selected if its inclusion proportion on the data is above a cutoff from the \eqn{B} = \code{num_permutations} null models.
#' The Local cutoff is the \eqn{k}-th largest null proportion of the variable itself and the Global Max cutoff the \eqn{k}-th largest of the
#' null models' maxima over all variables, where \eqn{k} is \eqn{\alpha (B + 1)} rounded down. For the Global SE procedure the cutoffs are
#' the mean plus \eqn{C} standard deviations of each variable's null proportions (a standard deviation below the average one of all variables counts as that average,
#' as some variables are almost never split on). \eqn{C} is the \eqn{k}-th largest of the null models' maxima of the standardized proportions, where
#' each null model is standardized by all others and the data, as the data are by the null models. With the defaults, \eqn{k = 5}: at most 4 of the 100 null values can be as large as that of a selected
#' variable. This counts the observed value among the null ones, as a valid permutation test must (Phipson and Smyth 2010): if it is as likely
#' as any of them to be the largest, the second largest and so on, the Local procedure selects a useless variable with probability at
#' most \code{alpha}, and the Global Max and the Global SE procedure select any with probability at most \code{alpha}. (The proportions on the data are averages over \code{num_replicates} models and vary less than those of a single
#' null model, which makes all three procedures more careful.)
#'
#' Bleich et al. (2014) use the \eqn{1 - \alpha} quantile of the null values without counting the observed one, as did this function before version
#' 2.1.0, and standardize the null models by their own mean and standard deviation, as did this function before version 2.2.0. Selections can therefore be smaller than by the article's definition. With \code{num_permutations} below \code{1 / alpha - 1} (19 for
#' \code{alpha = 0.05}) no variable can be selected; there is a warning, and the plots show the
#' cutoffs at their upper edge.
#'
#' How much the procedures find depends on the data, and not always in the expected direction. In the package's calibration study
#' (\code{calibration/inference/var_selection_study.R}, 50 data sets per setting), the Local procedure found all five useful variables of
#' Friedman's function with 250 and with 500 records, but the Global Max procedure found 95\% of them with 250 records and 89\% with 500: with
#' more records the weakest useful variable fell below the global cutoff more often. With small linear effects the global procedures found
#' 30--40\% of the useful variables and in classification 40--65\%, where the Local procedure found 60--90\%. The error rates kept to
#' \code{alpha} in every setting. This is a property of the procedures, not of their implementation (the same procedure run with the models of
#' the package dbarts found the same): the global procedures guard against any false selection, which costs power for weak effects, so the
#' Local procedure is the one to use when weak effects matter.
#'
#' \bold{Not selected does not mean unimportant.} The inclusion proportions of a model sum to 1, and a variable is compared with its own proportion under
#' permuted responses, where all variables share the splits about equally. If a few strong predictors take most of the splits of the data, the
#' proportions of the others fall below that share, however much they matter, and the more the stronger the strong ones are. A factor is judged level by
#' level, and its share is divided among its dummies. Example (\code{calibration/inference/var_selection_strong_predictors.R}): 600 simulated house
#' prices with 8 predictors, of which the area and the distance to the centre are by far the strongest. The neighborhood, a factor whose levels differ by
#' up to 100 (noise standard deviation about 34), was selected in none of 15 data sets, by the Local procedure too and also when it was given as one
#' number or its dummies were added up; without the effects of the two strong predictors it was selected in 13 of 15. Selecting answers the question
#' which variables the trees prefer when they have to compete; it suits many predictors of which few matter.
#'
#' Models built with \code{sparse = TRUE} (see \code{\link{bartMachine}}) offer another way: the share of the posterior samples in which some tree splits on a variable,
#' \code{colMeans(get_var_counts_over_chain(bart_machine) > 0)}, averaged over about 10 models. In the package's simulations with a signal, the variables with a share above 0.5 were as good a selection or better, but without a
#' signal that rule nearly always selected something, while the rules of this function keep to \code{alpha}.
#'
#' Three functions, three questions: \code{\link{investigate_var_importance}} describes how often the trees split on each predictor and tests nothing;
#' \code{\link{var_selection_by_permute}} selects the variables that are split on more often than if nothing mattered; \code{\link{cov_importance_test}}
#' tests whether the response depends on a column, or a whole factor, given the others. To ask whether a column matters, use the last, and for how much,
#' the error of \code{\link{k_fold_cv}} with and without the column.
#'
#' @param bart_machine An object of class ``bartMachine''.
#' @param num_replicates Number of replicates to over over to for the BART model's variable inclusion proportions.
#' @param num_permutations Number of permutations of the response to be made to generate the ``null'' permutation distribution. At least \code{1 / alpha - 1} are needed to select anything.
#' @param num_trees Number of trees to use in the variable selection procedure. As with \cr \code{\link{investigate_var_importance}}, a small number of trees should be used to force variables to compete for entry into the model. Note that this number is used to estimate both the ``true'' and ``null'' variable inclusion proportions.
#' @param alpha Cut-off level for the thresholds.
#' @param plot If TRUE, a plot showing which variables are selected by each of the procedures is generated.
#' @param num_var_plot Number of variables (in order of decreasing variable inclusion proportion) to be plotted.
#' @param bottom_margin A display parameter that adjusts the bottom margin of the graph if labels are clipped. The scale of this parameter is the same as set with \code{par(mar = c(....))} in R.
#'   Higher values allow for more space if the crossed covariate names are long. Note that making this parameter too large will prevent plotting and the plot function in R will throw an error.
#' @param verbose If TRUE, prints progress messages. The default is \code{getOption("bartMachine.verbose", TRUE)}, so \code{options(bartMachine.verbose = FALSE)} silences it for the session (see Quiet mode in \code{\link{bartMachine}}).
#' @param \dots Only accepts the names that arguments had before version 2.1.0, with a warning; they become errors in 4.0.0. Anything else is an error.
#'
#' @return
#' Invisibly, returns a list with the following components:
#' 
#'   \item{important_vars_local_names}{Names of the variables chosen by the Local procedure.}
#'   \item{important_vars_global_max_names}{Names of the variables chosen by the Global Max procedure.}
#'     \item{important_vars_global_se_names}{Names of the variables chosen by the Global SE procedure.}
#'     \item{important_vars_local_col_nums}{Column numbers of the variables chosen by the Local procedure.}
#'   \item{important_vars_global_max_col_nums}{Column numbers of the variables chosen by the Global Max procedure.}
#'     \item{important_vars_global_se_col_nums}{Column numbers of the variables chosen by the Global SE procedure.}
#'     \item{var_true_props_avg}{The variable inclusion proportions for the actual data.}
#'   \item{permute_mat}{The permutation distribution generated by permuting the response vector.}
#'
#' @references
#' J Bleich, A Kapelner, EI George, and ST Jensen. Variable Selection for BART: An Application to
#' Gene Regulation. The Annals of Applied Statistics, 8(3): 1750--1781, 2014. \doi{10.1214/14-AOAS755}
#' 
#' Adam Kapelner, Justin Bleich (2016). bartMachine: Machine Learning
#' with Bayesian Additive Regression Trees. Journal of Statistical
#' Software, 70(4), 1-40. \doi{10.18637/jss.v070.i04}
#'
#' Belinda Phipson, Gordon K. Smyth (2010). Permutation P-values Should Never Be Zero: Calculating Exact P-values When
#' Permutations Are Randomly Drawn. Statistical Applications in Genetics and Molecular Biology, 9(1), Article 39.
#' \doi{10.2202/1544-6115.1585}
#'
#' @seealso
#' \code{\link{var_selection_by_permute_cv}}, \code{\link{investigate_var_importance}}, \code{\link{cov_importance_test}}
#'
#' @author
#' Adam Kapelner
#'
#' @note
#' Although the reference only explores regression settings, this procedure is applicable to regression, classification and ordinal problems.
#' This function is parallelized by the number of cores set in \code{\link{set_bart_machine_num_cores}}.
#'
#' @examples
#' \dontrun{
#' #generate Friedman data
#' set.seed(11)
#' n  = 300
#' p = 20 ##15 useless predictors
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##build BART regression model (not actually used in variable selection)
#' bart_machine = bartMachine(X, y)
#' 
#' #variable selection
#' var_sel = var_selection_by_permute(bart_machine)
#' print(var_sel$important_vars_local_names)
#' print(var_sel$important_vars_global_max_names)
#' }
#' @export
var_selection_by_permute = function(bart_machine, num_replicates = 10, num_permutations = 100, num_trees = 20, alpha = 0.05, plot = TRUE, num_var_plot = Inf, bottom_margin = 10, verbose = getOption("bartMachine.verbose", TRUE), ...){
  accept_old_names(list(...))	
  assert_class(bart_machine, "bartMachine")
  assert_int(num_replicates, lower = 1)
  assert_int(num_permutations, lower = 1)
  assert_int(num_trees, lower = 1)
  assert_number(alpha, lower = 0, upper = 1)
  assert_flag(plot)
  assert_number(num_var_plot, lower = 1)
  assert_number(bottom_margin, lower = 0)
  assert_flag(verbose)

	check_model(bart_machine)
	stop_if_sampler_additions(bart_machine, "var_selection_by_permute", ordinal_ok = TRUE)
	need_training_data(bart_machine, "var_selection_by_permute()")
	warn_if_too_few_permutations(num_permutations, alpha)

	features = bart_machine$training_data_features_with_missing_features
	#the engine builds all num_replicates + num_permutations models
	props = if (bart_machine$pred_type == "ordinal") permuted_inclusion_ordinal(bart_machine, permutation_settings(bart_machine, num_trees),
			num_replicates, num_permutations, verbose) else bart_permuted_inclusion_cpp(training_predictors(bart_machine), engine_response(bart_machine),
			permutation_settings(bart_machine, num_trees), prior_variance_settings(bart_machine),
			as.integer(num_replicates), as.integer(num_permutations), as.integer(bart_machine_num_cores()), verbose)
	if (verbose){
		cat("\n")
	}
	#row 1 holds the average proportions on the data, the others those on permuted responses
	selection = bart_select_variables_cpp(props, alpha)
	high_to_low = order(props[1, ], decreasing = TRUE)
	var_true_props_avg = setNames(props[1, high_to_low], features[high_to_low])
	permute_mat = props[-1, high_to_low, drop = FALSE]
	colnames(permute_mat) = names(var_true_props_avg)
	pointwise_cutoffs = selection$local_cutoff[high_to_low]
	max_cut = selection$global_max_cutoff
	perm_mean = selection$permuted_mean[high_to_low]
	perm_se = pmax(selection$permuted_se[high_to_low], selection$se_floor)
	cover_constant = selection$global_se_constant

	if (plot){
		if (is.infinite(num_var_plot) || num_var_plot > bart_machine$p){
			num_var_plot = bart_machine$p
		}
		non_zero_idx = which(var_true_props_avg > 0)
		if (length(non_zero_idx) < length(var_true_props_avg)) {
			warning(paste(length(which(var_true_props_avg == 0)), "covariates with inclusion proportions of 0 omitted from plots."))
		}
		if (length(non_zero_idx) > 0){
			non_zero_idx = non_zero_idx[seq_len(min(num_var_plot, length(non_zero_idx)))]
			plot_df = data.frame(
				index = seq_len(length(non_zero_idx)),
				variable = names(var_true_props_avg)[non_zero_idx],
				prop = as.numeric(var_true_props_avg[non_zero_idx]),
				pointwise_cutoff = as.numeric(pointwise_cutoffs[non_zero_idx]),
				perm_mean = as.numeric(perm_mean[non_zero_idx]),
				perm_se = as.numeric(perm_se[non_zero_idx])
			)
			#the engine's selections, numbered by the columns of the plot
			col_nums = high_to_low[non_zero_idx] - 1
			plot_df$pointwise_selected = col_nums %in% selection$local
			#an infinite constant (too few permutations) times a standard error of 0 is not a number
			plot_df$simul_threshold = if (is.finite(cover_constant)) plot_df$perm_mean + cover_constant * plot_df$perm_se else Inf
			plot_df$simul_marker = ifelse(
				col_nums %in% selection$global_max,
				"global_max",
				ifelse(col_nums %in% selection$global_se, "global_se", "none")
			)

			#infinite cutoffs are drawn up to the top of the plot
			y_values = c(plot_df$prop, plot_df$pointwise_cutoff, plot_df$simul_threshold, max_cut * 1.1)
			y_max = max(y_values[is.finite(y_values)])
			margin_cfg = ggplot2::margin(t = 5.5, r = 5.5, b = bottom_margin, l = 5.5)

			local_plot = ggplot2::ggplot(plot_df, ggplot2::aes(x = index, y = prop)) +
				ggplot2::geom_segment(
					ggplot2::aes(xend = index, y = 0, yend = pointwise_cutoff),
					color = "forestgreen"
				) +
				ggplot2::geom_point(ggplot2::aes(shape = pointwise_selected)) +
				ggplot2::scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1)) +
				ggplot2::scale_x_continuous(breaks = plot_df$index, labels = plot_df$variable) +
				ggplot2::scale_y_continuous(limits = c(0, y_max)) +
				ggplot2::labs(title = "Local Procedure", y = "proportion included", x = NULL) +
				ggplot2::theme_minimal() +
				ggplot2::theme(
					legend.position = "none",
					axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5),
					plot.margin = margin_cfg
				)

			simul_plot = ggplot2::ggplot(plot_df, ggplot2::aes(x = index, y = prop)) +
				ggplot2::geom_segment(
					ggplot2::aes(xend = index, y = 0, yend = simul_threshold),
					color = "blue"
				) +
				ggplot2::geom_hline(yintercept = max_cut, color = "red") +
				ggplot2::geom_point(ggplot2::aes(shape = simul_marker)) +
				ggplot2::scale_shape_manual(values = c(global_max = 16, global_se = 8, none = 1)) +
				ggplot2::scale_x_continuous(breaks = plot_df$index, labels = plot_df$variable) +
				ggplot2::scale_y_continuous(limits = c(0, y_max)) +
				ggplot2::labs(title = "Simul. Max and SE Procedures", y = "proportion included", x = NULL) +
				ggplot2::theme_minimal() +
				ggplot2::theme(
					legend.position = "none",
					axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5),
					plot.margin = margin_cfg
				)

			plot_list = list(local_plot, simul_plot)
			if (verbose){
				grid::grid.newpage()
				grid::pushViewport(grid::viewport(layout = grid::grid.layout(2, 1)))
				for (i in seq_len(length(plot_list))){
					suppressMessages(print(
						plot_list[[i]],
						vp = grid::viewport(layout.pos.row = i, layout.pos.col = 1)
					))
				}
				grid::popViewport()
			}
		}
	}
	
  #return an invisible list
	invisible(list(
		important_vars_local_names = features[selection$local + 1],
		important_vars_global_max_names = features[selection$global_max + 1],
		important_vars_global_se_names = features[selection$global_se + 1],
		important_vars_local_col_nums = selection$local + 1,
		important_vars_global_max_col_nums = selection$global_max + 1,
		important_vars_global_se_col_nums = selection$global_se + 1,
		var_true_props_avg = var_true_props_avg,
		permute_mat = permute_mat
	))
}

##var selection -- choose best method via CV
#' Perform Variable Selection Using Cross-validation Procedure
#'
#' @description
#' Performs variable selection by cross-validating over the three threshold-based procedures outlined in Bleich et al. (2014) and selecting the single procedure that returns the lowest cross-validation error. For regression the error is the out-of-fold squared error (i.e. lowest RMSE); for classification it is the number of out-of-fold misclassifications; for ordinal models it is the ranked probability score of the out-of-fold class probabilities (see \code{loss_function} in \code{\link{bartMachineCV}}), summed over the records.
#'
#' @details
#' See Bleich et al. (2014) for a complete description of the procedures outlined above as well as the corresponding vignette for a brief summary with examples.
#'
#' Every model built has the \code{interaction_constraints} of \code{bart_machine} (see \code{\link{var_selection_by_permute}}).
#' The model of a fold built on the selected variables only keeps the constraints among those variables (a variable not
#' selected is dropped from its constraint, and a constraint with no selected variable is dropped).
#'
#' Where a procedure selects nothing in a fold, the mean of the fold's training responses predicts (classification: the more frequent class; ordinal models: the
#' shares of the levels). The \code{linear_covariates} and \code{random_intercepts} of an ordinal model are kept in every model, also in that of a procedure that selects nothing.
#'
#' The cutoffs are those of \code{\link{var_selection_by_permute}}, so with \code{num_permutations} below \code{1 / alpha - 1} (19 for
#' \code{alpha = 0.05}) no variable can be selected, and there is a warning. A variable that is not selected can matter (see there).
#' @param bart_machine An object of class ``bartMachine''.
#' @param k_folds Number of folds to be used in cross-validation.
#' @param folds_vec An integer vector of indices specifying which fold each observation belongs to.
#' @param num_replicates Number of replicates to over over to for the BART model's variable inclusion proportions.
#' @param num_permutations Number of permutations of the response to be made to generate the ``null'' permutation distribution. At least \code{1 / alpha - 1} are needed to select anything.
#' @param num_trees Number of trees to use in the variable selection procedure. As with \cr \code{\link{investigate_var_importance}}, a small number of trees should be used to force variables to compete for entry into the model. Note that this number is used to estimate both the ``true'' and ``null'' variable inclusion proportions.
#' @param alpha Cut-off level for the thresholds.
#' @param num_trees_final Number of trees to use for prediction on the hold-out portion of each fold. Once variables have been selected using the training portion of each fold, a new model is built using only those variables with \code{num_trees_final} trees in the sum-of-trees model. Forecasts for the holdout sample are made using this model. A larger number of trees is recommended to exploit the full forecasting power of BART.
#' @param verbose If TRUE, prints progress messages. The default is \code{getOption("bartMachine.verbose", TRUE)}, so \code{options(bartMachine.verbose = FALSE)} silences it for the session (see Quiet mode in \code{\link{bartMachine}}).
#' @param \dots Only accepts the names that arguments had before version 2.1.0, with a warning; they become errors in 4.0.0. Anything else is an error.
#'
#' @return
#' Returns a list with the following components:
#' 
#'   \item{best_method}{The name of the best variable selection procedure, as chosen via cross-validation.}
#'   \item{important_vars_cv}{The variables chosen by the \code{best_method} above.}
#'
#' @references
#' J Bleich, A Kapelner, EI George, and ST Jensen. Variable Selection for BART: An Application to
#' Gene Regulation. The Annals of Applied Statistics, 8(3): 1750--1781, 2014. \doi{10.1214/14-AOAS755}
#' 
#' Adam Kapelner, Justin Bleich (2016). bartMachine: Machine Learning
#' with Bayesian Additive Regression Trees. Journal of Statistical
#' Software, 70(4), 1-40. \doi{10.18637/jss.v070.i04}
#'
#' @seealso
#' \code{\link{var_selection_by_permute}}, \code{\link{investigate_var_importance}}
#'
#' @author
#' Adam Kapelner
#'
#' @note
#' This function can have substantial run-time. Both regression and classification models are supported.
#' This function is parallelized by the number of cores set in \code{\link{set_bart_machine_num_cores}}.
#'
#' @examples
#' \dontrun{
#' #generate Friedman data
#' set.seed(11)
#' n  = 150
#' p = 100 ##95 useless predictors
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##build BART regression model (not actually used in variable selection)
#' bart_machine = bartMachine(X, y)
#' 
#' #variable selection via cross-validation
#' var_sel_cv = var_selection_by_permute_cv(bart_machine, k_folds = 3)
#' print(var_sel_cv$best_method)
#' print(var_sel_cv$important_vars_cv)
#' }
#' @export
var_selection_by_permute_cv = function(bart_machine, k_folds = 5, folds_vec = NULL, num_replicates = 5, num_permutations = 100, num_trees = 20, alpha = 0.05, num_trees_final = 50, verbose = getOption("bartMachine.verbose", TRUE), ...){
  accept_old_names(list(...))
  assert_class(bart_machine, "bartMachine")
  assert_number(k_folds, lower = 2) # Inf ok
  assert_integerish(folds_vec, null.ok = TRUE)
  assert_int(num_replicates, lower = 1)
  assert_int(num_permutations, lower = 1)
  assert_int(num_trees, lower = 1)
  assert_number(alpha, lower = 0, upper = 1)
  assert_int(num_trees_final, lower = 1)
  assert_flag(verbose)

	check_model(bart_machine)
	stop_if_sampler_additions(bart_machine, "var_selection_by_permute_cv", ordinal_ok = TRUE)
	need_training_data(bart_machine, "var_selection_by_permute_cv()")
	warn_if_too_few_permutations(num_permutations, alpha)
	
	n = bart_machine$n
	if (k_folds == Inf){ #leave-one-out
		k_folds = n
	}
	if (!is.null(folds_vec) & !inherits(folds_vec, "integer")){
		stop("folds_vec must give the fold of each row: a vector of integers, one per row of X.", call. = FALSE)  
	}
	folds_vec = check_or_draw_folds(folds_vec, k_folds, n, bart_machine$seed)
	folds = sort(unique(folds_vec))

	#In every fold the engine selects variables on the training records with each of the three rules, builds a model of the selected
	#ones and records its error on the held-out records: the squared error or, for classification, the number of mistakes, for ordinal
	#models the ranked probability score. If a rule selects nothing, the mean (the more frequent class, the shares of the levels) of the
	#training records predicts.
	if (verbose){
		cat("cross-validation of the selection rules in", length(folds), "folds\n")
	}
	settings_permuted = permutation_settings(bart_machine, num_trees)
	settings_final = refit_settings(bart_machine, num_trees = num_trees_final)
	error_by_method = if (bart_machine$pred_type == "ordinal") cross_validate_selection_ordinal(bart_machine, settings_permuted, settings_final,
			match(folds_vec, folds), length(folds), num_replicates, num_permutations, alpha, verbose) else
		bart_cross_validate_selection_cpp(training_predictors(bart_machine), engine_response(bart_machine), settings_permuted, settings_final,
			prior_variance_settings(bart_machine), match(folds_vec, folds), length(folds), as.integer(num_replicates),
			as.integer(num_permutations), alpha, bart_machine$prob_rule_class, as.integer(bart_machine_num_cores()), verbose)
	methods = c("important_vars_local_names", "important_vars_global_max_names", "important_vars_global_se_names")
	best_method = methods[which.min(engine_col_sums(error_by_method))]

	#now (finally) do var selection on the entire data and then return the vars from the best method found via cross-validation
	if (verbose){
		cat("\nfinal\n")
	}
	#(the user has already been warned about too few permutations)
	selected = suppressWarnings(var_selection_by_permute(bart_machine, num_permutations = num_permutations, num_trees = num_trees,
			num_replicates = num_replicates, alpha = alpha, plot = FALSE, verbose = verbose), classes = "bartMachine_too_few_permutations")
	list(best_method = best_method, important_vars_cv = sort(selected[[best_method]]))
}

#An observed proportion larger than all of the null ones has the p-value 1 / (num_permutations + 1). If that is above alpha, nothing can be selected.
#The small number is for a whole 1 / alpha that rounding leaves just above it, as in the engine.
warn_if_too_few_permutations = function(num_permutations, alpha){
	if (alpha * (num_permutations + 1) + 1e-8 < 1){
		advice = if (alpha > 0) paste0("use at least ", format(ceiling(1 / alpha - 1e-6) - 1, scientific = FALSE), " permutations") else "use a larger alpha"
		warning(warningCondition(paste0("no variable can be selected with num_permutations = ", num_permutations, " and alpha = ", alpha, ": ", advice, "."),
				class = "bartMachine_too_few_permutations", call = NULL))
	}
}
