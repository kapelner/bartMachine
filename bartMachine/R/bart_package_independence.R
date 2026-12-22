#' Tests of Independent Noise
#'
#' @description
#' BART, like most regression models, assumes that the noise of different rows is independent. Whether it is cannot be tested without a
#' structure along which rows could be dependent, which only the user knows: an \code{order} (rows measured in time, or in a sequence),
#' \code{groups} (rows that share something unmeasured: repeated measures of a person, students of one school, a batch, a site, a family)
#' or \code{coordinates} (rows near each other in space). \code{check_assumption_independence} runs every test that the structures given allow, on the
#' residuals of a regression model:
#' \describe{
#'   \item{\code{"ljung_box"}}{(order) The Ljung-Box test of autocorrelation of the residuals in order, at lags 1 to \code{max_lag}:
#'     \eqn{Q = n(n+2)\sum_k r_k^2/(n-k)}, \eqn{\chi^2_{max\_lag}}.}
#'   \item{\code{"durbin_watson"}}{(order) The Durbin-Watson statistic \eqn{\sum(e_t - e_{t-1})^2/\sum e_t^2}, near 2 for independent
#'     residuals, with a two-sided permutation \eqn{p}-value.}
#'   \item{\code{"groups"}}{(groups) Whether residuals of one group are more alike than residuals of different groups: the statistic is the
#'     intraclass correlation of the residuals (one-way ANOVA estimate), the \eqn{p}-value that of a permutation test of their
#'     between-group sum of squares.}
#'   \item{\code{"morans_i"}}{(coordinates) Moran's I of the residuals on symmetric \code{k_neighbors}-nearest-neighbour weights
#'     (Euclidean distance on the coordinates as given: scale them first if their units differ), with a one-sided permutation
#'     \eqn{p}-value.}
#'   \item{\code{"bart_order"}, \code{"bart_groups"}, \code{"bart_coordinates"}}{A BART model of the residuals on the structure (the order's
#'     values, the group as a factor, the coordinates), compared by its pseudo-\eqn{R^2} with the same model fitted to permuted residuals
#'     (\code{\link{cov_importance_test}} without covariates). It finds dependence of any shape: a drift in time, groups whose means differ,
#'     a smooth surface in space.}
#' }
#'
#' @details
#' The permutation tests are exact under independence, since the residuals are then exchangeable along any structure. The tests use the
#' model's in-sample residuals, as \code{\link{check_assumption_homoskedasticity}} does (out-of-fold residuals make such tests reject too often).
#' The calibration of the tests is in \code{calibration/independence/} in the repository.
#'
#' What to do if a test rejects: for groups, refit with \code{random_intercepts} (\code{\link{bartMachine}}); for an order or coordinates,
#' add the time or the coordinates as predictors, so that the model can follow the drift or the surface. bartMachine has no model of
#' autocorrelated noise.
#'
#' @param bart_machine A regression model of class ``bartMachine'' that has its training data and in-sample predictions.
#' @param order The order of the rows: a numeric vector with a value per training row (a time, a sequence number), or the name of a column of
#'   the training data. Rows are sorted by it (ties keep their training order).
#' @param groups The group of each row: a vector with a value per training row, or the name of a column of the training data.
#' @param coordinates The coordinates of the rows: a numeric matrix or data frame with a row per training row, or names of numeric columns of
#'   the training data.
#' @param tests The tests to run; by default every one that the structures given allow.
#' @param max_lag For \code{"ljung_box"}: the largest lag. By default the smaller of 10 and a fifth of the number of rows.
#' @param k_neighbors For \code{"morans_i"}: the number of nearest neighbours of each row.
#' @param num_permutations The permutations of the Durbin-Watson, group and Moran's I tests (cheap).
#' @param bart_permutations The permuted fits of each BART test.
#' @param num_trees The trees of the BART models of the residuals.
#' @param seed The seed of the permutations and of the BART tests; \code{NULL} draws one from \proglang{R}'s random number generator.
#'
#' @return A data frame with a row per test and the columns \code{test}, \code{structure} (\code{"order"}, \code{"groups"} or
#'   \code{"coordinates"}), \code{statistic}, \code{df} (\code{NA} but for Ljung-Box), \code{p_value} and \code{n}, with the attribute
#'   \code{"residuals"}. A small \code{p_value} is evidence that the noise is not independent along that structure.
#'
#' @references
#' Ljung GM, Box GEP (1978). On a Measure of Lack of Fit in Time Series Models. \emph{Biometrika}, 65(2), 297--303.
#' \doi{10.1093/biomet/65.2.297}
#'
#' Durbin J, Watson GS (1950). Testing for Serial Correlation in Least Squares Regression. I. \emph{Biometrika}, 37(3/4), 409--428.
#' \doi{10.2307/2332391}
#'
#' Moran PAP (1950). Notes on Continuous Stochastic Phenomena. \emph{Biometrika}, 37(1/2), 17--23. \doi{10.2307/2332142}
#'
#' @seealso \code{\link{check_assumption_homoskedasticity}}, \code{\link{check_assumption_error_normality}}, \code{\link{bartMachine}}
#'   (\code{random_intercepts})
#' @author Adam Kapelner
#' @examples
#' \dontrun{
#' set.seed(1)
#' school = rep(1 : 30, each = 10)
#' X = data.frame(x1 = runif(300), x2 = runif(300))
#' y = 3 * X$x1 + rnorm(30)[school] + rnorm(300)          #students of one school share a deviation
#' fit = bartMachine(X, y, seed = 1, verbose = FALSE)
#' check_assumption_independence(fit, groups = school, seed = 1)
#' }
#' @export
check_assumption_independence = function(bart_machine, order = NULL, groups = NULL, coordinates = NULL, tests = NULL, max_lag = NULL, k_neighbors = 8,
		num_permutations = 199, bart_permutations = 39, num_trees = 20, seed = NULL){
	assert_class(bart_machine, "bartMachine")
	all_tests = c("ljung_box", "durbin_watson", "bart_order", "groups", "bart_groups", "morans_i", "bart_coordinates")
	assert_subset(tests, all_tests)
	assert_int(max_lag, lower = 1, null.ok = TRUE)
	assert_int(k_neighbors, lower = 1)
	assert_int(num_permutations, lower = 1)
	assert_int(bart_permutations, lower = 1)
	assert_int(num_trees, lower = 1)
	assert_int(seed, null.ok = TRUE)
	check_model(bart_machine)
	if (bart_machine$pred_type != "regression"){
		stop("check_assumption_independence() is for regression models.", call. = FALSE)
	}
	stop_if_sampler_additions(bart_machine, "check_assumption_independence()")
	need_training_data(bart_machine, "check_assumption_independence()")
	if (is.null(bart_machine$y_hat)){
		stop("The model has no in-sample predictions: build it with run_in_sample = TRUE.", call. = FALSE)
	}
	if (is.null(order) && is.null(groups) && is.null(coordinates)){
		stop("Give the structure along which rows could be dependent: order, groups or coordinates (see ?check_assumption_independence).", call. = FALSE)
	}
	n = bart_machine$n
	X = bart_machine$X
	column_or_vector = function(value, what){
		if (is.character(value) && length(value) == 1 && n != 1){
			if (!value %in% names(X)){
				stop(what, " names no column of the training data: \"", value, "\".", call. = FALSE)
			}
			value = X[[value]]
		}
		if (length(value) != n){
			stop(what, " must have a value for each of the ", n, " training rows; it has ", length(value), ".", call. = FALSE)
		}
		if (anyNA(value)){
			stop(what, " must not have missing values.", call. = FALSE)
		}
		value
	}
	if (!is.null(order)){
		order = column_or_vector(order, "order")
		if (!is.numeric(order)){
			stop("order must be numeric (a time or a sequence number).", call. = FALSE)
		}
	}
	if (!is.null(groups)){
		groups = factor(column_or_vector(groups, "groups"))
		if (nlevels(groups) < 2){
			stop("groups must have at least two groups.", call. = FALSE)
		}
	}
	if (!is.null(coordinates)){
		if (is.character(coordinates)){
			absent = setdiff(coordinates, names(X))
			if (length(absent)){
				stop("coordinates names columns that the training data do not have: ", paste(absent, collapse = ", "), ".", call. = FALSE)
			}
			coordinates = X[, coordinates, drop = FALSE]
		}
		coordinates = as.matrix(coordinates)
		if (!is.numeric(coordinates) || nrow(coordinates) != n || anyNA(coordinates)){
			stop("coordinates must be numeric, without missing values, with a row for each of the ", n, " training rows.", call. = FALSE)
		}
		storage.mode(coordinates) = "double"
		if (k_neighbors >= n){
			stop("k_neighbors must be less than the number of rows, ", n, ".", call. = FALSE)
		}
	}
	structure_of = c(ljung_box = "order", durbin_watson = "order", bart_order = "order", groups = "groups", bart_groups = "groups",
		morans_i = "coordinates", bart_coordinates = "coordinates")
	given = c(order = !is.null(order), groups = !is.null(groups), coordinates = !is.null(coordinates))
	if (is.null(tests)){
		tests = all_tests[given[structure_of[all_tests]]]
	} else if (!all(given[structure_of[tests]])){
		missing_structure = unique(structure_of[tests][!given[structure_of[tests]]])
		stop("The tests ", paste(tests[!given[structure_of[tests]]], collapse = ", "), " need ", paste(missing_structure, collapse = " and "), ".",
			call. = FALSE)
	}
	seed = seed_or_from_r(seed)
	e = bart_machine$y - bart_machine$y_hat
	if (is.null(max_lag)){
		max_lag = max(1L, min(10L, as.integer(floor(n / 5))))
	}
	in_order = if (any(c("ljung_box", "durbin_watson") %in% tests)) e[base::order(order, seq_len(n))] else numeric(0)
	group_codes = if ("groups" %in% tests) as.integer(groups) - 1L else integer(0)
	coords = if ("morans_i" %in% tests) coordinates else matrix(numeric(0), nrow = n, ncol = 0)
	engine = bart_independence_cpp(as.numeric(in_order), as.integer(max_lag), as.numeric(e), group_codes, coords, as.integer(k_neighbors),
		as.integer(num_permutations), seed)
	rows = list()
	for (test in intersect(c("ljung_box", "durbin_watson", "groups", "morans_i"), tests)){
		r = engine[[test]]
		rows[[test]] = data.frame(test = test, structure = unname(structure_of[test]), statistic = r[["statistic"]],
			df = if (test == "ljung_box") r[["df"]] else NA_real_, p_value = r[["p_value"]], n = as.integer(r[["n"]]), stringsAsFactors = FALSE)
	}
	bart_data = list(bart_order = data.frame(order = order), bart_groups = data.frame(group = groups),
		bart_coordinates = if (is.null(coordinates)) NULL else as.data.frame(coordinates))
	for (test in intersect(c("bart_order", "bart_groups", "bart_coordinates"), tests)){
		#short chains, one chain: the permuted fits have the same settings, so the test's level does not depend on them or on the threads
		model = build_bart_machine(bart_data[[test]], e, num_trees = num_trees, num_burn_in = 100, num_samples = 200, num_chains = 1,
			seed = seed, verbose = FALSE)
		permuted = cov_importance_test(model, covariates = NULL, num_permutations = bart_permutations, plot = FALSE, verbose = FALSE)
		rows[[test]] = data.frame(test = test, structure = unname(structure_of[test]), statistic = permuted$observed_error_estimate,
			df = NA_real_, p_value = permuted$pval, n = as.integer(n), stringsAsFactors = FALSE)
	}
	out = do.call(rbind, unname(rows[intersect(all_tests, tests)]))
	rownames(out) = NULL
	attr(out, "residuals") = e
	out
}
