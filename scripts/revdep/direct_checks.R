## Run the bartMachine-facing functions of bartMachine's reverse dependencies directly.
##
## Usage: Rscript scripts/revdep/direct_checks.R <out.rds>
##
## Most reverse dependencies never call bartMachine in their own R CMD check (examples in \dontrun, tests gated
## or commented out), so a clean revdepcheck run says little. This script calls, on small seeded data, every
## exported (or, for evalITR, internal) function of those packages that reaches bartMachine, and saves for each
## call: success or the error, the warnings, a structural signature of the result and its numeric parts. Run it
## once with the CRAN bartMachine first on .libPaths() ("old") and once with this checkout ("new"), then compare the
## two files with scripts/revdep/compare_direct.R.
##
## Results are not expected to be numerically identical across versions: 1.4.5 changes seeded draws (corrected
## Metropolis-Hastings ratios, direct normal draws), restores the interval column names (ci_lower_bd, ...) and adds
## deprecation warnings. compare_direct.R therefore compares success, structure and agreement within MCMC noise.
##
## Fits use bartMachine's own settings small enough for CI (20 trees, 100 burn-in, 200 iterations) and one core, so
## a seeded fit runs one chain and does not depend on the machine's core count. Packages that build their own
## bartMachine models (SuperLearner, evalITR, bartMan's permutation nulls) use their own settings, and some of those
## pass no seed: their numeric parts are recorded as "unseeded".

args = commandArgs(trailingOnly = TRUE)
if (length(args) < 1) {
	stop("usage: Rscript direct_checks.R <out.rds>")
}
out_file = args[1]

options(java.parameters = c("-Xmx2g", "--add-modules=jdk.incubator.vector")) #for bartMachine 1.x
options(warn = 1)
suppressPackageStartupMessages(library(bartMachine))
set_bart_machine_num_cores(1)

REVDEPS = c("bartMan", "bartXViz", "condvis2", "evalITR", "MachineShop", "SuperLearner", "tidytreatment", "vivid")
NUM_TREES = 20
NUM_BURN_IN = 100
NUM_ITER = 200
SEED = 1701

cat("bartMachine", as.character(packageVersion("bartMachine")), "from", find.package("bartMachine"), "\n")

## ---- data ----------------------------------------------------------------------------------------------------
set.seed(SEED)
gen_X = function(n, p = 5) {
	X = as.data.frame(matrix(runif(n * p), ncol = p))
	colnames(X) = paste0("x", 1:p)
	X
}
friedman = function(X) {
	10 * sin(pi * X$x1 * X$x2) + 20 * (X$x3 - 0.5)^2 + 10 * X$x4 + 5 * X$x5
}
n_train = 150
n_test = 50
X_train = gen_X(n_train)
X_test = gen_X(n_test)
y_train = friedman(X_train) + rnorm(n_train)
mu_test = friedman(X_test)  #the truth on the held-out set, for judging predictions
d_train = cbind(X_train, y = y_train)
d_test = cbind(X_test, y = mu_test)

#classification: P(y = "yes") is a logistic function of a centered Friedman surface
p_train = plogis((friedman(X_train) - 14) / 3)
p_test = plogis((friedman(X_test) - 14) / 3)
yc_train = factor(ifelse(runif(n_train) < p_train, "yes", "no"), levels = c("yes", "no"))
dc_train = cbind(X_train, y = yc_train)
dc_test = cbind(X_test, y = factor(ifelse(p_test > 0.5, "yes", "no"), levels = c("yes", "no")))

fit_reg = function(X = X_train, y = y_train) {
	bartMachine(X, y, num_trees = NUM_TREES, num_burn_in = NUM_BURN_IN, num_iterations_after_burn_in = NUM_ITER,
		seed = SEED, verbose = FALSE)
}
fit_class = function() {
	bartMachine(X_train, yc_train, num_trees = NUM_TREES, num_burn_in = NUM_BURN_IN,
		num_iterations_after_burn_in = NUM_ITER, seed = SEED, verbose = FALSE)
}

## ---- recording -------------------------------------------------------------------------------------------------
## A structural signature: classes, types, names, column classes and dimensions, descending into plain lists. The
## number of rows of a data frame is left out (tree tables have as many rows as the sampled trees have nodes), and
## so are the internals of a bartMachine object (1.4.5 adds fields) and of plots (only the plot's data columns).
signature = function(x, depth = 0) {
	s = list(class = class(x), type = typeof(x))
	if (inherits(x, "bartMachine") || inherits(x, "jobjRef") || is.environment(x) || is.function(x)) {
		return(s)
	}
	if (inherits(x, "ggplot")) {
		s$data_names = if (is.data.frame(x$data)) sort(names(x$data)) else NULL
		return(s)
	}
	if (is.data.frame(x)) {
		s$names = names(x)
		s$col_classes = unname(vapply(x, function(col) class(col)[1], ""))
		return(s)
	}
	if (!is.null(dim(x))) {
		s$dim = dim(x)
		s$colnames = colnames(x)
	} else if (is.atomic(x)) {
		s$length = length(x)
		if (length(names(x)) <= 50) s$names = names(x)
	}
	if (is.list(x) && !isS4(x)) {
		s$names = names(x)
		if (depth < 3 && length(x) <= 100) {
			s$children = lapply(unclass(x), signature, depth = depth + 1)
		}
	}
	if (isS4(x)) {
		s$slots = methods::slotNames(x)
	}
	s
}

## The numeric parts of a result: NULL, or a named list of list(kind, values, truth, seeded). kind "pred" = predictions on held-out data, judged by
## compare_direct.R for agreement within MCMC noise; "exact" = must be equal; "info" = reported, not judged.
num_part = function(kind, values, truth = NULL, seeded = TRUE) {
	list(kind = kind, values = as.numeric(unlist(values)), truth = if (is.null(truth)) NULL else as.numeric(truth),
		seeded = seeded)
}

results = list()
record = function(pkg, call, expr, numeric = NULL) {
	cat("\n==== ", pkg, ": ", call, "\n", sep = "")
	warns = character()
	t0 = proc.time()[["elapsed"]]
	value = NULL
	err = NULL
	value = withCallingHandlers(
		tryCatch(expr, error = function(e) {err <<- conditionMessage(e); NULL}),
		warning = function(w) {
			warns <<- c(warns, conditionMessage(w))
			invokeRestart("muffleWarning")
		}
	)
	elapsed = proc.time()[["elapsed"]] - t0
	num = NULL
	sig = NULL
	if (is.null(err)) {
		sig = tryCatch(signature(value), error = function(e) list(error = conditionMessage(e)))
		if (!is.null(numeric)) {
			num = tryCatch(numeric(value), error = function(e) list(kind = "error", message = conditionMessage(e)))
			if (!is.null(num$kind)) num = list(value = num)  #a single part
		}
	}
	status = if (is.null(err)) "ok" else "error"
	cat("  -> ", status, if (!is.null(err)) paste0(": ", substr(err, 1, 300)), sprintf(" (%.1fs)", elapsed),
		if (length(warns)) paste0(", ", length(unique(warns)), " warning(s)"), "\n", sep = "")
	if (!is.null(err)) err = substr(err, 1, 2000)  #some packages paste the whole call into their errors
	results[[length(results) + 1]] <<- list(package = pkg, call = call, status = status, error = err,
		warnings = unique(warns), signature = sig, numeric = num, elapsed = elapsed)
	invisible(value)
}
skip = function(pkg, reason) {
	cat("\n==== ", pkg, ": skipped (", reason, ")\n", sep = "")
	results[[length(results) + 1]] <<- list(package = pkg, call = "(all)", status = "skipped", error = reason,
		warnings = character(), signature = NULL, numeric = NULL, elapsed = 0)
}

## ---- baseline: bartMachine itself --------------------------------------------------------------------------------
bm_reg = record("bartMachine", "bartMachine(regression) + predict",
	{m = fit_reg(); list(model = m, pred = predict(m, X_test))},
	function(v) num_part("pred", v$pred, mu_test))$model
bm_class = record("bartMachine", "bartMachine(classification) + predict(type = \"prob\")",
	{m = fit_class(); list(model = m, prob = predict(m, X_test, type = "prob"))},
	function(v) num_part("pred", v$prob, p_test))$model
if (is.null(bm_reg) || is.null(bm_class)) {
	stop("bartMachine itself fails on the test data; nothing else can be checked")
}

#bartMan's tree extraction prints a progress bar on stdout
quietly = function(expr) {
	utils::capture.output(value <- suppressMessages(expr), file = nullfile())
	value
}

have = function(pkg) {
	ok = requireNamespace(pkg, quietly = TRUE)
	if (!ok) skip(pkg, "not installed")
	ok
}

## ---- bartMan -----------------------------------------------------------------------------------------------------
## extractTreeData calls the Java method extractRawNodeInformation directly and reads the tree nodes' Java fields;
## bartDiag uses bart_machine_get_posterior, get_sigsqs and get_var_counts_over_chain; permVimp, permVint and
## localProcedure refit bartMachine (unseeded) on permuted responses.
if (have("bartMan")) {
	trees = record("bartMan", "extractTreeData(regression)",
		quietly(bartMan::extractTreeData(bm_reg, d_train)),
		function(v) num_part("exact", c(v$nTree, v$nMCMC, v$nVar)))
	if (!is.null(trees)) {
		record("bartMan", "vimpBart(trees)", bartMan::vimpBart(trees, type = "prop"),
			function(v) num_part("info", if (is.data.frame(v)) v[vapply(v, is.numeric, TRUE)] else v))
		record("bartMan", "viviBartMatrix(trees, type = \"standard\")",
			bartMan::viviBartMatrix(trees, type = "standard"),
			function(v) num_part("info", v))
		record("bartMan", "treeDepth(trees)", bartMan::treeDepth(trees))
	}
	record("bartMan", "extractTreeData(classification)",
		quietly(bartMan::extractTreeData(bm_class, dc_train)),
		function(v) num_part("exact", c(v$nTree, v$nMCMC, v$nVar)))
	record("bartMan", "bartDiag(regression)", bartMan::bartDiag(bm_reg, data = d_train, response = y_train))
	record("bartMan", "bartDiag(classification)", bartMan::bartDiag(bm_class, data = dc_train, response = yc_train))
	set.seed(SEED)
	record("bartMan", "permVimp", bartMan::permVimp(bm_reg, data = d_train, response = "y", numTreesPerm = 5))
	set.seed(SEED)
	if (!is.null(trees)) {
		record("bartMan", "permVint", quietly(bartMan::permVint(bm_reg, data = d_train, trees = trees, response = "y",
			numTreesPerm = 5)))
	}
	set.seed(SEED)
	record("bartMan", "localProcedure", bartMan::localProcedure(bm_reg, data = d_train, response = "y", numRep = 2,
		numTreesRep = 5))
}

## ---- bartXViz ----------------------------------------------------------------------------------------------------
## Explain.bartMachine predicts with predict(), calls the user's posterior wrapper (bart_machine_get_posterior) and
## re-creates bartMachine's preprocessing from the model's fields; barps fits through its own SL.bartMachine (seeded)
## and reads calc_credible_intervals' columns ci_lower_bd and ci_upper_bd.
if (have("bartXViz")) {
	suppressPackageStartupMessages(library(SuperLearner))  #barps finds SuperLearner's method.NNLS and All by name
	pfun = function(object, newdata) {
		bartMachine::bart_machine_get_posterior(object, newdata)$y_hat_posterior_samples
	}
	set.seed(SEED)
	record("bartXViz", "Explain(bartMachine)",
		bartXViz::Explain(bm_reg, X = X_train, pred_wrapper = pfun, newdata = X_test[1:10, ]),
		function(v) list(
			fx = num_part("pred", v$fx, mu_test[1:10]),
			mean_shapley = num_part("info", sapply(v$phis, function(phi) mean(rowMeans(phi))))
		))
	set.seed(SEED) #the same data for both versions, as for evalITR below
	survey = data.frame(
		state = factor(sample(c("A", "B", "C"), n_train, replace = TRUE)),
		age = factor(sample(c("young", "middle", "old"), n_train, replace = TRUE)),
		sex = factor(sample(c("f", "m"), n_train, replace = TRUE))
	)
	survey$opinion = as.numeric(survey$state) / 3 + (survey$age == "old") * 0.5 + rnorm(n_train, sd = 0.3)
	census = expand.grid(state = levels(survey$state), age = levels(survey$age), sex = levels(survey$sex))
	census$n = sample(50:150, nrow(census), replace = TRUE)
	barp_fit = record("bartXViz", "barps(algorithm = \"BARP\")",
		bartXViz::barps(y = "opinion", x = c("state", "age", "sex"), dat = survey, census = census,
			geo.unit = "state", proportion = "n", setSeed = SEED, num_trees = NUM_TREES, num_burn_in = NUM_BURN_IN,
			num_iterations_after_burn_in = NUM_ITER),
		function(v) num_part("info", v$pred.opn[, -1]))
	if (!is.null(barp_fit)) {
		record("bartXViz", "Explain(barp)",
			bartXViz::Explain(barp_fit, X = survey[, c("state", "age", "sex")], census = census, geo.unit = "state",
				pred_wrapper = pfun),
			function(v) num_part("info", v$fx))
	}
}

## ---- condvis2 ----------------------------------------------------------------------------------------------------
## CVpredict.bartMachine: predict(), predict(type = "class"), predict(type = "prob").
if (have("condvis2")) {
	record("condvis2", "CVpredict(regression)", condvis2::CVpredict(bm_reg, X_test),
		function(v) num_part("pred", v, mu_test))
	record("condvis2", "CVpredict(classification, ptype = \"pred\")", condvis2::CVpredict(bm_class, X_test))
	record("condvis2", "CVpredict(classification, ptype = \"prob\")",
		condvis2::CVpredict(bm_class, X_test, ptype = "prob"),
		function(v) num_part("pred", 1 - v, p_test))  #condvis2 gives P(second level) = P("no")
	record("condvis2", "CVpredict(classification, pthreshold = 0.3)",
		condvis2::CVpredict(bm_class, X_test, pthreshold = 0.3))
}

## ---- evalITR -----------------------------------------------------------------------------------------------------
## Only the internal run_bartmachine() calls bartMachine (unseeded, serialize = TRUE, run_in_sample = TRUE); its
## "bart" option in estimate_itr() is commented out in evalITR 1.1.0, so the internal function is called directly.
if (have("evalITR")) {
	n_itr = 120
	set.seed(SEED) #the same data for both versions: bartMachine 1.4.4 draws from R's generator, later versions do not
	itr = data.frame(T = rbinom(n_itr, 1, 0.5), x1 = runif(n_itr), x2 = runif(n_itr), x3 = rnorm(n_itr))
	itr$Y = itr$x1 + itr$T * (itr$x2 - 0.5) + rnorm(n_itr, sd = 0.3)
	itr = itr[, c("Y", "T", "x1", "x2", "x3")]
	is_test = seq_len(n_itr) > 80
	cma = getFromNamespace("create_ml_arguments", "evalITR")
	record("evalITR", "run_bartmachine (internal)",
		getFromNamespace("run_bartmachine", "evalITR")(
			dat_train = cma(outcome = "Y", treatment = "T", data = itr[!is_test, ]),
			dat_test = cma(outcome = "Y", treatment = "T", data = itr[is_test, ]),
			dat_total = cma(outcome = "Y", treatment = "T", data = itr),
			params = list(n_df = n_itr, n_tb = sum(is_test)),
			indcv = as.integer(is_test), iter = 1, budget = 0.5),
		function(v) num_part("pred", v$test$tau_cv, itr$x2 - 0.5, seeded = FALSE))

	#a binary outcome becomes a factor with levels 1, 0 there, and predict() gives P(Y = 1): the effect is a difference in probability
	n_bin = 400
	set.seed(SEED)
	itr_bin = data.frame(T = rbinom(n_bin, 1, 0.5), x1 = runif(n_bin), x2 = runif(n_bin), x3 = rnorm(n_bin))
	logit_control = itr_bin$x1 - 0.5
	logit_effect = 6 * (itr_bin$x2 - 0.5)
	itr_bin$Y = rbinom(n_bin, 1, plogis(logit_control + itr_bin$T * logit_effect))
	itr_bin = itr_bin[, c("Y", "T", "x1", "x2", "x3")]
	is_test = seq_len(n_bin) > 300
	record("evalITR", "run_bartmachine (internal, binary outcome)",
		getFromNamespace("run_bartmachine", "evalITR")(
			dat_train = cma(outcome = "Y", treatment = "T", data = itr_bin[!is_test, ]),
			dat_test = cma(outcome = "Y", treatment = "T", data = itr_bin[is_test, ]),
			dat_total = cma(outcome = "Y", treatment = "T", data = itr_bin),
			params = list(n_df = n_bin, n_tb = sum(is_test)),
			indcv = as.integer(is_test), iter = 1, budget = 0.5),
		function(v) num_part("pred", v$test$tau_cv, plogis(logit_control + logit_effect) - plogis(logit_control), seeded = FALSE))
}

## ---- MachineShop -------------------------------------------------------------------------------------------------
## BARTMachineModel: build_bart_machine(use_missing_data = TRUE, ...), predict(), investigate_var_importance().
if (have("MachineShop")) {
	ms_model = function() {
		MachineShop::BARTMachineModel(num_trees = NUM_TREES, num_burn = NUM_BURN_IN, num_iter = NUM_ITER, seed = SEED)
	}
	ms_reg = record("MachineShop", "fit(BARTMachineModel, regression)",
		MachineShop::fit(y ~ ., data = d_train, model = ms_model()))
	if (!is.null(ms_reg)) {
		record("MachineShop", "predict(regression)", predict(ms_reg, newdata = d_test),
			function(v) num_part("pred", v, mu_test))
		set.seed(SEED)
		record("MachineShop", "varimp(method = \"model\")",
			MachineShop::varimp(ms_reg, method = "model", num_replicates = 2, scale = FALSE),
			function(v) num_part("info", as.data.frame(v)[[1]], seeded = FALSE))
	}
	ms_class = record("MachineShop", "fit(BARTMachineModel, classification)",
		MachineShop::fit(y ~ ., data = dc_train, model = ms_model()))
	if (!is.null(ms_class)) {
		record("MachineShop", "predict(classification, type = \"prob\")",
			predict(ms_class, newdata = dc_test, type = "prob"),
			function(v) num_part("pred", 1 - as.numeric(v), p_test))  #MachineShop gives P(second level) = P("no")
	}
	set.seed(SEED)
	record("MachineShop", "resample(BARTMachineModel, 2-fold CV)",
		MachineShop::resample(y ~ ., data = d_train, model = ms_model(), control = MachineShop::CVControl(folds = 2)),
		function(v) num_part("info", summary(v)[, "Mean"]))
}

## ---- SuperLearner ------------------------------------------------------------------------------------------------
## SL.bartMachine fits bartMachine with its own defaults (50 trees, 250 burn-in, 1000 iterations, no seed);
## predict.SL.bartMachine predicts with it.
if (have("SuperLearner")) {
	suppressPackageStartupMessages(library(SuperLearner))  #as its users do: the screening algorithm "All" is found by name
	sl1 = record("SuperLearner", "SL.bartMachine(gaussian)",
		SuperLearner::SL.bartMachine(Y = y_train, X = X_train, newX = X_test, family = gaussian(),
			obsWeights = rep(1, n_train), id = seq_len(n_train)),
		function(v) num_part("pred", v$pred, mu_test, seeded = FALSE))
	if (!is.null(sl1)) {
		record("SuperLearner", "predict.SL.bartMachine", predict(sl1$fit, newdata = X_test, family = gaussian()),
			function(v) num_part("pred", v, mu_test, seeded = FALSE))
	}
	set.seed(SEED)
	sl = record("SuperLearner", "SuperLearner(SL.library = c(\"SL.mean\", \"SL.bartMachine\"))",
		SuperLearner::SuperLearner(Y = y_train, X = X_train, newX = X_test, family = gaussian(),
			SL.library = c("SL.mean", "SL.bartMachine"), cvControl = list(V = 2)),
		function(v) num_part("pred", v$SL.predict, mu_test, seeded = FALSE))
	if (!is.null(sl)) {
		record("SuperLearner", "predict.SuperLearner", predict(sl, newdata = X_test, onlySL = TRUE)$pred,
			function(v) num_part("pred", v, mu_test, seeded = FALSE))
	}
	set.seed(SEED)
	record("SuperLearner", "SL.bartMachine(binomial, 0/1 outcome)",
		SuperLearner::SL.bartMachine(Y = as.numeric(yc_train == "yes"), X = X_train, newX = X_test,
			family = binomial(), obsWeights = rep(1, n_train), id = seq_len(n_train)),
		function(v) num_part("pred", v$pred, p_test, seeded = FALSE))
}

## ---- tidytreatment -----------------------------------------------------------------------------------------------
## Methods for a bartMachine model: epred_draws, predicted_draws and residual_draws (generics of tidybayes, which has to be
## attached), variance_draws, model.matrix, covariate_importance (get_var_props_over_chain) and
## covariate_with_treatment_importance (interaction_investigator, unseeded). treatment_effects and what is built on it predict
## with epred_draws. predicted_draws needs get_sigsqs(), which bartMachine has for regression only, and residual_draws subtracts
## from the response: with a classification model both fail in every version, and are run to show it.
if (have("tidytreatment") && have("tidybayes")) {
	suppressPackageStartupMessages({library(tidybayes); library(tidytreatment)})
	set.seed(SEED)
	#the treatment is an integer 0/1 column in the middle, x1 modifies its effect
	z = rbinom(n_train, 1, 0.5)
	tt_X = cbind(X_train[, c("x1", "x2", "x3")], z = z, X_train[, c("x4", "x5")])
	tt_test = cbind(X_test[, c("x1", "x2", "x3")], z = rep(0:1, length.out = n_test), X_test[, c("x4", "x5")])
	effect = function(X) 2 + 6 * X$x1
	tt_mu = friedman(tt_test) + tt_test$z * effect(tt_test)
	tt_reg = fit_reg(tt_X, friedman(tt_X) + z * effect(tt_X) + rnorm(n_train))
	tt_p = plogis((tt_mu - 16) / 3)
	tt_y_class = factor(ifelse(runif(n_train) < plogis((friedman(tt_X) + z * effect(tt_X) - 16) / 3), "yes", "no"),
		levels = c("yes", "no"))
	tt_class = fit_reg(tt_X, tt_y_class)
	row_means = function(v, column) as.numeric(tapply(v[[column]], v$.row, mean))

	record("tidytreatment", "has_tidytreatment_methods", has_tidytreatment_methods(tt_reg),
		function(v) num_part("exact", v))
	record("tidytreatment", "model.matrix(regression)", model.matrix(tt_reg), function(v) num_part("exact", v))
	record("tidytreatment", "epred_draws(regression)", epred_draws(tt_reg, newdata = tt_test, include_sigsqs = TRUE),
		function(v) num_part("pred", row_means(v, ".value"), tt_mu))
	record("tidytreatment", "epred_draws(classification)", epred_draws(tt_class, newdata = tt_test),
		function(v) num_part("pred", row_means(v, ".value"), tt_p))
	record("tidytreatment", "predicted_draws(regression)",
		predicted_draws(tt_reg, newdata = tt_test, include_fitted = TRUE, include_sigsqs = TRUE),
		function(v) list(mean = num_part("pred", row_means(v, ".prediction"), tt_mu),
			sd = num_part("info", sd(v$.prediction - v$.fit))))
	record("tidytreatment", "predicted_draws(classification)", predicted_draws(tt_class, newdata = tt_test))
	record("tidytreatment", "residual_draws(regression)", residual_draws(tt_reg),
		function(v) list(residual_sd = num_part("info", sd(v$.residual)), fitted = num_part("pred", row_means(v, ".fitted"),
			friedman(tt_X) + z * effect(tt_X))))
	record("tidytreatment", "residual_draws(classification)", residual_draws(tt_class))
	record("tidytreatment", "variance_draws(regression)", variance_draws(tt_reg),
		function(v) num_part("info", mean(v$.sigma_sq)))
	record("tidytreatment", "treatment_effects(regression)", treatment_effects(tt_reg, treatment = "z"),
		function(v) num_part("info", row_means(v, "cte")))
	record("tidytreatment", "treatment_effects(classification, newdata)",
		treatment_effects(tt_class, treatment = "z", newdata = tt_test),
		function(v) num_part("info", row_means(v, "cte")))
	record("tidytreatment", "treatment_effects(common_support_method = \"sd\")",
		treatment_effects(tt_reg, treatment = "z", common_support_method = "sd"))
	record("tidytreatment", "avg_treatment_effects", avg_treatment_effects(tt_reg, treatment = "z", newdata = tt_test),
		function(v) num_part("info", mean(v$ate)))
	record("tidytreatment", "tidy_ate(regression)", tidy_ate(tt_reg, treatment = "z"),
		function(v) num_part("info", mean(v$ate)))
	record("tidytreatment", "tidy_ate(classification)", tidy_ate(tt_class, treatment = "z"),
		function(v) num_part("info", mean(v$ate)))
	record("tidytreatment", "tidy_att(regression)", tidy_att(tt_reg, treatment = "z"),
		function(v) num_part("info", mean(v$att)))
	record("tidytreatment", "has_common_support(method = \"chisq\")",
		has_common_support(tt_reg, treatment = "z", method = "chisq", cutoff = 0.05),
		function(v) num_part("info", mean(v$common_support)))
	record("tidytreatment", "covariate_importance(regression)", covariate_importance(tt_reg),
		function(v) num_part("info", v$avg_inclusion))
	record("tidytreatment", "covariate_importance(classification)", covariate_importance(tt_class),
		function(v) num_part("info", v$avg_inclusion))
	#only the covariates left of the treatment have counts: interaction_investigator fills the upper triangle of its matrix. 2.1.0
	#corrected these counts, which were halved
	set.seed(SEED)
	record("tidytreatment", "covariate_with_treatment_importance(regression)",
		quietly(covariate_with_treatment_importance(tt_reg, treatment = "z")),
		function(v) num_part("info", v$avg_inclusion[!is.na(v$avg_inclusion)], seeded = FALSE))
	set.seed(SEED)
	record("tidytreatment", "covariate_with_treatment_importance(classification)",
		quietly(covariate_with_treatment_importance(tt_class, treatment = "z")),
		function(v) num_part("info", v$avg_inclusion[!is.na(v$avg_inclusion)], seeded = FALSE))
}

## ---- vivid -------------------------------------------------------------------------------------------------------
## vivi, pdpVars and pdpPairs predict through condvis2::CVpredict.bartMachine.
if (have("vivid")) {
	set.seed(SEED)
	record("vivid", "vivi(regression)",
		vivid::vivi(data = d_train, fit = bm_reg, response = "y", gridSize = 5, nmax = 50, numPerm = 2,
			importanceType = "agnostic", reorder = FALSE),
		function(v) num_part("info", unclass(v)))
	#the default predictFun passes prob = TRUE to CVpredict.bartMachine, which partially matches predict()'s
	#prob_rule_class and fails for regression (in 1.4.4 too); with a predictFun the rest of vivi is exercised
	set.seed(SEED)
	record("vivid", "vivi(regression, predictFun = predict)",
		vivid::vivi(data = d_train, fit = bm_reg, response = "y", gridSize = 5, nmax = 50, numPerm = 2,
			importanceType = "agnostic", reorder = FALSE,
			predictFun = function(fit, data, prob = FALSE) predict(fit, data[, colnames(fit$X), drop = FALSE])),
		function(v) num_part("info", unclass(v)))
	set.seed(SEED)
	record("vivid", "vivi(classification)",
		vivid::vivi(data = dc_train, fit = bm_class, response = "y", gridSize = 5, nmax = 50, numPerm = 2,
			importanceType = "agnostic", reorder = FALSE),
		function(v) num_part("info", unclass(v)))
	set.seed(SEED)
	record("vivid", "pdpVars", vivid::pdpVars(data = d_train, fit = bm_reg, response = "y", gridSize = 5, nmax = 50))
	set.seed(SEED)
	record("vivid", "pdpPairs", vivid::pdpPairs(data = d_train, fit = bm_reg, response = "y", gridSize = 5,
		nmax = 50, vars = c("x1", "x2", "x3")))
}

## ---- save ----------------------------------------------------------------------------------------------------------
pkg_versions = vapply(c("bartMachine", "bartMachineJARs", REVDEPS), function(p) {
	if (requireNamespace(p, quietly = TRUE)) as.character(packageVersion(p)) else NA_character_
}, "")
saveRDS(list(bartMachine_version = as.character(packageVersion("bartMachine")), package_versions = pkg_versions,
	R_version = R.version.string, results = results), out_file)
cat("\nSaved", length(results), "results to", out_file, "\n")
