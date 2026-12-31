#Tuning, variable importance and selection, partial dependence and the covariate test of ordinal models (bart_package_ordinal.R)

ordinal_data = function(n = 150, seed = 1){
	set.seed(seed)
	X = data.frame(useful = runif(n), useless = runif(n), f = factor(sample(c("u", "v", "w"), n, TRUE)))
	y = cut(4 * X$useful + rnorm(n), c(-Inf, 1, 2, 3, Inf), labels = c("low", "mid", "high", "top"), ordered_result = TRUE)
	list(X = X, y = y)
}
fit_ordinal = function(d, ..., num_trees = 10, num_burn_in = 50, num_samples = 60, num_chains = 1, seed = 5) build_bart_machine(d$X, d$y,
	num_trees = num_trees, num_burn_in = num_burn_in, num_samples = num_samples, num_chains = num_chains, seed = seed, verbose = FALSE, ...)
quick = list(num_burn_in = 40, num_samples = 50, num_chains = 1, seed = 3, verbose = FALSE)
#the scores computed directly
rps_by_hand = function(y, p){
	total = 0
	for (k in 1 : (nlevels(y) - 1)) total = total + mean((rowSums(p[, 1 : k, drop = FALSE]) - (as.integer(y) <= k))^2)
	total
}

test_that("k_fold_cv gives out-of-fold class probabilities and proper scores of ordinal models", {
	d = ordinal_data()
	cv = do.call(k_fold_cv, c(list(d$X, d$y, k_folds = 3, num_trees = 10), quick))
	expect_equal(dim(cv$phat), c(150L, 4L))
	expect_equal(colnames(cv$phat), levels(d$y))
	expect_equal(unname(rowSums(cv$phat)), rep(1, 150), tolerance = 1e-10)
	expect_true(is.ordered(cv$y_hat))
	expect_identical(levels(cv$y_hat), levels(d$y))
	expect_equal(cv$ranked_probability_score, rps_by_hand(d$y, cv$phat), tolerance = 1e-12)
	expect_equal(cv$log_loss, -mean(log(cv$phat[cbind(1 : 150, as.integer(d$y))])), tolerance = 1e-10)
	expect_equal(cv$misclassification_error, round(mean(as.character(cv$y_hat) != as.character(d$y)), 3))
	#better than the frequencies of the levels
	expect_lt(cv$ranked_probability_score, rps_by_hand(d$y, matrix(table(d$y) / 150, 150, 4, byrow = TRUE)))
	expect_identical(do.call(k_fold_cv, c(list(d$X, d$y, k_folds = 3, num_trees = 10), quick)), cv)
	#a fold's rows do not enter the model that predicts them
	y2 = d$y
	y2[cv$folds == 1] = rev(y2[cv$folds == 1])
	other = do.call(k_fold_cv, c(list(d$X, y2, folds_vec = cv$folds, num_trees = 10), quick))
	expect_identical(other$phat[cv$folds == 1, ], cv$phat[cv$folds == 1, ])
	expect_error(k_fold_cv(d$X, d$y, folds_vec = 1 : 3), "folds_vec")
	#an ordered factor with two levels is a classification response
	two = factor(ifelse(d$X$useful > 0.5, "b", "a"), ordered = TRUE)
	expect_length(do.call(k_fold_cv, c(list(d$X, two, k_folds = 2, num_trees = 5), quick))$phat, 150)
})

test_that("k_fold_cv works when a level is missing from a fold's training rows", {
	d = ordinal_data(60)
	folds = as.integer(ifelse(d$y == "high", 1, 2))
	cv = do.call(k_fold_cv, c(list(d$X, d$y, folds_vec = folds, num_trees = 5), quick))
	expect_false(anyNA(cv$phat))
	expect_true(is.finite(cv$log_loss))
})

test_that("bartMachineCV tunes ordinal models by the ranked probability score", {
	d = ordinal_data()
	tune = function(...) do.call(bartMachineCV, c(list(d$X, d$y, num_trees_cvs = c(5, 10), k_folds = 3), quick, list(...)))
	cv = tune(k_cvs = c(1, 3))
	expect_equal(cv$pred_type, "ordinal")
	expect_equal(cv$cv_loss_function, "RPS")
	expect_equal(nrow(cv$cv_stats), 4)
	expect_false(is.unsorted(cv$cv_stats[, "oos_error"]))
	expect_equal(unname(cv$cv_stats[1, c("k", "num_trees")]), c(cv$k, cv$num_trees))
	expect_identical(tune(k_cvs = c(1, 3))$cv_stats, cv$cv_stats)
	#the error of a grid point is that of k_fold_cv
	kf = do.call(k_fold_cv, c(list(d$X, d$y, folds_vec = cv$folds, num_trees = cv$num_trees, k = cv$k), quick))
	expect_equal(unname(cv$cv_stats[1, "oos_error"]), kf$ranked_probability_score, tolerance = 1e-12)
	#the final model is the one bartMachine builds
	expect_equal(predict(cv, d$X), predict(fit_ordinal(d, num_trees = cv$num_trees, k = cv$k, num_burn_in = 40, num_samples = 50, seed = 3), d$X))
	for (loss in c("Brier", "Log", "misclassification")){
		m = tune(k_cvs = 2, loss_function = loss)
		expect_equal(m$cv_loss_function, loss)
	}
	kf = do.call(k_fold_cv, c(list(d$X, d$y, folds_vec = m$folds, num_trees = m$num_trees, k = 2), quick))
	expect_equal(unname(m$cv_stats[1, "oos_error"]), kf$misclassification_error, tolerance = 1e-3)
	expect_equal(sort(unique(tune()$cv_stats[, "k"])), c(0.5, 1, 2))
	cuts = tune(k_cvs = 2, num_cuts_cvs = list(NULL, 10), alpha_cvs = c(0.5, 0.95), cv_chain_share = 0.5)
	expect_equal(nrow(cuts$cv_stats), 8)
	expect_true("num_cuts" %in% colnames(cuts$cv_stats))
})

test_that("bartMachineCV refuses what ordinal models do not have, and RPS elsewhere", {
	d = ordinal_data(60)
	expect_error(bartMachineCV(d$X, d$y, search = "random", ordinal_link = "cloglog", k_cvs = c(1, 2)), "k has no effect")
	expect_error(bartMachineCV(d$X, d$y, nu_q_cvs = list(c(3, 0.9))), "nu_q_cvs")
	expect_error(bartMachineCV(d$X, d$y, ordinal_link = "cloglog", k_cvs = c(1, 2)), "k has no effect")
	expect_error(bartMachineCV(d$X, as.numeric(d$y), loss_function = "RPS"), "ordered factors")
	expect_error(bartMachineCV(d$X, factor(d$X$useful > 0.5), loss_function = "RPS"), "ordered factors")
	expect_error(bartMachineCV(d$X, factor(d$y, ordered = FALSE), loss_function = "RPS"), "ordered factors")
	cv = do.call(bartMachineCV, c(list(d$X, d$y, num_trees_cvs = c(5, 10), k_folds = 2, ordinal_link = "cloglog"), quick))
	expect_equal(nrow(cv$cv_stats), 2)
	expect_equal(cv$additions$ordinal_link, "cloglog")
})

test_that("variable importance and selection tell a useful predictor of an ordinal response from a useless one", {
	d = ordinal_data()
	bm = fit_ordinal(d)
	imp = investigate_var_importance(bm, num_replicates = 3, plot = FALSE, verbose = FALSE)
	expect_equal(names(imp$avg_var_props)[1], "useful")
	expect_equal(sum(imp$avg_var_props), 1)
	expect_true(all(imp$sd_var_props >= 0))
	expect_named(imp$split_probs, names(imp$avg_var_props))
	expect_identical(investigate_var_importance(bm, num_replicates = 3, plot = FALSE, verbose = FALSE), imp)
	#with the model's own number of trees the model itself is the first replicate
	own = investigate_var_importance(bm, type = "trees", num_replicates = 1, num_trees = 10, verbose = FALSE)
	expect_equal(own$avg_var_props, sort(get_var_props_over_chain(bm, "trees"), decreasing = TRUE))
	expect_s3_class(own$plot, "ggplot")

	select = function() var_selection_by_permute(bm, num_replicates = 3, num_permutations = 19, num_trees = 5, plot = FALSE, verbose = FALSE)
	old = bart_machine_num_cores()
	sel = select()
	expect_equal(dim(sel$permute_mat), c(19L, 5L))
	expect_true("useful" %in% sel$important_vars_local_names)
	expect_false("useless" %in% sel$important_vars_global_max_names)
	expect_identical(select(), sel)
	expect_equal(bart_machine_num_cores(), old)
})

test_that("the covariate test of ordinal models rejects for a useful predictor only", {
	d = ordinal_data()
	bm = fit_ordinal(d)
	test = function(...) cov_importance_test(bm, num_permutations = 19, plot = FALSE, verbose = FALSE, ...)
	useful = test("useful")
	expect_equal(useful$observed_error_estimate, rps_by_hand(d$y, bm$p_hat_train), tolerance = 1e-12)
	expect_equal(useful$pval, 1 / 20)
	expect_match(useful$statistic, "ranked probability score")
	expect_identical(test("useful"), useful)
	expect_equal(test()$pval, 1 / 20)
	useless = test("useless")
	expect_gt(useless$pval, 0.05)
	expect_length(useless$permutation_samples_of_error, 19)
	expect_length(test("f")$permutation_samples_of_error, 19) #a factor: its dummies together
	#early stopping keeps the first permutations and the decision
	short = test("useless", stop_alpha = 0.05)
	m = length(short$permutation_samples_of_error)
	expect_identical(short$permutation_samples_of_error, useless$permutation_samples_of_error[seq_len(m)])
	expect_equal(which(useless$permutation_samples_of_error <= useless$observed_error_estimate)[1], m)
	expect_s3_class(attr(cov_importance_test(bm, "useless", num_permutations = 3, verbose = FALSE), "plot"), "ggplot")
	expect_error(test("nope"), "not found")
	#without in-sample statistics the model is evaluated first
	expect_equal(cov_importance_test(fit_ordinal(d, run_in_sample = FALSE), "useful", num_permutations = 1, plot = FALSE,
		verbose = FALSE)$observed_error_estimate, useful$observed_error_estimate, tolerance = 1e-12)
})

test_that("pd_plot of ordinal models shows the class probabilities and returns the latent mean", {
	d = ordinal_data()
	for (link in c("probit", "cloglog")){
		bm = fit_ordinal(d, ordinal_link = link)
		pd = pd_plot(bm, "useful", verbose = FALSE)
		p = pd$bart_avg_predictions_by_quantile
		V = length(pd$x_j_quants)
		expect_equal(dim(p), c(V, 4L))
		expect_equal(colnames(p), levels(d$y))
		expect_equal(unname(rowSums(p)), rep(1, V), tolerance = 1e-10)
		expect_equal(dim(pd$bart_avg_predictions_by_quantile_by_gibbs), c(V, 60L, 4L))
		expect_true(all(pd$bart_avg_predictions_lower <= pd$bart_avg_predictions_upper))
		#the average prediction with the predictor set to a value
		X_set = d$X
		X_set$useful = unname(pd$x_j_quants[2])
		expect_equal(p[2, ], colMeans(predict(bm, X_set)), tolerance = 1e-10)
		expect_equal(pd$bart_avg_latent_by_quantile[2], mean(bart_machine_get_posterior(bm, X_set)$y_hat), tolerance = 1e-10)
		expect_gt(p[V, "top"], p[1, "top"] + 0.2)
		expect_lt(p[V, "low"], p[1, "low"] - 0.2)
		expect_gt(pd$bart_avg_latent_by_quantile[V], pd$bart_avg_latent_by_quantile[1])
		flat = pd_plot(bm, "useless", verbose = FALSE)$bart_avg_predictions_by_quantile
		expect_lt(max(abs(flat[nrow(flat), ] - flat[1, ])), 0.2)
		expect_s3_class(pd$plot, "ggplot")
	}
	part = pd_plot(bm, 1, prop_data = 0.4, verbose = FALSE)
	expect_identical(pd_plot(bm, 1, prop_data = 0.4, verbose = FALSE), part)
	expect_false(identical(part$bart_avg_predictions_by_quantile, p))
	expect_error(pd_plot(bm, "nope", verbose = FALSE), "training features")
})

test_that("the results of ordinal models do not depend on the number of cores", {
	d = ordinal_data(80)
	old = bart_machine_num_cores()
	on.exit(set_bart_machine_num_cores(old, verbose = FALSE))
	run = function(cores){
		set_bart_machine_num_cores(cores, verbose = FALSE)
		bm = fit_ordinal(d, num_chains = 2)
		list(cov_importance_test(bm, "useful", num_permutations = 2, plot = FALSE, verbose = FALSE),
			cov_importance_test(bm, "useless", num_permutations = 19, stop_alpha = 0.1, plot = FALSE, verbose = FALSE),
			interaction_investigator(bm, num_replicates = 2, num_trees = 5, plot = FALSE, verbose = FALSE),
			do.call(bartMachineCV, c(list(d$X, d$y, num_trees_cvs = c(5, 10), k_cvs = 2, k_folds = 2, search = "random", search_budget = 2), modifyList(quick, list(num_chains = 2))))$cv_trials,
			pd_plot(bm, "useful", levs = c(0.2, 0.8), verbose = FALSE)[1 : 4], investigate_var_importance(bm, num_replicates = 2, plot = FALSE, verbose = FALSE))
	}
	expect_identical(run(1), run(2))
})

test_that("missing predictor values go through the functions of ordinal models", {
	d = ordinal_data(100)
	d$X$useful[1 : 15] = NA
	bm = fit_ordinal(d, use_missing_data = TRUE, missing_indicators = TRUE)
	pd = pd_plot(bm, "useful", verbose = FALSE)
	expect_false(anyNA(pd$bart_avg_predictions_by_quantile))
	expect_true(is.finite(cov_importance_test(bm, "useful", num_permutations = 2, plot = FALSE, verbose = FALSE)$pval))
})

test_that("the searches of bartMachineCV work for ordinal models", {
	d = ordinal_data()
	tune = function(...) do.call(bartMachineCV, modifyList(c(list(d$X, d$y, num_trees_cvs = c(5, 20), k_cvs = c(0.5, 3), k_folds = 3), quick), list(...)))
	for (search in c("random", "halving", "bayesopt")){
		cv = tune(search = search, search_budget = 4)
		expect_equal(cv$pred_type, "ordinal")
		expect_equal(cv$cv_loss_function, "RPS")
		expect_true(all(cv$cv_trials$num_trees >= 5 & cv$cv_trials$num_trees <= 20 & cv$cv_trials$k >= 0.5 & cv$cv_trials$k <= 3))
		expect_equal(unname(cv$cv_stats[1, c("k", "num_trees")]), c(cv$k, cv$num_trees))
		expect_identical(tune(search = search, search_budget = 4)$cv_trials, cv$cv_trials)
		#the error of a trial of full length is that of k_fold_cv
		full = cv$cv_trials[cv$cv_trials$share == 1, ][1, ]
		kf = do.call(k_fold_cv, c(list(d$X, d$y, folds_vec = cv$folds, num_trees = full$num_trees, k = full$k), quick))
		expect_equal(full$oos_error, kf$ranked_probability_score, tolerance = 1e-12)
	}
	log_loss = tune(search = "random", search_budget = 3, loss_function = "Log")
	expect_equal(log_loss$cv_loss_function, "Log")
	expect_false(isTRUE(all.equal(log_loss$cv_trials$oos_error, tune(search = "random", search_budget = 3)$cv_trials$oos_error)))
	cloglog = do.call(bartMachineCV, c(list(d$X, d$y, num_trees_cvs = c(5, 20), k_folds = 2, search = "random", search_budget = 3, ordinal_link = "cloglog"), quick))
	expect_equal(unique(cloglog$cv_trials$k), 2)
})

test_that("interaction_investigator counts the interactions of ordinal models", {
	set.seed(4)
	n = 300
	X = data.frame(a = runif(n), b = runif(n), c = runif(n))
	y = cut(8 * (X$a - 0.5) * (X$b - 0.5) + rnorm(n, sd = 0.3), c(-Inf, -0.4, 0.4, Inf), labels = c("low", "mid", "high"), ordered_result = TRUE)
	bm = fit_ordinal(list(X = X, y = y), num_trees = 10)
	inter = interaction_investigator(bm, num_replicates = 3, num_trees = 5, plot = FALSE, verbose = FALSE)
	expect_equal(dim(inter$interaction_counts), c(3L, 3L, 3L))
	pairs = inter$interaction_counts_avg_and_sd_long
	pairs = pairs[pairs$var1 != pairs$var2, ]
	expect_equal(c(pairs$var1[1], pairs$var2[1]), c("a", "b"))
	expect_identical(interaction_investigator(bm, num_replicates = 3, num_trees = 5, plot = FALSE, verbose = FALSE), inter)
	#with the model's own number of trees the model itself is the first replicate
	own = interaction_investigator(bm, num_replicates = 1, num_trees = 10, verbose = FALSE)
	expect_equal(own$interaction_counts[, , 1], bartMachine:::bart_count_interactions_cpp(bm$fit$forest))
	expect_s3_class(own$plot, "ggplot")
})

test_that("var_selection_by_permute_cv chooses the rule for an ordinal response by the ranked probability score", {
	d = ordinal_data()
	bm = fit_ordinal(d)
	select = function(...) var_selection_by_permute_cv(bm, k_folds = 3, num_replicates = 2, num_permutations = 19, num_trees = 5, num_trees_final = 10, verbose = FALSE, ...)
	s = select()
	expect_true("useful" %in% s$important_vars_cv)
	expect_false("useless" %in% s$important_vars_cv)
	expect_match(s$best_method, "^important_vars_")
	expect_identical(select(), s)
	#where nothing can be selected the shares of the levels among the training records predict
	folds = rep(1 : 3, length.out = 150)
	errors = function(num_permutations, model = bm) bartMachine:::cross_validate_selection_ordinal(model, bartMachine:::permutation_settings(model, 5),
		bartMachine:::refit_settings(model, num_trees = 5), folds, 3L, 1, num_permutations, 0.05, FALSE)
	nothing = errors(5)
	by_hand = vapply(1 : 3, function(f){
		p = matrix(table(d$y[folds != f]) / sum(folds != f), sum(folds == f), 4, byrow = TRUE)
		rps_by_hand(d$y[folds == f], p) * sum(folds == f)
	}, 0)
	expect_equal(nothing, matrix(by_hand, 3, 3), tolerance = 1e-10)
	expect_lt(sum(errors(19)[, 1]), sum(by_hand))
	#and with a linear part, the model of that part alone
	linear = fit_ordinal(d, linear_covariates = "useful")
	expect_lt(sum(errors(5, linear)[, 1]), 0.8 * sum(by_hand))
	expect_warning(var_selection_by_permute_cv(bm, k_folds = 2, num_replicates = 1, num_permutations = 5, num_trees = 5, verbose = FALSE), "no variable can be selected")
})

#two useful predictors, one of them linear, and groups with intercepts of their own
grouped_data = function(n = 200, seed = 2, groups = 8){
	set.seed(seed)
	X = data.frame(tree = runif(n), line = rnorm(n), noise = rnorm(n), extra = runif(n), site = factor(sample(paste0("s", seq_len(groups)), n, TRUE)))
	b = rnorm(groups, sd = 1.5)
	y = cut(4 * (X$tree > 0.5) + 1.5 * X$line + b[as.integer(X$site)] + rnorm(n), c(-Inf, 0, 1.5, 3.5, Inf), labels = c("low", "mid", "high", "top"), ordered_result = TRUE)
	list(X = X, y = y)
}

test_that("ordinal models with a linear part and random intercepts are cross-validated and tuned as bartMachine builds them", {
	d = grouped_data()
	parts = list(linear_covariates = c("line", "noise"), random_intercepts = "site")
	folds = as.integer(rep(1 : 3, length.out = 200))
	folds[d$X$site == "s8"] = 2L #a group that one fold's training rows do not have
	cv = do.call(k_fold_cv, c(list(d$X, d$y, folds_vec = folds, num_trees = 10), quick, parts))
	expect_false(anyNA(cv$phat))
	expect_equal(cv$ranked_probability_score, rps_by_hand(d$y, cv$phat), tolerance = 1e-12)
	#every fold's probabilities are those of the model of the other rows, whose seed is spread out from the one given
	for (f in 1 : 3){
		train = folds != f
		m = do.call(bartMachine, c(list(droplevels(d$X[train, ]), d$y[train], num_trees = 10), modifyList(quick, list(seed = 3 + 1000003 * f)), parts))
		expect_equal(cv$phat[!train, ], predict(m, d$X[!train, ]), tolerance = 1e-12)
	}
	#the parts improve the predictions
	without = do.call(k_fold_cv, c(list(d$X[, c("tree", "extra")], d$y, folds_vec = folds, num_trees = 10), quick))
	expect_lt(cv$ranked_probability_score, 0.9 * without$ranked_probability_score)
	tuned = do.call(bartMachineCV, c(list(d$X, d$y, num_trees_cvs = c(5, 10), k_cvs = 2, folds_vec = folds), quick, parts))
	expect_equal(min(tuned$cv_stats[, "oos_error"]), unname(tuned$cv_stats[1, "oos_error"]))
	expect_equal(unname(tuned$cv_stats[tuned$cv_stats[, "num_trees"] == 10, "oos_error"]), cv$ranked_probability_score, tolerance = 1e-12)
	expect_equal(colnames(get_linear_part(tuned)$beta), c("line", "noise"))
	searched = do.call(bartMachineCV, c(list(d$X, d$y, num_trees_cvs = c(5, 10), k_cvs = 2, folds_vec = folds, search = "random", search_budget = 2), quick, parts))
	expect_equal(searched$pred_type, "ordinal")
})

test_that("the other functions of ordinal models know the linear part and the random intercepts", {
	d = grouped_data()
	bm = fit_ordinal(d, linear_covariates = c("line", "noise"), random_intercepts = "site")
	test = function(...) cov_importance_test(bm, num_permutations = 19, plot = FALSE, verbose = FALSE, ...)
	expect_equal(test("line")$observed_error_estimate, rps_by_hand(d$y, bm$p_hat_train), tolerance = 1e-12)
	for (useful in c("tree", "line", "site")) expect_equal(test(useful)$pval, 1 / 20, info = useful)
	expect_equal(test(c("line", "tree", "site"))$pval, 1 / 20)
	expect_equal(test()$pval, 1 / 20)
	for (useless in c("noise", "extra")) expect_gt(test(useless)$pval, 0.05)
	expect_error(test("nope"), "not found")

	#importance, interactions and selection are about the predictors of the trees
	imp = investigate_var_importance(bm, num_replicates = 2, num_trees = 5, plot = FALSE, verbose = FALSE)
	expect_setequal(names(imp$avg_var_props), c("tree", "extra"))
	expect_equal(names(imp$avg_var_props)[1], "tree")
	expect_equal(dim(interaction_investigator(bm, num_replicates = 2, num_trees = 5, plot = FALSE, verbose = FALSE)$interaction_counts), c(2L, 2L, 2L))
	#the selecting models have a chain per core, so the selection depends on the number of cores: it is fixed here
	cores = bart_machine_num_cores()
	on.exit(set_bart_machine_num_cores(cores, verbose = FALSE))
	set_bart_machine_num_cores(1, verbose = FALSE)
	#one tree and a lenient alpha find the useful predictor of the trees for (nearly) any seed: with 5 trees and alpha = 0.05 it is selected in 4 of 10 fits only
	sel = var_selection_by_permute(bm, num_replicates = 5, num_permutations = 19, num_trees = 1, alpha = 0.3, plot = FALSE, verbose = FALSE)
	expect_equal(sel$important_vars_local_names, "tree")
	expect_equal(var_selection_by_permute_cv(bm, k_folds = 2, num_replicates = 5, num_permutations = 19, num_trees = 1, alpha = 0.3, num_trees_final = 5, verbose = FALSE)$important_vars_cv, "tree")

	#partial dependence: the average prediction with the predictor, or the linear covariate, set to a value
	for (j in c("tree", "line")){
		pd = pd_plot(bm, j, levs = c(0.2, 0.8), verbose = FALSE)
		X_set = d$X
		X_set[[j]] = unname(pd$x_j_quants[2])
		expect_equal(pd$bart_avg_predictions_by_quantile[2, ], colMeans(predict(bm, X_set)), tolerance = 1e-10)
		expect_equal(pd$bart_avg_latent_by_quantile[2], mean(bart_machine_get_posterior(bm, X_set)$y_hat), tolerance = 1e-10)
		expect_gt(pd$bart_avg_latent_by_quantile[2], pd$bart_avg_latent_by_quantile[1])
	}
	expect_identical(pd_plot(bm, "tree", levs = c(0.2, 0.8), prop_data = 0.3, verbose = FALSE), pd_plot(bm, "tree", levs = c(0.2, 0.8), prop_data = 0.3, verbose = FALSE))
	expect_error(pd_plot(bm, "site", verbose = FALSE), "training features")

	#regressions with these parts are still refused
	y = as.numeric(d$y)
	regression = bartMachine(d$X, y, linear_covariates = "line", num_trees = 5, num_burn_in = 10, num_samples = 20, verbose = FALSE)
	expect_error(cov_importance_test(regression, "tree"), "unless the response is ordinal")
	expect_error(k_fold_cv(d$X, y, linear_covariates = "line"), "unless the response is ordinal")
})

test_that("models without a linear part and random intercepts do not carry their training values", {
	d = grouped_data(80)
	expect_false(any(c("training_linear", "training_groups") %in% names(fit_ordinal(list(X = d$X[, 1 : 2], y = d$y)))))
	expect_false(any(c("training_linear", "training_groups") %in% names(bartMachine(d$X, as.numeric(d$y), linear_covariates = "line", num_trees = 5, num_burn_in = 10,
		num_samples = 20, verbose = FALSE))))
})
