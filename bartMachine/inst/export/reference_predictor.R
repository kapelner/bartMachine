# Reference implementation of prediction from a file written by bartMachine::bart_machine_export() (format version 1,
# see export_format.md). It uses base R only and reads nothing but the exported list: not bartMachine, not
# the training data. It is the specification for the importer of bartMachine >= 2.0, and bartMachine's tests check
# that it reproduces predict(), bart_machine_get_posterior() and get_var_counts_over_chain() of the exported model.
# It favours clarity over speed (one tree at a time, all rows at once).
#
# Use:
#   ref = new.env(); sys.source(system.file("export", "reference_predictor.R", package = "bartMachine"), envir = ref)
#   exported = ref$bart_export_read("model.rds")
#   ref$bart_export_predict(exported, new_data)             # as predict(bart_machine, new_data)
#   ref$bart_export_posterior(exported, new_data)           # as bart_machine_get_posterior(bart_machine, new_data)
#   ref$bart_export_multiclass_posterior(exported, new_data) # the same for a multiclass model (format version 2)
#   ref$bart_export_error_cdf(exported, new_data, y)        # P(new response <= y) of a model with nonparametric errors (version 2, "additions")
#   ref$bart_export_ordinal_probs(exported, new_data)       # the class probabilities of an ordinal model (version 2, "additions")
#   ref$bart_export_bcf_effects(exported, new_data)         # the treatment effects of a Bayesian causal forest (version 2, "additions")

# Reads and checks an exported file (or checks a list already read).
bart_export_read = function(file){
	exported = if (is.list(file)) file else readRDS(file)
	if (!identical(exported$format, "bartMachine_export")){
		stop("not a file written by bart_machine_export()")
	}
	if (identical(exported$format_version, 3L) && !is.null(exported$additions$description$quantile)){ # a quantile model: version 2, whose draws are of the quantile
		exported$format_version = 2L
	}
	if (!identical(exported$format_version, 1L) && !(identical(exported$format_version, 2L) && xor(is.null(exported$multiclass), is.null(exported$additions)))){
		stop("this reference implementation reads format version 1 and version 2 with exactly one of the components \"multiclass\" and ",
			"\"additions\", the file has version ", exported$format_version)
	}
	exported
}

# The model matrix the trees split on, for the rows of the data frame new_data, as bartMachine 1.x builds it in
# predict() (pre_process_new_data): one numeric column per row of exported$features$model_matrix, NA where a value is
# missing. Rows with a missing value are dropped (with a warning) unless the model handles missing data.
bart_export_model_matrix = function(exported, new_data){
	exported = bart_export_read(exported)
	new_data = as.data.frame(new_data)
	md = exported$missing_data
	features = exported$features
	if (isTRUE(md$impute_missingness_with_rf_impute)){
		stop("this model imputes new data with missForest together with the training data, which the file does not hold")
	}
	if (!md$use_missing_data && !md$replace_missing_data_with_x_j_bar && anyNA(new_data)){
		rows_before = nrow(new_data)
		new_data = na.omit(new_data)
		warning(rows_before - nrow(new_data), " rows omitted due to missing data.")
	}
	if (nrow(new_data) == 0){
		stop("No rows to predict.")
	}
	# replace_missing_data_with_x_j_bar: missing values are replaced by the training mean or most frequent level
	# (matched by column name; bartMachine 1.x matches by position, which is the same when new_data has the training
	# columns in their training order)
	if (isTRUE(md$replace_missing_data_with_x_j_bar)){
		for (column in intersect(names(md$x_j_bar), names(new_data))){
			missing = is.na(new_data[[column]])
			if (any(missing)){
				new_data[missing, column] = md$x_j_bar[[column]]
			}
		}
	}
	training = features$training_columns
	map = features$model_matrix
	n = nrow(new_data)
	X = matrix(0, nrow = n, ncol = nrow(map), dimnames = list(NULL, map$name))
	for (j in seq_len(nrow(map))){
		source = map$source[j]
		kind = map$kind[j]
		if (kind == "missing_dummy"){
			# 1 where the model-matrix column it indicates is missing (that column comes earlier in the map)
			X[, j] = as.numeric(is.na(X[, source]))
			next
		}
		if (!(source %in% names(new_data))){
			next # a training column absent from new_data gives zeros, as in bartMachine 1.x
		}
		x = new_data[[source]]
		categorical_in_new_data = is.factor(x) || is.character(x)
		if (kind == "numeric"){
			# a column that is categorical in new_data would be made into dummies, so this column is absent: zeros
			if (!categorical_in_new_data){
				X[, j] = as.numeric(x)
			}
		} else if (kind == "dummy"){
			was_factor = training$is_factor[match(source, training$name)]
			if (was_factor){
				# a training factor: new_data's column is made a factor with the training levels (and its own)
				X[, j] = as.numeric(as.character(x) == map$level[j])
			} else if (categorical_in_new_data && map$level[j] %in% levels(as.factor(x))){
				# a training character column: dummies only for the levels that new_data's column has
				X[, j] = as.numeric(as.character(x) == map$level[j])
			}
		} else {
			stop("unknown kind of model-matrix column: ", kind)
		}
	}
	X
}

# The sum of the trees of every kept sample, on the scale the trees are fitted on, at the rows of the model matrix X:
# an nrow(X) x num_samples matrix. Each tree is evaluated for all rows at once.
bart_export_tree_sums = function(exported, X, trees = exported$trees, num_trees = exported$model$num_trees){
	num_samples = exported$model$num_samples
	nodes = trees$nodes
	tree_start = trees$tree_start
	split_attribute = nodes$split_attribute
	split_value = nodes$split_value
	missing_right = nodes$missing_right
	left_child = nodes$left_child
	right_child = nodes$right_child
	leaf_value = nodes$leaf_value
	n = nrow(X)
	sums = matrix(0, nrow = n, ncol = num_samples)
	for (g in seq_len(num_samples)){
		s = numeric(n)
		for (m in seq_len(num_trees)){
			root = tree_start[(g - 1) * num_trees + m] + 1L # the R row of the tree's root in nodes
			position = integer(n)                            # each row's node, counted from the root (0-based)
			active = seq_len(n)                              # the rows not yet at a leaf
			repeat {
				node = root + position[active]
				is_split = split_attribute[node] >= 0L
				if (!any(is_split)){
					break
				}
				active = active[is_split]
				node = node[is_split]
				x = X[cbind(active, split_attribute[node] + 1L)]
				# missing (NA or NaN): the node's direction; otherwise left if at most the split value
				go_right = ifelse(is.na(x), missing_right[node], x > split_value[node])
				position[active] = ifelse(go_right, right_child[node], left_child[node])
			}
			s = s + leaf_value[root + position] # the trees are added in order, starting from 0
		}
		sums[, g] = s
	}
	sums
}

# The posterior draws at the rows of new_data, as bart_machine_get_posterior(): a list with y_hat (the posterior
# means), X (the model matrix) and y_hat_posterior_samples (nrow x num_samples; the response for regression, the
# probability of the first level of y for classification). mean_chunks: see bart_export_posterior_mean.
bart_export_posterior = function(exported, new_data, mean_chunks = 1L){
	exported = bart_export_read(exported)
	X = bart_export_model_matrix(exported, new_data)
	sums = bart_export_tree_sums(exported, X)
	if (!is.null(exported$additions)){
		sums = sums + bart_export_additions_sums(exported, new_data)
		if (exported$model$pred_type == "ordinal"){
			return(list(y_hat = rowMeans(sums), X = X, y_hat_posterior_samples = sums)) # the latent means
		}
	}
	if (exported$model$pred_type == "regression"){
		y_min = exported$response$y_min
		y_max = exported$response$y_max
		draws = (sums + 0.5) * (y_max - y_min) + y_min
	} else {
		draws = pnorm(sums)
		draws = pmin(pmax(draws, 1e-14), 1 - 1e-14)
		dim(draws) = dim(sums)
	}
	list(y_hat = rowMeans(draws), X = X, y_hat_posterior_samples = draws)
}

# The posterior means as bartMachine 1.x computes them in predict(): the draws are summed in mean_chunks consecutive
# chunks of max(1, num_samples %/% mean_chunks) samples (in sample order within a chunk), the chunk sums are added in
# order, and the total is divided by num_samples. bartMachine 1.x uses num_chains chunks when num_chains was set and
# otherwise the number of cores it predicts on; any choice agrees to within rounding.
bart_export_posterior_mean = function(draws, mean_chunks = 1L){
	num_samples = ncol(draws)
	chunk = max(1L, num_samples %/% mean_chunks)
	total = numeric(nrow(draws))
	for (start in seq(1L, num_samples, by = chunk)){
		local = numeric(nrow(draws))
		for (g in start : min(num_samples, start + chunk - 1L)){
			local = local + draws[, g]
		}
		total = total + local
	}
	total / num_samples
}

# Predictions as predict(): the posterior means for regression; for classification the probabilities of the first
# level of y (type = "prob") or the levels (type = "class", the first level where the probability is above
# prob_rule_class). mean_chunks defaults to the model's num_chains if it was set, else 1.
bart_export_predict = function(exported, new_data, type = "prob", prob_rule_class = NULL, mean_chunks = NULL){
	exported = bart_export_read(exported)
	if (is.null(mean_chunks)){
		mean_chunks = if (isTRUE(exported$model$chains_follow_cores)) 1L else exported$model$num_chains
	}
	draws = bart_export_posterior(exported, new_data)$y_hat_posterior_samples
	y_hat = bart_export_posterior_mean(draws, mean_chunks)
	if (exported$model$pred_type == "regression" || type == "prob"){
		return(y_hat)
	}
	if (is.null(prob_rule_class)){
		prob_rule_class = exported$response$prob_rule_class
	}
	y_levels = exported$response$y_levels
	factor(ifelse(y_hat > prob_rule_class, y_levels[1], y_levels[2]), levels = y_levels)
}

# Variable inclusion counts as get_var_counts_over_chain(): a num_samples x p matrix whose entry [g, j] is the number
# of splits on model-matrix column j in the trees of sample g (type = "splits") or the number of those trees that split
# on it at least once (type = "trees").
bart_export_var_counts = function(exported, type = "splits"){
	exported = bart_export_read(exported)
	num_trees = exported$model$num_trees
	num_samples = exported$model$num_samples
	p = nrow(exported$features$model_matrix)
	tree_start = exported$trees$tree_start
	split_attribute = exported$trees$nodes$split_attribute
	counts = matrix(0L, nrow = num_samples, ncol = p, dimnames = list(NULL, exported$features$model_matrix$name))
	for (k in seq_len(num_samples * num_trees)){
		attributes = split_attribute[seq.int(tree_start[k] + 1L, length.out = tree_start[k + 1L] - tree_start[k])]
		attributes = attributes[attributes >= 0L] + 1L
		if (type == "trees"){
			attributes = unique(attributes)
		}
		g = (k - 1L) %/% num_trees + 1L
		counts[g, ] = counts[g, ] + tabulate(attributes, nbins = p)
	}
	counts
}

# A multiclass model (format version 2): the class probabilities at the rows of new_data, as bart_machine_get_posterior()
# gives them: y_hat (nrow x K, the posterior means of the draws) and y_hat_posterior_samples (nrow x num_samples x K). For the
# full probit (multiclass_method "probit") the probabilities are simulated with num_mc normal vectors of this function's own, so
# they agree with bartMachine's (which uses response$probit_num_mc fixed vectors) to within the simulation error.
bart_export_multiclass_posterior = function(exported, new_data, num_mc = 20000L){
	exported = bart_export_read(exported)
	y_levels = exported$response$y_levels
	K = length(y_levels)
	X = bart_export_model_matrix(exported, new_data)
	mc = exported$multiclass
	sums = lapply(mc$forests, function(trees) bart_export_tree_sums(list(model = exported$model, trees = trees), X))
	n = nrow(X)
	S = exported$model$num_samples
	forest_class = mc$forest_class
	last_class = mc$last_class
	draws = array(NA_real_, c(n, S, K), dimnames = list(NULL, NULL, y_levels))
	method = mc$method
	if (method == "sequential"){
		# forest k gives P(y = forest_class[k] | y is not one of the classes before it) = pnorm(sum of its trees)
		remaining = 1
		for (k in seq_along(sums)){
			q = pmin(pmax(pnorm(sums[[k]]), 1e-14), 1 - 1e-14)
			draws[, , forest_class[k]] = q * remaining
			remaining = remaining * (1 - q)
		}
		draws[, , last_class] = remaining
	} else if (method == "probit_independent"){
		# independent utilities: P(class k) = integral of dnorm(u - g_k) prod_{j != k} pnorm(u - g_j) du
		for (i in seq_len(n)) for (s in seq_len(S)){
			g = vapply(sums, function(m) m[i, s], 0)
			p = vapply(seq_len(K), function(k) integrate(function(u) dnorm(u - g[k]) *
				apply(outer(u, g[-k], "-"), 1, function(r) prod(pnorm(r))), -Inf, Inf, rel.tol = 1e-10)$value, 0)
			draws[i, s, forest_class] = p / sum(p)
		}
	} else if (method == "logit"){
		# the sums are the log weights of the classes
		highest = do.call(pmax, sums)
		weights = lapply(sums, function(m) exp(m - highest))
		total = Reduce(`+`, weights)
		for (k in seq_along(sums)) draws[, , forest_class[k]] = weights[[k]] / total
	} else {
		# correlated utilities of the classes other than the reference (last_class), whose utility is 0
		D = length(sums)
		set.seed(1)
		z = matrix(rnorm(num_mc * D), D)
		for (s in seq_len(S)){
			e = t(chol(mc$covariances[, , s])) %*% z
			for (i in seq_len(n)){
				w = rbind(e + vapply(sums, function(m) m[i, s], 0), 0)
				draws[i, s, c(forest_class, last_class)] = tabulate(max.col(t(w), ties.method = "first"), K) / num_mc
			}
		}
	}
	y_hat = apply(draws, c(1, 3), mean)
	dim(y_hat) = c(n, K)
	colnames(y_hat) = y_levels
	list(y_hat = y_hat, X = X, y_hat_posterior_samples = draws)
}

# Version 2 with "additions" (export_format.md): what the linear part and the random intercepts add to the sum of the trees of every kept
# sample, an nrow(new_data) x num_samples matrix on the scale the trees are fitted on. The linear covariates are columns of new_data; the
# group of a row is its level of the column of the random intercepts (a level not in the training data adds nothing).
bart_export_additions_sums = function(exported, new_data){
	a = exported$additions
	fit = a$fit
	n = nrow(new_data)
	S = exported$model$num_samples
	per = fit$num_linear + (if (fit$num_groups > 0) fit$num_groups + 1 else 0) + (if (fit$num_levels > 0) fit$num_levels - 1 else 0)
	draws = matrix(fit$draws, nrow = per, ncol = S)
	out = matrix(0, n, S)
	for (j in seq_len(fit$num_linear)){
		x = as.numeric(new_data[[a$description$linear$names[j]]])
		for (s in seq_len(S)){
			out[, s] = out[, s] + (x - fit$linear_center[j]) * (draws[j, s] / fit$linear_scale[j])
		}
	}
	if (fit$num_groups > 0){
		code = match(as.character(new_data[[a$description$group$name]]), a$description$group$levels)
		known = !is.na(code)
		for (s in seq_len(S)){
			out[known, s] = out[known, s] + draws[fit$num_linear + code[known], s]
		}
	}
	if (!is.null(fit$errors)){ # nonparametric errors: the regression function has the mean of the errors of each sample
		out = sweep(out, 2, vapply(bart_export_error_samples(exported), `[[`, 0, "mean"), "+")
	}
	out
}

# A model with nonparametric errors (version 2, "additions" with fit$errors): for each sample the distribution of a new error on the scale of the trees:
# normals with the weights, means and variances of the clusters, and a t distribution around 0 with nu degrees of freedom, new_scale and new_weight. mean: that
# of the whole, which belongs to the regression function
bart_export_error_samples = function(exported){
	e = exported$additions$fit$errors
	nu = e$error_base[1]; lambda = e$error_base[2]; kappa = e$error_base[3]; n = e$error_base[4]
	ends = cumsum(e$error_num_clusters)
	clusters = matrix(e$error_clusters, nrow = 3)
	lapply(seq_along(ends), function(s){
		own = clusters[, seq.int(to = ends[s], length.out = e$error_num_clusters[s]), drop = FALSE]
		all = n + e$error_concentration[s]
		list(weight = own[1, ] / all, means = own[2, ], variances = own[3, ], new_weight = e$error_concentration[s] / all, nu = nu,
			new_scale = sqrt(lambda * (kappa + 1) / kappa), mean = sum(own[1, ] * own[2, ]) / all)
	})
}

# P(Y <= y) for a new response at each row of new_data (y: a number per row) under a model with nonparametric errors: the predictive distribution whose
# quantiles are the ends of calc_prediction_intervals()
bart_export_error_cdf = function(exported, new_data, y){
	exported = bart_export_read(exported)
	draws = bart_export_posterior(exported, new_data)$y_hat_posterior_samples
	range = exported$response$y_max - exported$response$y_min
	samples = bart_export_error_samples(exported)
	rowMeans(matrix(vapply(seq_along(samples), function(s){
		d = samples[[s]]
		e = (y - draws[, s]) / range + d$mean
		vapply(e, function(v) sum(d$weight * pnorm(v, d$means, sqrt(d$variances))) + d$new_weight * pt(v / d$new_scale, d$nu), 0)
	}, numeric(length(y))), nrow = length(y)))
}

# An ordinal model (version 2, "additions", num_levels K >= 3): the posterior means of the class probabilities at the rows of new_data, an
# nrow x K matrix: P(level k) = Phi(c_k - eta) - Phi(c_(k-1) - eta), with c_0 = -Inf, c_K = Inf and the cutpoints of every kept sample.
bart_export_ordinal_probs = function(exported, new_data){
	exported = bart_export_read(exported)
	fit = exported$additions$fit
	K = fit$num_levels
	eta = bart_export_posterior(exported, new_data)$y_hat_posterior_samples
	S = ncol(eta)
	per = length(fit$draws) / S
	cuts = matrix(fit$draws, nrow = per, ncol = S)[(per - K + 2) : per, , drop = FALSE]
	probs = matrix(0, nrow(eta), K, dimnames = list(NULL, exported$response$y_levels))
	for (s in seq_len(S)){
		below = 0
		for (k in seq_len(K)){
			upto = if (k < K) pnorm(cuts[k, s] - eta[, s]) else 1
			probs[, k] = probs[, k] + (upto - below)
			below = upto
		}
	}
	probs / S
}

# A Bayesian causal forest (version 2, "additions" with description$bcf): the draws of the treatment effect b(x) at the rows of new_data,
# which must have the column "propensity" (an nrow x num_samples matrix): the sums of the effect trees times the range of the response.
bart_export_bcf_effects = function(exported, new_data){
	exported = bart_export_read(exported)
	X = bart_export_model_matrix(exported, new_data)
	second = exported$additions$second_trees
	sums = bart_export_tree_sums(exported, X, second, second$num_trees)
	sums * (exported$response$y_max - exported$response$y_min)
}
