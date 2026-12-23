# The seeded fits whose results test-fingerprints.R compares with fixtures/fingerprints.rds, bit for bit: regression, classification,
# missing data, interaction constraints, several chains, thinning, a sampled k and a model of log(y), with the current defaults, on data that
# are the same bits on every platform. Sourced by the test and by
# make_fingerprints.R. Regenerate the fixture (Rscript bartMachine/tests/testthat/fixtures/make_fingerprints.R, with the package
# installed) only together with a NEWS entry under "Changes in results": results for a fixed seed change only for documented reasons.
fingerprint_results = function(){
	set.seed(1)
	n = 120
	X = data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n), x4 = factor(sample(c("a", "b", "c"), n, TRUE)))
	#only + - * / of R's own uniform draws: sin(), exp(), log() and rnorm() (whose inversion calls log()) come from the platform's C library,
	#whose last bits differ between glibc versions, macOS and Windows, and would change y and so every fitted value
	noise = runif(n) + runif(n) + runif(n) - 1.5
	y = 10 * X$x1 * X$x2 + 20 * (X$x3 - 0.5) * (X$x3 - 0.5) + (X$x4 == "b") + noise
	y_class = factor(ifelse(y > median(y), "yes", "no"))
	X_missing = X
	X_missing$x1[sample(n, 20)] = NA
	X_missing$x3[X$x3 > 0.8 & runif(n) < 0.5] = NA
	#num_chains is given: by default a model has a chain per core, and only with a fixed number of chains are the draws the same for any
	#number of threads
	fit = function(X, y, num_chains = 1L, ...) bartMachine(X, y, num_trees = 20, num_burn_in = 50, num_samples = 200, seed = 7, verbose = FALSE,
		num_chains = num_chains, ...)
	summarise = function(m, X){
		out = list(predictions = predict(m, X))
		if (m$pred_type == "regression"){
			out$sigsqs = get_sigsqs(m, verbose = FALSE)
		}
		out
	}
	res = list()
	add = function(name, m, X){
		s = summarise(m, X)
		res[paste0(name, "_", names(s))] <<- s
	}
	add("regression", fit(X, y), X)
	add("classification", fit(X, y_class), X)
	add("missing", fit(X_missing, y, use_missing_data = TRUE), X_missing)
	add("constraints", fit(X[, 1:3], y, interaction_constraints = list(c("x1", "x2"), "x3")), X[, 1:3])
	add("chains", fit(X, y, num_chains = 2), X)
	add("thin", fit(X, y, thin = 2L), X)
	add("sample_k", fit(X, y, sample_k = TRUE), X)
	#y > -1.5, so y + 2 is positive. The logarithms, and the exponentials of the predictions and of the intervals, must be the engine's: those of the
	#platform's C library differ in the last bit
	of_log = fit(X, y + 2, response_transform = "log")
	add("log_response", of_log, X)
	res$log_response_y = of_log$y
	res$log_response_intervals = calc_prediction_intervals(of_log, X)
	res
}
