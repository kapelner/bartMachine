# Calibration study of bart_machine_causal() against the known truth and against bartCause on the same data.
# Run from a copy: scripts/dev/run_copy.sh $TMPDIR/causal_runs calibration/causal/run_study.R [num_reps]
# Writes RUN_DIR/results.csv (a row per data set, setting and method) and RUN_DIR/summary.csv.
suppressPackageStartupMessages({library(bartMachine); library(bartCause)})
args = commandArgs(trailingOnly = TRUE)
num_reps = if (length(args) >= 1) as.integer(args[1]) else 100
out_dir = Sys.getenv("RUN_DIR", ".")
threads = 4
set_bart_machine_num_cores(threads)

# Three data-generating processes, n = 500, p = 5:
#  "hill": a nonlinear response surface, moderate confounding through x1 and x2, a heterogeneous effect;
#  "targeted": targeted selection as in Hahn, Murray & Carvalho (2020): the probability of treatment rises with the prognostic
#    function mu(x), which is where regularization-induced confounding appears and the propensity score should help;
#  "binary": a binary response, P(y = 1) = Phi(mu(x) + tau(x) z), effects on the probability scale.
simulate = function(setting, n = 500){
	X = data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = runif(n), x4 = rbinom(n, 1, 0.5), x5 = runif(n))
	mu = function(X) 1 + 2 * sin(X$x1) + X$x2^2 / 2 + 2 * X$x3 * X$x4
	tau = function(X) 1 + 0.5 * X$x2 + X$x5
	if (setting == "hill"){
		e = pnorm(-0.2 + 0.6 * X$x1 - 0.4 * X$x2)
	} else if (setting == "targeted"){
		m = mu(X)
		e = 0.8 * pnorm(3 * (m - mean(m)) / sd(m) - 0.5 * X$x1) + 0.05 + runif(n) / 10
	} else {
		e = pnorm(-0.2 + 0.6 * X$x1 - 0.4 * X$x2)
	}
	z = rbinom(n, 1, e)
	if (setting == "binary"){
		a = (mu(X) - 2) / 2
		b = (mu(X) - 2) / 2 + tau(X) / 2
		y = factor(rbinom(n, 1, pnorm(ifelse(z == 1, b, a))), levels = 0:1)
		ite = pnorm(b) - pnorm(a)
	} else {
		y = mu(X) + tau(X) * z + rnorm(n)
		ite = tau(X)
	}
	list(X = X, z = z, y = y, ite = ite)
}

# the posterior draws of the individual effects (n x draws) of each method
fit_bartmachine = function(d, propensity, seed){
	fit = bart_machine_causal(d$X, d$z, d$y, propensity = propensity, seed = seed)
	list(icate = fit$cate_draws, flagged = fit$cate$flagged)
}
fit_bartcause = function(d, seed){
	y = if (is.factor(d$y)) as.integer(d$y == "1") else d$y
	fit = bartc(y, d$z, d$X, seed = seed, verbose = FALSE, n.threads = threads)
	list(icate = t(extract(fit, type = "icate")), flagged = rep(FALSE, nrow(d$X)))
}

metrics = function(icate, d){
	z = d$z
	out = list()
	for (est in c("ATE", "ATT", "ATC")){
		units = switch(est, ATE = rep(TRUE, length(z)), ATT = z == 1, ATC = z == 0)
		draws = colMeans(icate[units, , drop = FALSE])
		truth = mean(d$ite[units])
		q = quantile(draws, c(0.025, 0.975), names = FALSE)
		out[[paste0(est, "_est")]] = mean(draws)
		out[[paste0(est, "_truth")]] = truth
		out[[paste0(est, "_covered")]] = q[1] <= truth && truth <= q[2]
		out[[paste0(est, "_width")]] = q[2] - q[1]
	}
	cate = rowMeans(icate)
	ci = matrixStats::rowQuantiles(icate, probs = c(0.025, 0.975))
	out$cate_rmse = sqrt(mean((cate - d$ite)^2))
	out$cate_coverage = mean(ci[, 1] <= d$ite & d$ite <= ci[, 2])
	out$cate_width = mean(ci[, 2] - ci[, 1])
	as.data.frame(out)
}

rows = list()
for (rep in seq_len(num_reps)){
	for (setting in c("hill", "targeted", "binary")){
		set.seed(1000 * rep + match(setting, c("hill", "targeted", "binary")))
		d = simulate(setting)
		for (method in c("bartMachine_ps", "bartMachine_nops", "bartCause")){
			t0 = proc.time()[["elapsed"]]
			r = switch(method,
				bartMachine_ps = fit_bartmachine(d, TRUE, rep),
				bartMachine_nops = fit_bartmachine(d, FALSE, rep),
				bartCause = fit_bartcause(d, rep))
			secs = proc.time()[["elapsed"]] - t0
			rows[[length(rows) + 1]] = data.frame(rep = rep, setting = setting, method = method, secs = secs,
				num_flagged = sum(r$flagged), metrics(r$icate, d))
		}
	}
	results = do.call(rbind, rows)
	write.csv(results, file.path(out_dir, "results.csv"), row.names = FALSE)
	cat("rep", rep, "done\n")
}

# coverage with a binomial 95% interval (Wilson), means with +/- 2 standard errors
summarize = function(results){
	parts = split(results, list(results$setting, results$method), drop = TRUE)
	do.call(rbind, lapply(parts, function(r){
		cov = function(x){ p = mean(x); k = sum(x); n = length(x); ci = prop.test(k, n)$conf.int; sprintf("%.3f [%.3f, %.3f]", p, ci[1], ci[2]) }
		ms = function(x) sprintf("%.4f (%.4f)", mean(x), sd(x) / sqrt(length(x)))
		data.frame(setting = r$setting[1], method = r$method[1], reps = nrow(r),
			ATE_coverage = cov(r$ATE_covered), ATT_coverage = cov(r$ATT_covered), ATC_coverage = cov(r$ATC_covered),
			ATE_bias = ms(r$ATE_est - r$ATE_truth), ATE_rmse = sprintf("%.4f", sqrt(mean((r$ATE_est - r$ATE_truth)^2))),
			ATE_width = ms(r$ATE_width), cate_rmse = ms(r$cate_rmse), cate_coverage = ms(r$cate_coverage),
			cate_width = ms(r$cate_width), secs = sprintf("%.2f", mean(r$secs)), mean_flagged = sprintf("%.1f", mean(r$num_flagged)))
	}))
}
s = summarize(results)
write.csv(s, file.path(out_dir, "summary.csv"), row.names = FALSE)
print(s, right = FALSE)
