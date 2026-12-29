# How often the checks of the predictions reject at 5% when the model is right, and when it is wrong in a known way:
#   scripts/dev/compute_slot.sh Rscript calibration/model_diagnostics/level_and_power.R OUT.csv [replications]
# n = 300, 3 predictors, 50 trees, 250 burn-in and 1000 kept draws, 5 folds. A row per situation and check: the share of data sets with p < 0.05.
suppressMessages(library(bartMachine))
args = commandArgs(TRUE)
reps = if (length(args) > 1) as.integer(args[2]) else 60
workers = as.integer(Sys.getenv("BARTMACHINE_THREADS", "2"))
n = 300

data_of = function(seed){
	set.seed(seed)
	X = data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
	list(X = X, f = 3 * X$x1 + 2 * sin(pi * X$x2))
}
fit = function(X, y, ...) bartMachine(X, y, num_chains = 1, seed = 1, verbose = FALSE, ...)
count = function(X, y, ...) bart_machine_count(X, y, num_chains = 1, seed = 1, ...)
p_calibration = function(m, s){
	t = check_calibration(m, seed = s, plot = FALSE)
	setNames(t$p_value, paste("calibration", t$test))
}
p_predictive = function(m, s, how, ...){
	t = check_posterior_predictive(m, predictions = how, seed = s, plot = FALSE, ...)
	setNames(t$p_value, paste(how, t$statistic))
}
p_regions = function(m, s) c("error_regions smallest p" = min(check_systematic_error_regions(m, seed = s, plot = FALSE)$p_value))
everything = function(m, s) c(p_calibration(m, s), p_predictive(m, s, "in_sample"), p_predictive(m, s, "out_of_fold"), p_regions(m, s))

situations = list(
	"regression, right" = function(d, s) everything(fit(d$X, d$f + rnorm(n)), s),
	"regression, exponential errors" = function(d, s) everything(fit(d$X, d$f + rexp(n)), s),
	"regression, noise grows with x1" = function(d, s) everything(fit(d$X, d$f + rnorm(n) * (0.1 + 3 * d$X$x1)), s),
	"regression without x1" = function(d, s) everything(fit(d$X[-1], d$f + rnorm(n)), s),
	"classification, right" = function(d, s){
		m = fit(d$X, factor(ifelse(runif(n) < pnorm(d$f - mean(d$f)), "yes", "no")))
		c(p_calibration(m, s), p_regions(m, s))
	},
	"Poisson, right" = function(d, s) everything(count(d$X, rpois(n, exp(d$f / 3))), s),
	"Poisson for counts with kappa = 2" = function(d, s) everything(count(d$X, rnbinom(n, mu = exp(d$f / 3), size = 2)), s),
	"negative binomial, right" = function(d, s) everything(count(d$X, rnbinom(n, mu = exp(d$f / 3), size = 2), family = "negative_binomial"), s),
	"survival, right (z of all subjects)" = function(d, s){
		event = rexp(n, exp(d$f - 4))
		limit = rexp(n, 0.3)
		e = check_survival_predictions(bart_machine_survival(d$X, ceiling(4 * pmin(event, limit)) / 4, event <= limit, num_chains = 1, seed = 1), seed = s, plot = FALSE)
		setNames(e$risk_groups$p_value, c("group 1", "group 2", "group 3", "all"))
	}
)
set_bart_machine_num_cores(1)
out = do.call(rbind, lapply(names(situations), function(name){
	p = parallel::mclapply(seq_len(reps), function(r) situations[[name]](data_of(1000 + r), r), mc.cores = workers)
	bad = vapply(p, inherits, TRUE, "try-error")
	if (any(bad)) stop(name, ": ", p[[which(bad)[1]]])
	p = do.call(rbind, p)
	data.frame(situation = name, check = colnames(p), rejected = colMeans(p < 0.05), reps = reps, row.names = NULL)
}))
write.csv(out, args[1], row.names = FALSE)
print(out, digits = 2)
