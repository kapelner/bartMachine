# How often the tests of check_calibration() on new data reject at 5%: location, spread, skewness and omnibus (classification: location and spread), with right and with wrong models:
#   scripts/dev/compute_slot.sh Rscript calibration/model_diagnostics/new_data_level.R OUT.csv [replications] [first seed] [regular expression of situations]
# 3 predictors, 50 trees, 250 burn-in and 1000 kept draws, one chain. A row per situation and test. The rule for judging is in README.md, and was fixed before the first run.
suppressMessages(library(bartMachine))
args = commandArgs(TRUE)
reps = if (length(args) > 1) as.integer(args[2]) else 400
first = if (length(args) > 2) as.integer(args[3]) else 300000
only = if (length(args) > 3) args[4] else "."
workers = as.integer(Sys.getenv("BARTMACHINE_THREADS", "2"))

data_of = function(seed, n){
	set.seed(seed)
	X = data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
	list(X = X, f = 3 * X$x1 + 2 * sin(pi * X$x2), n = n) #from 0 to 5
}
fit = function(X, y, ...) bartMachine(X, y, num_chains = 1, seed = 1, verbose = FALSE, ...)
count = function(X, y, ...) bart_machine_count(X, y, num_chains = 1, seed = 1, ...)
growing = function(f) 0.5 + 0.4 * f
normal = function(d) d$f + rnorm(d$n)
levels_of = function(d) factor(1 + (d$f + rlogis(d$n) > 2) + (d$f + rlogis(d$n) > 3.5), levels = 1 : 3, labels = c("a", "b", "c"))
# training records, new records, the response of the training data, that of the new data (the same if the model is right), the fit
s = function(n, m, y, model = fit, new_y = y) list(n = n, m = m, y = y, model = model, new_y = new_y)
situations = list(
	"right: constant noise, 300 new" = s(300, 300, normal),
	"right: constant noise, 20 new" = s(300, 20, normal),
	"right: constant noise, 50 new" = s(300, 50, normal),
	"right: constant noise, 3000 new" = s(300, 3000, normal),
	"right: constant noise, 100 training, 300 new" = s(100, 300, normal),
	"right: constant noise, 1000 training, 300 new" = s(1000, 300, normal),
	"right: varying noise" = s(300, 300, function(d) d$f + rnorm(d$n) * growing(d$f), function(X, y) fit(X, y, heteroskedastic = TRUE)),
	"right: log response" = s(300, 300, function(d) exp(d$f / 2 + rnorm(d$n) / 2), function(X, y) fit(X, y, response_transform = "log")),
	"right: nonparametric errors, normal errors" = s(300, 300, normal, function(X, y) fit(X, y, nonparametric_errors = TRUE)),
	"right: right-censored" = s(300, 300, function(d) cbind(d$f + rnorm(d$n), d$f + rnorm(d$n, 1)), function(X, y) fit(X, pmin(y[, 1], y[, 2]), censored = y[, 1] > y[, 2])),
	"right: Poisson" = s(300, 300, function(d) rpois(d$n, exp(d$f / 3)), count),
	"right: negative binomial" = s(300, 300, function(d) rnbinom(d$n, mu = exp(d$f / 3), size = 2), function(X, y) count(X, y, family = "negative_binomial")),
	"right: hurdle" = s(300, 300, function(d) ifelse(runif(d$n) < pnorm(d$f / 2 - 0.5), exp(d$f / 3 + rnorm(d$n) / 2), 0),
		function(X, y) bart_machine_hurdle(X, y, num_chains = 1, seed = 1)),
	"right: binary" = s(300, 300, function(d) factor(ifelse(runif(d$n) < pnorm(d$f / 2 - 1.3), "yes", "no"), levels = c("yes", "no"))),
	"right: three classes" = s(300, 300, levels_of),
	"right: ordinal" = s(300, 300, function(d) factor(c("a", "b", "c")[1 + (d$f + rnorm(d$n) > 2) + 0], levels = c("a", "b", "c"))),
	"wrong: exponential errors" = s(300, 300, function(d) d$f + rexp(d$n)),
	"wrong: overdispersed counts" = s(300, 300, function(d) rnbinom(d$n, mu = exp(d$f / 3), size = 2), count),
	"wrong: the new responses are 0.4 higher" = s(300, 300, normal, new_y = function(d) normal(d) + 0.4),
	"wrong: the new noise is 1.4 times as large" = s(300, 300, normal, new_y = function(d) d$f + 1.4 * rnorm(d$n))
)
situations[["right: ordinal"]] = s(300, 300, function(d){ #one latent variable with two cut points
	z = d$f + rnorm(d$n)
	factor(ifelse(z < 2, "a", ifelse(z < 3.5, "b", "c")), levels = c("a", "b", "c"), ordered = TRUE)
})
one = function(s, r){
	d = data_of(first + r, s$n)
	m = s$model(d$X, s$y(d))
	d = data_of(first + 100000 + r, s$m)
	y = s$new_y(d)
	upper = NULL
	if (is.matrix(y)){
		upper = ifelse(y[, 1] > y[, 2], Inf, y[, 1])
		y = pmin(y[, 1], y[, 2])
	}
	t = check_calibration(m, new_data = d$X, new_y = y, new_y_upper = upper, seed = r, plot = FALSE)
	setNames(t$p_value, if (is.null(t$level)) t$test else paste(t$test, t$level))
}
set_bart_machine_num_cores(1)
out = do.call(rbind, lapply(grep(only, names(situations), value = TRUE), function(name){
	v = parallel::mclapply(seq_len(reps), function(r) one(situations[[name]], r), mc.cores = workers)
	bad = vapply(v, inherits, TRUE, "try-error")
	if (any(bad)) stop(name, ": ", v[[which(bad)[1]]])
	v = do.call(rbind, v)
	rows = data.frame(situation = name, test = colnames(v), reps = reps, rejected = colMeans(v < 0.05, na.rm = TRUE), rejected_at_1_percent = colMeans(v < 0.01, na.rm = TRUE), row.names = NULL)
	cat(date(), "\n"); print(rows, digits = 3)
	rows
}))
write.csv(out, args[1], row.names = FALSE)
