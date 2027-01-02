# How often the test of check_calibration() for the coverage by the size of the prediction rejects at 5%, with right models and with a noise that grows with the mean:
#   scripts/dev/compute_slot.sh Rscript calibration/model_diagnostics/coverage_by_prediction.R OUT.csv [replications] [first seed]
# n = 300, 3 predictors, 50 trees, 250 burn-in and 1000 kept draws, 5 folds. A row per situation: the shares of data sets with p < 0.05 and p < 0.01, of `spread` and `omnibus` with
# p < 0.05, and the mean coverage of the 90% intervals in the four groups. The rule for judging it is in README.md, and was fixed before the first run.
suppressMessages(library(bartMachine))
args = commandArgs(TRUE)
reps = if (length(args) > 1) as.integer(args[2]) else 400
first = if (length(args) > 2) as.integer(args[3]) else 5000
workers = as.integer(Sys.getenv("BARTMACHINE_THREADS", "2"))

data_of = function(seed, n){
	set.seed(seed)
	X = data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
	list(X = X, f = 3 * X$x1 + 2 * sin(pi * X$x2), n = n) #from 0 to 5
}
fit = function(X, y, ...) bartMachine(X, y, num_chains = 1, seed = 1, verbose = FALSE, ...)
count = function(X, y, ...) bart_machine_count(X, y, num_chains = 1, seed = 1, ...)
growing = function(f) 0.5 + 0.4 * f #the sd of the noise, from 0.5 to 2.5

situations = list(
	"constant noise, right" = list(300, function(d) fit(d$X, d$f + rnorm(d$n))),
	"constant noise, right, n = 100" = list(100, function(d) fit(d$X, d$f + rnorm(d$n))),
	"constant noise, right, 300 new records" = list(300, function(d) fit(d$X, d$f + rnorm(d$n)), function(d) d$f + rnorm(d$n)),
	"varying noise, right" = list(300, function(d) fit(d$X, d$f + rnorm(d$n) * growing(d$f), heteroskedastic = TRUE)),
	"log response, right" = list(300, function(d) fit(d$X, exp(d$f / 2 + rnorm(d$n) / 2), response_transform = "log")),
	"nonparametric errors, exponential errors" = list(300, function(d) fit(d$X, d$f + rexp(d$n), nonparametric_errors = TRUE)),
	"right-censored, right" = list(300, function(d){
		y = d$f + rnorm(d$n)
		limit = d$f + rnorm(d$n, 1)
		fit(d$X, pmin(y, limit), censored = y > limit)
	}),
	"Poisson, right" = list(300, function(d) count(d$X, rpois(d$n, exp(d$f / 3)))),
	"negative binomial, right" = list(300, function(d) count(d$X, rnbinom(d$n, mu = exp(d$f / 3), size = 2), family = "negative_binomial")),
	"hurdle, right" = list(300, function(d) bart_machine_hurdle(d$X, ifelse(runif(d$n) < pnorm(d$f / 2 - 0.5), exp(d$f / 3 + rnorm(d$n) / 2), 0), num_chains = 1, seed = 1)),
	"noise grows with the mean, constant in the model" = list(300, function(d) fit(d$X, d$f + rnorm(d$n) * growing(d$f))),
	"the same, n = 100" = list(100, function(d) fit(d$X, d$f + rnorm(d$n) * growing(d$f)))
)
one = function(situation, r){
	d = data_of(first + r, situation[[1]])
	m = situation[[2]](d)
	if (length(situation) > 2){
		d = data_of(first + 100000 + r, situation[[1]])
		t = check_calibration(m, new_data = d$X, new_y = situation[[3]](d), seed = r, plot = FALSE)
	} else {
		t = check_calibration(m, seed = r, plot = FALSE)
	}
	shares = attr(t, "coverage_by_prediction")$coverage
	c(setNames(t$p_value, t$test), setNames(shares[1 : 4], paste0("coverage_", 1 : 4)))
}
set_bart_machine_num_cores(1)
out = do.call(rbind, lapply(names(situations), function(name){
	v = parallel::mclapply(seq_len(reps), function(r) one(situations[[name]], r), mc.cores = workers)
	bad = vapply(v, inherits, TRUE, "try-error")
	if (any(bad)) stop(name, ": ", v[[which(bad)[1]]])
	v = do.call(rbind, v)
	of_mean = function(column) round(mean(v[, column], na.rm = TRUE), 4)
	row = data.frame(situation = name, reps = reps, rejected = mean(v[, "coverage_by_prediction"] < 0.05), rejected_at_1_percent = mean(v[, "coverage_by_prediction"] < 0.01),
		spread = mean(v[, "spread"] < 0.05), omnibus = mean(v[, "omnibus"] < 0.05), coverage_1 = of_mean("coverage_1"), coverage_2 = of_mean("coverage_2"),
		coverage_3 = of_mean("coverage_3"), coverage_4 = of_mean("coverage_4"))
	cat(date(), "\n"); print(row, digits = 3)
	row
}))
write.csv(out, args[1], row.names = FALSE)
