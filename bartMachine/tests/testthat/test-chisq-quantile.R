#The sigsq prior's lambda is set from the (1 - q) quantile of the chi-squared distribution with nu degrees of freedom.
#Up to 1.4.4 that quantile came from commons-math 2.1's inverseCumulativeProbability, which is off by up to several-fold
#for nu below about 0.5 (4x at nu = 0.2, q = 0.9) and underflows to zero for nu = 0.1 and q >= 0.9. The Java engine now
#has its own quantile, bartMachine.ChiSquaredQuantile.qchisq, checked here against R's qchisq.

chisq_grid = expand.grid(nu = c(0.1, 0.2, 0.25, 0.3, 0.5, 1, 3, 5, 10, 100), q = c(0.5, 0.75, 0.9, 0.95, 0.99))

java_qchisq = function(p, nu){
	rJava::.jcall("bartMachine/ChiSquaredQuantile", "D", "qchisq", p, nu)
}

java_lambda_quantile = function(nu, q){
	rJava::.jcall("bartMachine/bartMachine_b_hyperparams", "D", "sigsqPriorChisqQuantile", nu, 1 - q)
}

test_that("the Java chi-squared quantile agrees with qchisq to 1e-12 relative error over a grid of nu and q", {
	ours = mapply(function(nu, q) java_qchisq(1 - q, nu), chisq_grid$nu, chisq_grid$q)
	ref = qchisq(1 - chisq_grid$q, chisq_grid$nu)
	rel_err = abs(ours - ref) / ref
	expect_true(all(is.finite(ours) & ours > 0))
	expect_lt(max(rel_err), 1e-12)
	#the case from the roadmap item: commons-math gave 5.3e-10
	expect_equal(java_qchisq(0.1, 0.2), qchisq(0.1, 0.2), tolerance = 1e-12)
	expect_equal(java_qchisq(0.1, 0.2), 1.2146e-10, tolerance = 1e-4)
})

test_that("the Java chi-squared quantile handles the ends of its domain", {
	expect_identical(java_qchisq(0, 3), 0)
	expect_identical(java_qchisq(1, 3), Inf)
	expect_true(is.nan(java_qchisq(-0.1, 3)))
	expect_true(is.nan(java_qchisq(1.1, 3)))
	expect_true(is.nan(java_qchisq(0.5, 0)))
	expect_true(is.nan(java_qchisq(0.5, -1)))
	expect_true(is.nan(java_qchisq(NaN, 3)))
	#large nu and p near 1 still work
	for (nu in c(1e3, 1e4)){
		for (p in c(1e-6, 0.5, 1 - 1e-6)){
			expect_equal(java_qchisq(p, nu), qchisq(p, nu), tolerance = 1e-12, info = paste(nu, p))
		}
	}
	#a quantile too small for a double underflows to 0 (the sigsq prior then gives an R error)
	expect_identical(java_qchisq(0.1, 0.001), 0)
})

test_that("the quantile used for lambda agrees with qchisq to 1e-10 and keeps the 1.4.4 value at the defaults", {
	lam = mapply(java_lambda_quantile, chisq_grid$nu, chisq_grid$q)
	ref = qchisq(1 - chisq_grid$q, chisq_grid$nu)
	expect_lt(max(abs(lam - ref) / ref), 1e-10)
	#the default (nu, q) and the default bartMachineCV grid keep commons-math's value bit for bit, so models built with a
	#fixed seed are unchanged from 1.4.4
	for (nu_q in list(c(3, 0.9), c(3, 0.99), c(10, 0.75))){
		legacy = rJava::.jcall(
			rJava::.jnew("org/apache/commons/math/distribution/ChiSquaredDistributionImpl", nu_q[1]),
			"D", "inverseCumulativeProbability", 1 - nu_q[2])
		expect_identical(java_lambda_quantile(nu_q[1], nu_q[2]), legacy)
	}
	expect_identical(java_lambda_quantile(3, 0.9), qchisq(1 - 0.9, 3))
})

test_that("a model with nu = 0.2 or 0.1 builds and predicts", {
	set.seed(BART_TESTS$seed)
	n = 80
	X = data.frame(x1 = rnorm(n), x2 = rnorm(n))
	y = X$x1 + rnorm(n, sd = 0.3)
	for (nu in c(0.2, 0.1)){
		bart_machine = bartMachine(X, y, nu = nu, num_trees = 10, num_burn_in = 20, num_iterations_after_burn_in = 20,
			seed = BART_TESTS$seed, verbose = FALSE)
		sigsqs = get_sigsqs(bart_machine)
		expect_true(all(is.finite(sigsqs) & sigsqs > 0), info = nu)
		expect_true(all(is.finite(predict(bart_machine, X))), info = nu)
	}
})
