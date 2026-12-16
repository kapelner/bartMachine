# Makes tests/testthat/fixtures/bartMachine_1.4.4_serialized.rds: run with bartMachine 1.4.4 installed (from bartMachine_1.4.4.tar.gz)
args = commandArgs(TRUE)
options(java.parameters = c("-Xmx1g", "--add-modules=jdk.incubator.vector"))
library(bartMachine, lib.loc = args[1])
stopifnot(packageVersion("bartMachine", lib.loc = args[1]) == "1.4.4")
set_bart_machine_num_cores(2)
set.seed(1)
n = 30
X = data.frame(x1 = runif(n), x2 = runif(n))
y = 2 * X$x1 + rnorm(n, sd = 0.1)
y_class = factor(ifelse(X$x1 + rnorm(n, sd = 0.2) > 0.5, "yes", "no"))
bm_reg = bartMachine(X, y, num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 10, serialize = TRUE, verbose = FALSE, seed = 1)
bm_cls = bartMachine(X, y_class, num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 10, serialize = TRUE, verbose = FALSE, seed = 1)
X_new = X[1:3, ]
saveRDS(list(
	bm_reg = bm_reg, bm_cls = bm_cls, X_new = X_new,
	pred_reg = predict(bm_reg, X_new), prob_cls = predict(bm_cls, X_new, type = "prob"), sigsqs = get_sigsqs(bm_reg)
), args[2], compress = "xz")
