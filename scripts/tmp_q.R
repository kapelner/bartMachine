library(bartMachine, lib.loc = commandArgs(TRUE)[1]); set_bart_machine_num_cores(4)
set.seed(11); X <- data.frame(x1 = runif(500), x2 = runif(500)); y <- 4 * X$x1 + (0.5 + X$x1) * rexp(500)
r <- data.frame(x1 = c(0.1, 0.5, 0.9), x2 = 0.5)
for (p in c(0.05, 0.5, 0.95)) { m <- bartMachine(X, y, quantile = p, seed = 11, num_chains = 1, verbose = FALSE); cat(p, sprintf("%.15g", predict(m, r)), "\n") }
for (k in c(2, 5)) { m <- bartMachine(X, y, quantile = 0.95, k = k, num_trees = 10, num_burn_in = 20, num_iterations_after_burn_in = 20, seed = 11, num_chains = 1, verbose = FALSE); cat("short", k, sprintf("%.15g", predict(m, r)), "\n") }
cat(R.version.string, "| y", digest <- sprintf("%.15g", sum(y)), "\n")
