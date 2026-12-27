suppressMessages(library(bartMachine)); cat("bartMachine", as.character(packageVersion("bartMachine")), "\n")
set.seed(1); n <- 200; X <- as.data.frame(matrix(runif(n * 10), n)); f <- 10*sin(pi*X[,1]*X[,2]) + 20*(X[,3]-.5)^2 + 10*X[,4] + 5*X[,5]
y <- f + rnorm(n)
for (b in c(250, 2000, 5000)) {
  m <- bartMachine(X, y, num_burn_in = b, num_samples = 1000, num_chains = 4, seed = 1, verbose = FALSE)
  s <- get_sigsqs(m); ch <- matrix(s, ncol = 4)
  d <- bart_machine_convergence_diagnostics(m, num_rows = 0, verbose = FALSE)
  cat(sprintf("burn-in %4d: chain means %s; R-hat of sigsq %.2f\n", b, paste(sprintf("%.2f", colMeans(ch)), collapse = " "), d$rhat[d$quantity == "sigsq"][1]))
}
