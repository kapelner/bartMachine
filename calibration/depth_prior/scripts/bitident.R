# Usage: Rscript bitident.R <lib> <outfile> ; fits several models with fixed seeds and saves every output
args = commandArgs(TRUE)
options(java.parameters = c("-Xmx2g", "--add-modules=jdk.incubator.vector"))
suppressMessages(library(bartMachine, lib.loc = args[1]))
set_bart_machine_num_cores(1)
ns = asNamespace("bartMachine")
grab = function(bm, Xte){
  list(yhat = if (bm$pred_type == "regression") bm$y_hat_train else bm$p_hat_train, pred = predict(bm, Xte),
       post = bart_machine_get_posterior(bm, Xte)$y_hat_posterior_samples,
       sig = if (bm$pred_type == "regression") get_sigsqs(bm, after_burn_in = FALSE, verbose = FALSE) else NULL,
       ci = calc_credible_intervals(bm, Xte),
       pi = if (bm$pred_type == "regression") calc_prediction_intervals(bm, Xte) else NULL,
       vc = get_var_counts_over_chain(bm),
       mh = ns$get_mh_acceptance_reject(bm),
       depth = ns$get_tree_depths(bm),
       nodes = ns$get_tree_num_nodes_and_leaves(bm))
}
set.seed(1); n = 300; p = 6
X = data.frame(matrix(runif(n * p), n)); y = 10*sin(pi*X[,1]*X[,2]) + 20*(X[,3]-.5)^2 + 10*X[,4] + rnorm(n)
Xte = data.frame(matrix(runif(100 * p), 100)); colnames(Xte) = colnames(X)
yc = factor(ifelse(y > median(y), "a", "b"))
res = list()
res$reg_default = grab(bartMachine(X, y, seed = 11, verbose = FALSE), Xte)
res$reg_chains = grab(bartMachine(X, y, seed = 12, num_chains = 3, verbose = FALSE), Xte)
res$reg_dispersed = grab(bartMachine(X, y, seed = 13, num_chains = 2, dispersed_starts = TRUE, verbose = FALSE), Xte)
res$reg_ab = grab(bartMachine(X, y, seed = 14, alpha = 0.8, beta = 1.5, num_chains = 2, dispersed_starts = TRUE, verbose = FALSE), Xte)
res$cls = grab(bartMachine(X, yc, seed = 15, num_chains = 2, verbose = FALSE), Xte)
res$reg_200trees = grab(bartMachine(X, y, num_trees = 200, seed = 16, verbose = FALSE), Xte)
saveRDS(res, args[2])
cat("done\n")
