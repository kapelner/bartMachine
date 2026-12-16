# Checks that the grow/prune ratios target the chosen tree prior: with k huge the leaf prior variance is ~0, the
# likelihood ratio is ~0, so the posterior over tree shapes is the prior. Compares MCMC depth distributions with direct
# Galton-Watson simulation of the prior (data constraints are negligible at n = 2000).
options(java.parameters = c("-Xmx2g", "--add-modules=jdk.incubator.vector"))
suppressMessages(library(bartMachine, lib.loc = "/home/kapelner/workspace/bartMachine/.agent_work/depth_prior/lib_new"))
set_bart_machine_num_cores(1, verbose = FALSE)
ns = asNamespace("bartMachine")
psplit = function(arm, d) if (arm$tp == "cgm") arm$a / (1 + d)^2 else arm$a * arm$g^d
sim_tree = function(arm){ grow = function(d){ if (runif(1) < psplit(arm, d)) { l = grow(d+1); r = grow(d+1); c(max(l[1], r[1]), l[2] + r[2]) } else c(d, 1) }; grow(0) }
set.seed(3); n = 2000; X = data.frame(matrix(runif(n * 5), n)); y = rnorm(n)
arms = list(cgm = list(tp = "cgm", a = .95, g = .5), exp95_50 = list(tp = "exponential", a = .95, g = .5),
            exp95_25 = list(tp = "exponential", a = .95, g = .25), exp30_30 = list(tp = "exponential", a = .3, g = .3))
for (nm in names(arms)) { arm = arms[[nm]]
  m = bartMachine(X, y, num_trees = 20, num_burn_in = 500, num_iterations_after_burn_in = 4000, k = 1e5, seed = 5,
    verbose = FALSE, tree_prior = arm$tp, alpha = arm$a, depth_decay = arm$g, run_in_sample = FALSE)
  d = as.vector(ns$get_tree_depths(m))
  s = t(replicate(40000, sim_tree(arm)))
  tab = function(v) round(table(factor(pmin(v, 5), levels = 0:5)) / length(v), 3)
  cat(sprintf("%-9s mean depth MCMC %.3f prior %.3f\n", nm, mean(d), mean(s[,1])))
  cat("  depth 0..5+ MCMC :", tab(d), "\n  depth 0..5+ prior:", tab(s[,1]), "\n")
  cat(sprintf("  P(depth 1 | not stump): MCMC %.3f prior %.3f;  stump odds prior/MCMC %.2f (1/P(prune) = %.2f)\n",
    mean(d[d > 0] == 1), mean(s[s[,1] > 0, 1] == 1), (mean(s[,1] == 0) / mean(s[,1] > 0)) / (mean(d == 0) / mean(d > 0)), 9 / 2.5))
}
