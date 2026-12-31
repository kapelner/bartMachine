#!/usr/bin/env Rscript
# The spread over seeds: one fixed training set and test set per data set, SEEDS fits of each arm. Usage: seeds.R <out dir> <repository root> <data dir> <seeds>
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "setup.R")); SEEDS <- as.integer(args[4])
names_ <- c("friedman1000", "p100", "step1000", "binfriedman1000", "ctr23_361237", "ctr23_361234", "ctr23_361256", "ctr23_361619", "pmlb_credit_approval_germany", "pmlb_spectf")
unit <- function(u) {
  d <- get_data(u$name, 1L); A <- arms_for(draws_of(d$type))[c("c1", "c2", "c4", "c8", "c16", "L1", "L4")]
  do.call(rbind, lapply(names(A), function(a) {
    one <- lapply(seq_len(SEEDS), function(s) { m <- fit_model(d, A[[a]], 1000L * match(a, names(A)) + s); list(p = if (d$type == "bin") p_one(m, d$Xt) else predict(m, d$Xt, verbose = FALSE), v = get_var_props_over_chain(m, "splits"), t = get_var_props_over_chain(m, "trees"), e = metrics(m, d)[["error"]]) })
    P <- vapply(one, `[[`, numeric(nrow(d$Xt)), "p"); common <- names(one[[1]]$v); V <- vapply(one, function(o) o$v[common], numeric(length(common))); T <- vapply(one, function(o) o$t[common], numeric(length(common)))
    top <- common[order(-rowMeans(V))[1:3]]; rank1 <- table(common[apply(V, 2, which.max)])
    v <- c(pred_sd = sqrt(mean(apply(P, 1, var))) / (if (d$type == "bin") 1 else sd(d$y)), error_mean = mean(vapply(one, `[[`, 0, "e")), error_sd = sd(vapply(one, `[[`, 0, "e")), split_prop_sd = sqrt(mean(apply(V, 1, var))), split_prop_sd_top3 = sqrt(mean(apply(V[top, , drop = FALSE], 1, var))),
      split_prop_mean_top3 = mean(V[top, ]), tree_prop_sd = sqrt(mean(apply(T, 1, var))), same_top_variable = max(rank1) / SEEDS)
    data.frame(data = u$name, arm = a, metric = names(v), value = unname(v)) }))
}
run_units(lapply(names_, function(n) list(id = n, name = n)), unit, args[1])
