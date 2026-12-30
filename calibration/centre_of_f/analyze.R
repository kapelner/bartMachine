# Rscript analyze.R A|S|R. The rule in batch R was written and committed before any result of it was seen.
options(width = 400)
H <- "calibration/centre_of_f"; batch <- commandArgs(TRUE)[1]
runs <- lapply(list.files(file.path(H, "runs", batch), "rds$", full.names = TRUE), readRDS)
problem <- vapply(runs, `[[`, "", "problem"); rep <- vapply(runs, `[[`, 0, "rep")
val <- function(r, config, m) { v <- r$fits[[config]][[m]]; if (is.null(v)) NA_real_ else v }
get_m <- function(config, m, which = seq_along(runs)) vapply(runs[which], val, 0, config, m)
logr <- function(a, b, m, which = seq_along(runs)) if (m %in% c("ln", "ln_core")) get_m(a, m, which) - get_m(b, m, which) else log(get_m(a, m, which) / get_m(b, m, which))
se <- function(d) sd(d, na.rm = TRUE) / sqrt(sum(!is.na(d)))
f3 <- function(e, s) sprintf("%.3f (%.3f)", e, s)
ratio <- function(d) f3(exp(mean(d, na.rm = TRUE)), exp(mean(d, na.rm = TRUE)) * se(d))
diffr <- function(d) f3(mean(d, na.rm = TRUE), se(d))
show <- function(t) print(t, quote = FALSE, right = TRUE)

if (batch == "A") {
  cat(length(runs), "splits. Ratios of a measure to that of bm_midrange_distinct_all (bartMachine, sparse = FALSE), geometric means over splits, standard errors over splits; ln: difference of the mean log density.\n")
  ref <- "bm_midrange_distinct_all"; ms <- c("rmse", "mae", "medae", "rmse_core", "rmse_extreme", "rmse_rank"); cf <- names(runs[[1]]$fits)
  t <- t(sapply(cf, function(c) c(sapply(ms, function(m) ratio(logr(c, ref, m))), ln = diffr(logr(c, ref, "ln")), pooled = sprintf("%.3f", sqrt(sum(get_m(c, "rmse")^2) / sum(get_m(ref, "rmse")^2))), wins = sum(logr(c, ref, "rmse") < 0),
    cover = sprintf("%.3f", mean(get_m(c, "cover"))), width = ratio(logr(c, ref, "width")), sigma = ratio(logr(c, ref, "sigma")), rhat = sprintf("%.2f", mean(get_m(c, "rhat_sigma"))), secs = sprintf("%.1f", mean(get_m(c, "secs"))))))
  show(t)
  # the standard error corrected for the reuse of the rows (Nadeau and Bengio): var x (1 / J + n_test / n_train)
  cat("\nstochtree / bartMachine and the main factors with the corrected standard error of the log ratio:\n")
  for (p in list(c("st_mean_value", ref), c("bm_mean_distinct_all", ref), c("bm_midrange_value_all", ref), c("bm_mean_value_gp", ref), c("st_mean_value", "bm_mean_value_gp"), c("st_mean_distinct", "bm_mean_distinct_gp"), c("st_midrange_value", "st_mean_value"), c("st_mean_distinct", "st_mean_value"), c("bm_grid100", ref), c("bm_sparse_grid100", "bm_sparse"), c("bm_log", ref), c("bm_log_value", "bm_log"), c("st_min5_sampled", ref)))
    for (m in c("rmse", "mae", "rmse_core")) { d <- logr(p[1], p[2], m); s <- sqrt(var(d) * (1 / length(d) + 1 / 3)); cat(sprintf("%-20s / %-26s %-9s %.3f, 95%% interval %.2f to %.2f\n", p[1], p[2], m, exp(mean(d)), exp(mean(d) - 1.98 * s), exp(mean(d) + 1.98 * s))) }
  cat("\nShapley shares of centre, split values and moves in the log ratio of bartMachine with all of stochtree's settings to bartMachine, and what is left of stochtree:\n")
  nm <- function(ce, cu, g) paste("bm", if (ce) "mean" else "midrange", if (cu) "value" else "distinct", if (g) "gp" else "all", sep = "_")
  for (m in c("rmse", "mae", "rmse_core", "rmse_extreme", "ln")) {
    L <- function(z) logr(nm(z[1], z[2], z[3]), ref, m)
    sh <- sapply(1:3, function(i) { o <- setdiff(1:3, i); s <- 0; for (a in 0:1) for (b in 0:1) { z <- c(0, 0, 0); z[o] <- c(a, b); z1 <- z; z1[i] <- 1; s <- s + (if (a + b == 1) 1 / 6 else 1 / 3) * (if (all(z == 0)) L(z1) else L(z1) - L(z)) }; s })
    rest <- logr("st_mean_value", nm(1, 1, 1), m); tot <- logr("st_mean_value", ref, m)
    cat(sprintf("%-13s total %s = centre %s + split values %s + moves %s + rest %s\n", m, diffr(tot), diffr(sh[, 1]), diffr(sh[, 2]), diffr(sh[, 3]), diffr(rest)))
  }
}

if (batch == "S") {
  cat("RMSE of f, mean / midrange, by setting (geometric means over replicates, standard errors); d: distance of the mean of y from the midrange in prior sds at k = 2; seeds: two seeds of the midrange.\n")
  rows <- lapply(sort(unique(problem)), function(p) { w <- which(problem == p); r <- function(a, b, m = "rmse_f") ratio(logr(a, b, m, w))
    c(problem = p, reps = length(w), d = sprintf("%.2f", mean(sapply(runs[w], function(r) r$info[["distance_train"]]))), seeds = r("seed2_k2_m200", "midrange_k2_m200"), k2 = r("mean_k2_m200", "midrange_k2_m200"), k3 = r("mean_k3_m200", "midrange_k3_m200"), k5 = r("mean_k5_m200", "midrange_k5_m200"),
      m50_k2 = r("mean_k2_m50", "midrange_k2_m50"), m50_k5 = r("mean_k5_m50", "midrange_k5_m50"), median = r("median_k2_m200", "midrange_k2_m200"), grid100 = r("grid100", "midrange_k2_m200"), log = r("log", "midrange_k2_m200"), log_mean = r("log_mean", "log"),
      ln_k2 = diffr(logr("mean_k2_m200", "midrange_k2_m200", "ln", w)), cover_f_mid = sprintf("%.3f", mean(get_m("midrange_k2_m200", "cover_f", w))), cover_f_mean = sprintf("%.3f", mean(get_m("mean_k2_m200", "cover_f", w))),
      cover_f_mid_k5 = sprintf("%.3f", mean(get_m("midrange_k5_m200", "cover_f", w))), cover_f_mean_k5 = sprintf("%.3f", mean(get_m("mean_k5_m200", "cover_f", w))), k5_vs_k2 = r("midrange_k5_m200", "midrange_k2_m200")) })
  t <- do.call(rbind, rows); rownames(t) <- t[, 1]; show(t[, -1])
}

if (batch == "R") {
  in_repo <- c("ctr23_concrete_compressive_strength", "ctr23_cpu_activity", "ctr23_forest_fires", "ctr23_red_wine", "ctr23_white_wine")  # CTR23 sets that the repository has too
  sets <- sort(unique(problem)); info <- function(p, i) mean(sapply(runs[problem == p], function(r) r$info[[i]]))
  D <- data.frame(set = sets, n = sapply(sets, info, "n"), skew = sapply(sets, info, "skewness"), d = sapply(sets, info, "distance"), new = startsWith(sets, "ctr23_") & !sets %in% in_repo)
  D$dup <- D$set %in% in_repo
  L <- function(a, b, m = "rmse") sapply(sets, function(p) mean(logr(a, b, m, which(problem == p)))); Se <- function(a, b, m = "rmse") sapply(sets, function(p) se(logr(a, b, m, which(problem == p))))
  M <- "midrange_k2_m200"; X <- "mean_k2_m200"
  D$ratio <- exp(L(X, M)); D$se <- Se(X, M) * D$ratio; D$seeds <- exp(L("seed2_k2_m200", M)); D$mae <- exp(L(X, M, "mae")); D$core <- exp(L(X, M, "rmse_core")); D$ln <- L(X, M, "ln"); D$k5 <- exp(L("mean_k5_m200", "midrange_k5_m200")); D$m50 <- exp(L("mean_k2_m50", "midrange_k2_m50"))
  D$cv <- exp(L("cv_mean", "cv_midrange")); D$median <- exp(L("median_k2_m200", M)); D$grid <- exp(L("grid100", M)); D$log <- exp(L("log", M)); D$log_mae <- exp(L("log", M, "mae")); D$log_ln <- L("log", M, "ln"); D$grid_mean <- exp(L("grid100_mean", "grid100")); D$log_mean <- exp(L("log_mean", "log")); D$dense <- exp(L("dense_mean", "dense"))
  cat("Per data set, mean / midrange of the RMSE unless named (ln: difference); sorted by |d|, the distance of the mean from the midrange in prior sds at k = 2\n")
  o <- D[order(-abs(D$d)), ]; o[sapply(o, is.numeric)] <- lapply(o[sapply(o, is.numeric)], round, 3); print(o, row.names = FALSE)
  gm <- function(l) { l <- l[is.finite(l)]; if (length(l) < 2) return(c(NA, NA, NA)); s <- sd(l) / sqrt(length(l)); mean(l) + c(0, -1, 1) * qt(0.975, length(l) - 1) * s }
  g <- function(l) { v <- exp(gm(l)); sprintf("%.3f [%.3f, %.3f]", v[1], v[2], v[3]) }
  groups <- list("|d| < 0.5" = abs(D$d) < 0.5, "0.5-1" = abs(D$d) >= 0.5 & abs(D$d) < 1, ">= 1" = abs(D$d) >= 1, "all" = TRUE)
  for (which in c("all sets, without the duplicates of CTR23", "new sets only (CTR23 not in the repository)")) {
    base <- if (startsWith(which, "all")) !D$dup else D$new; cat("\n", which, ": geometric means over data sets with 95% intervals\n", sep = "")
    show(t(sapply(groups, function(G) { i <- base & G; c(sets = sum(i), sapply(c("ratio", "seeds", "mae", "core", "k5", "m50", "cv", "median", "grid", "log", "dense", "log_mean"), function(v) g(log(D[[v]][i]))), ln = { v <- gm(D$ln[i]); sprintf("%.4f [%.4f, %.4f]", v[1], v[2], v[3]) }) })))
  }
  # THE RULE. New sets decide; skewed: |d| >= 1.
  N <- D$new; sk <- N & abs(D$d) >= 1; up <- function(l) exp(gm(l)[3]); worst <- exp(L(X, M) - 2 * Se(X, M))[N]
  c1 <- c("RMSE at least 1% lower over the new sets" = exp(mean(log(D$ratio[N]))) <= 0.99, "upper 95% limit below 1" = up(log(D$ratio[N])) < 1, "no new set clearly (2 se) more than 3% worse" = !any(worst > 1.03),
    "not worse with k chosen by cross-validation" = exp(mean(log(D$cv[N]))) <= 1, "log density not lower by more than 0.01" = mean(D$ln[N]) > -0.01)
  c2 <- c("RMSE or MAE at least 2% lower over the skewed new sets, upper 95% limit below 1" = (exp(mean(log(D$ratio[sk]))) <= 0.98 && up(log(D$ratio[sk])) < 1) || (exp(mean(log(D$mae[sk]))) <= 0.98 && up(log(D$mae[sk])) < 1),
    "there at least as good as num_cuts = 100, or better in combination with it" = mean(log(D$ratio[sk])) <= mean(log(D$grid[sk])) || exp(mean(log(D$grid_mean[sk]))) <= 0.98,
    "log density not lower there" = mean(D$ln[sk]) >= 0)
  cat("\nRule, change of the default (all must hold):\n"); print(c1); cat("Rule, an option (all must hold):\n"); print(c2)
  cat("=> default:", if (all(c1)) "propose the mean" else "keep the midrange", "; option:", if (all(c2)) "propose" else "none", "\n")
}
