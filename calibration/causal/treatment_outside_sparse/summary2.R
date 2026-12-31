# Usage: Rscript summary2.R <out dir> > summary2.txt: the second study by arm, and its rule (README.md, "Second study") for exempt_u_ps. Columns as in
# summary.R, and dc_unif, se_dc: the coverage minus that of uniform, paired by data set; r_rmse, r_pehe: ratios to uniform.
r <- do.call(rbind, lapply(list.files(commandArgs(TRUE)[1], "^part_.*csv$", full.names = TRUE), read.csv))
r$err <- r$est - r$truth; r$cov <- r$lower <= r$truth & r$truth <= r$upper; r$found <- r$lower > 0 | r$upper < 0
r$cell <- paste(r$family, r$source, r$surface, r$setting, r$effect, r$n, r$p); arms <- c("sparse", "uniform", "exempt_u_ps")
r <- r[order(match(r$arm, arms), r$cell, r$rep), ]; options(width = 250)
cat(nrow(r), "fits; data sets per setting and arm:", range(table(r$cell, r$arm)), "\n")
print(aggregate(cbind(secs, treated) ~ family + n + arm, r, function(v) round(median(v), 2)), row.names = FALSE)   # medians: during six fits the machine stood still for over an hour
one <- function(d, arm) { x <- d[d$arm == arm, ]; u <- d[d$arm == "uniform", ]; stopifnot(identical(x$truth, u$truth))
  se <- function(v) { s <- split(v, x$cell); sqrt(sum(vapply(s, function(w) var(w) / length(w), 0))) / length(s) }
  z <- function(v) if (all(v == 0)) NA else mean(v) / se(v); rmse <- function(k) sqrt(mean(k$err^2))
  data.frame(arm = arm, n_sets = nrow(x), truth = mean(x$truth), bias = mean(x$err), se = se(x$err), rmse = rmse(x), cover = mean(x$cov), found = mean(x$found), pehe = mean(x$pehe), se_pehe = se(x$pehe),
    d_unif = mean(x$err - u$err), se_du = se(x$err - u$err), dc_unif = mean(x$cov - u$cov), se_dc = se(x$cov - u$cov), z_unif = z(x$err^2 - u$err^2), zp_unif = z(x$pehe - u$pehe),
    r_rmse = rmse(x) / rmse(u), r_pehe = mean(x$pehe) / mean(u$pehe)) }
tab <- function(d) do.call(rbind, lapply(arms, function(a) one(d, a)))
show <- function(d, by) for (k in unique(do.call(paste, c(d[by], sep = ", ")))) { cat("\n==", k, "\n"); print(format(tab(d[do.call(paste, c(d[by], sep = ", ")) == k, ]), digits = 2, nsmall = 3, scientific = FALSE), row.names = FALSE) }
r <- r[order(match(r$family, c("sim-binary", "sim-rare", "real-x-continuous", "real-x-binary")), match(r$effect, c("none", "small", "large"))), ]
r <- r[order(match(r$arm, arms)), ]
show(r, "family"); show(r, c("family", "effect")); show(r, c("family", "setting", "effect")); real <- startsWith(r$family, "real"); show(r[!real, ], c("family", "p", "effect"))
show(r[real, ], c("family", "surface", "effect")); show(r[real, ], c("family", "source", "effect")); show(r[real, ], c("family", "source", "surface"))

cat("\n== The rule for exempt_u_ps\n"); A <- "exempt_u_ps"; yes <- function(v) if (all(v)) "yes" else "NO"
small <- c("sim-binary" = 0.10, "sim-rare" = 0.05, "real-x-continuous" = 0.3, "real-x-binary" = 0.10)
for (f in names(small)) { d <- r[r$family == f, ]; all <- one(d, A); parts <- split(d, d$effect); e <- lapply(parts, one, A)
  coverage <- c(all$dc_unif - 1.645 * all$se_dc >= -0.02, vapply(e, function(k) k$dc_unif >= -0.02, NA))
  shrink <- vapply(split(parts$small, parts$small$setting), function(k) abs(one(k, A)$bias) <= abs(one(k, "uniform")$bias) + 0.1 * small[[f]], NA)
  m <- if (startsWith(f, "sim")) d[d$p == 100, ] else d[d$source != "ihdp", ]; m <- one(m, A)
  harm <- vapply(e, function(k) k$r_rmse <= 1.03 && k$r_pehe <= 1.03, NA)
  if (startsWith(f, "real")) harm <- c(harm, dense = one(d[d$surface == "dense", ], A)$r_rmse <= 1.03)
  cat(sprintf("%-18s 1 coverage %s (%+.3f, se %.3f)   2 shrinkage %s   3 gain %s (many covariates: RMSE x %.3f, z %.1f)   4 no harm %s %s\n", f, yes(coverage), all$dc_unif, all$se_dc, yes(shrink),
    yes(m$r_rmse <= 0.95 && m$z_unif <= -2), m$r_rmse, m$z_unif, yes(harm), if (all(harm)) "" else paste0("(", paste(names(harm)[!harm], collapse = ", "), ")"))) }
