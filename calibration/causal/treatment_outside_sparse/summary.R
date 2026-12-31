# Usage: Rscript summary.R <out dir> > summary.txt. Tables by arm (see README.md), and the rule of the README applied to each exempt arm.
# se: standard error of the bias. d_unif, d_sparse: the bias minus that of the arm uniform (sparse), paired by data set. z_unif, z_sparse: the paired
# difference of the squared errors of the ATE in its standard errors (negative: better). zp_unif: the same of the PEHE. The means weight all settings
# alike, and their standard errors are from the variation within settings.
r <- do.call(rbind, lapply(list.files(commandArgs(TRUE)[1], "^part_.*csv$", full.names = TRUE), read.csv))
r$err <- r$est - r$truth; r$cov <- r$lower <= r$truth & r$truth <= r$upper; r$found <- r$lower > 0 | r$upper < 0; r$width <- r$upper - r$lower
arms <- c("sparse", "uniform", "exempt_u", "exempt_0.2", "exempt_u_ps"); arms <- arms[arms %in% r$arm]; r <- r[order(match(r$arm, arms), r$p, r$n, r$effect, r$setting, r$rep), ]
cells <- table(paste(r$setting, r$effect, r$n, r$p), r$arm)
cat(nrow(r), "fits,", nrow(cells), "settings; data sets per setting and arm:", range(cells), "\n")
print(aggregate(secs ~ p + n + arm, r, function(v) round(mean(v), 2)), row.names = FALSE)
one <- function(d, arm, cell) { x <- d[d$arm == arm, ]
  se <- function(v) { s <- split(v, cell); sqrt(sum(vapply(s, function(w) var(w) / length(w), 0))) / length(s) }
  u <- d[d$arm == "uniform", ]; s <- d[d$arm == "sparse", ]; stopifnot(identical(x$truth, u$truth), identical(x$truth, s$truth))
  z <- function(v) if (all(v == 0)) NA else mean(v) / se(v)
  data.frame(arm = arm, n_sets = nrow(x), bias = mean(x$err), se = se(x$err), rmse = sqrt(mean(x$err^2)), cover = mean(x$cov), found = mean(x$found), width = mean(x$width),
    pehe = mean(x$pehe), d_unif = mean(x$err - u$err), se_du = se(x$err - u$err), z_unif = z(x$err^2 - u$err^2), zp_unif = z(x$pehe - u$pehe),
    d_sparse = mean(x$err - s$err), se_ds = se(x$err - s$err), z_sparse = z(x$err^2 - s$err^2), zp_sparse = z(x$pehe - s$pehe)) }
tab <- function(d) { u <- d[d$arm == "uniform", ]; cell <- paste(u$setting, u$effect, u$n, u$p); do.call(rbind, lapply(arms, function(a) one(d, a, cell))) }
show <- function(title, d) { cat("\n==", title, "\n"); print(format(tab(d), digits = 2, nsmall = 3, scientific = FALSE), row.names = FALSE) }
options(width = 240); old <- r[r$p < 100, ]; many <- r[r$p == 100, ]
for (e in unique(r$effect)) show(paste("36 settings, effect", e), old[old$effect == e, ])
if (nrow(many)) show("p = 100, all effects", many)
for (e in unique(many$effect)) show(paste("p = 100, effect", e), many[many$effect == e, ])
worst <- r[r$setting == "randomized" & r$effect == 0.5 & r$n == 200, ]
for (p in unique(r$p)) show(paste("randomized, effect 0.5, n = 200, p =", p), worst[worst$p == p, ])
for (s in unique(r$setting)) for (e in unique(r$effect)) show(paste("36 settings,", s, "effect", e), old[old$setting == s & old$effect == e, ])
for (s in unique(many$setting)) for (e in unique(r$effect)) show(paste("p = 100,", s, "effect", e), many[many$setting == s & many$effect == e, ])
for (p in c(5, 20)) for (e in unique(r$effect)) show(paste("p =", p, "effect", e), old[old$p == p & old$effect == e, ])

if (!nrow(many)) quit()   # the runs without the propensity score have no part in the rule
cat("\n== The rule\n")
t <- lapply(split(old, old$effect), tab); h <- tab(many[many$effect == 0.5, ]); all_many <- tab(many); w <- tab(worst[worst$p == 20, ])
of <- function(x, a) x[x$arm == a, ]
for (a in arms[3:5]) { x <- t[["0.5"]]; x15 <- t[["1.5"]]
  rules <- c(`1` = abs(of(x, a)$bias) <= abs(of(x, "uniform")$bias) + 0.015 && of(x, a)$cover >= 0.93 && of(w, a)$d_unif >= -0.06,
    `2` = of(h, a)$d_unif >= -0.03 && of(h, a)$cover >= 0.92, `3` = of(all_many, a)$z_unif <= -2 && of(all_many, a)$zp_unif <= -2,
    `4` = all(vapply(t, function(k) of(k, a)$rmse <= 1.03 * of(k, "uniform")$rmse && of(k, a)$pehe <= 1.03 * of(k, "uniform")$pehe, NA)),
    `5` = of(x, a)$z_sparse <= -2 && of(x15, a)$rmse <= 1.03 * of(x15, "sparse")$rmse)
  cat(sprintf("%-12s", a), paste(names(rules), ifelse(rules, "yes", "NO"), collapse = "   "), "\n") }
