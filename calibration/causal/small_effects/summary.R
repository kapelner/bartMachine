# Usage: Rscript summary.R <out dir> > summary.txt. _T: sparse = TRUE, _F: FALSE. diff: the bias with TRUE minus that with FALSE, paired by data set,
# with its standard error se; se_bias_T, se_bias_F: standard errors of the biases; z_mse: the paired difference of the squared errors in its
# standard errors (positive: TRUE is worse); reject: the share of 95% intervals that exclude 0; pehe: the RMSE of the individual effects.
r <- do.call(rbind, lapply(list.files(commandArgs(TRUE)[1], "^part_.*csv$", full.names = TRUE), read.csv))
r$err <- r$est - r$truth; r$cov <- r$lower <= r$truth & r$truth <= r$upper; r$reject <- r$lower > 0 | r$upper < 0; r$width <- r$upper - r$lower
cat(nrow(r), "fits; per cell:", range(table(r$setting, r$effect, r$n, r$p, r$propensity, r$sparse)), " seconds per fit:", round(mean(r$secs), 2), "\n")
tab <- function(d, by) {
  k <- interaction(d[by], drop = TRUE, lex.order = TRUE)
  do.call(rbind, lapply(split(d, k), function(x) {
    x <- x[order(x$setting, x$effect, x$n, x$p, x$rep), ]; s <- x[x$sparse, ]; u <- x[!x$sparse, ]
    dd <- s$err - u$err; dm <- s$err^2 - u$err^2; se <- function(v) sd(v) / sqrt(length(v))
    data.frame(x[1, by, drop = FALSE], n_sets = nrow(s), bias_T = mean(s$err), se_bias_T = se(s$err), bias_F = mean(u$err), se_bias_F = se(u$err), diff = mean(dd), se = se(dd), rmse_T = sqrt(mean(s$err^2)),
      rmse_F = sqrt(mean(u$err^2)), z_mse = mean(dm) / se(dm), cover_T = mean(s$cov), cover_F = mean(u$cov), reject_T = mean(s$reject), reject_F = mean(u$reject), pehe_T = mean(s$pehe), pehe_F = mean(u$pehe))
  }))
}
options(width = 240)
for (ps in c(TRUE, FALSE)) { d <- r[r$propensity == ps, ]; cat("\n=== propensity =", ps, "\n")
  for (by in list("effect", c("setting", "effect"), c("p", "effect"), c("n", "effect"), if (ps) c("setting", "effect", "n", "p"))) if (!is.null(by)) print(format(tab(d, by), digits = 2, nsmall = 3), row.names = FALSE) }
