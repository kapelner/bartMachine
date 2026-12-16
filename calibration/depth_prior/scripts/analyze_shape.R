# Isolates the depth-decay shape at equal root split probability: exp30_30 (0.3^(d+1)) vs cgm30 (0.3 (1+d)^-2),
# and exp95_25 vs cgm (both 0.95 at the root, equal at depth 1)
files <- list.files("/home/kapelner/workspace/bartMachine/.agent_work/depth_prior/results/raw", "^task_.*\\.rds$", full.names = TRUE)
d <- do.call(rbind, lapply(files, readRDS))
d$cell <- with(d, ifelse(kind == "sim", paste0(what, " n=", n, ifelse(m == 50, " m=50", "")), what))
w <- reshape(d[, c("cell", "setting", "rep", "metric", "arm", "value")], idvar = c("cell", "setting", "rep", "metric"), timevar = "arm", direction = "wide")
names(w) <- sub("^value\\.", "", names(w)); w <- w[complete.cases(w), ]
se <- function(v) sd(v) / sqrt(length(v))
for (met in c("rmse_f", "rmse_y", "brier")) {
  x <- w[w$metric == met & (met != "rmse_y" | w$setting == "real-regression"), ]
  cat("\n##", met, ": paired ratio exp30_30 / cgm30 and exp95_25 / cgm (SE)\n\n| cell | reps | exp30_30/cgm30 | exp95_25/cgm |\n|---|---|---|---|\n")
  for (cl in unique(x$cell)) { y <- x[x$cell == cl, ]; r1 <- y$exp30_30 / y$cgm30; r2 <- y$exp95_25 / y$cgm
    cat(sprintf("| %s | %d | %.3f (%.3f) | %.3f (%.3f) |\n", cl, nrow(y), mean(r1), se(r1), mean(r2), se(r2))) }
  g1 <- exp(mean(log(tapply(x$exp30_30 / x$cgm30, x$cell, mean)))); g2 <- exp(mean(log(tapply(x$exp95_25 / x$cgm, x$cell, mean))))
  cat(sprintf("| geometric mean over cells | | %.3f | %.3f |\n", g1, g2))
}
x <- w[w$metric == "cov_ci_f", ]
cat("\n## cov_ci_f: paired difference exp30_30 - cgm30 (pp), mean over cells:", sprintf("%+.2f", 100 * mean(tapply(x$exp30_30 - x$cgm30, x$cell, mean))), "\n")
