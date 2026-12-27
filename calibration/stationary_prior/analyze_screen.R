#!/usr/bin/env Rscript
# Tables of the screening. Usage: analyze_screen.R <trajectory dir> <screen dir> <results dir>
args <- commandArgs(trailingOnly = TRUE)
read_all <- function(dir) do.call(rbind, lapply(list.files(dir, "[.]csv$", full.names = TRUE), read.csv))
options(width = 200)
num <- function(d) { i <- vapply(d, is.numeric, TRUE); d[i] <- lapply(d[i], signif, 5); d }

tr <- read_all(args[1])
key <- c("sim", "setting", "n", "arm", "rep")
# every quantity relative to the default run (window 0) of the arm base on the same data
b0 <- tr[tr$arm == "base" & tr$window == 0, c("sim", "setting", "n", "rep", "rmse")]; names(b0)[5] <- "rmse0"
tr <- merge(tr, b0)
tr$ratio <- tr$rmse / tr$rmse0
block <- cut(tr$window, c(-2, -1, 0, 2, 5, 10, 15, 20), labels = c("half2_pooled", "default", "w01_02", "w03_05", "w06_10", "w11_15", "w16_20"))
agg <- aggregate(cbind(ratio, cov_pi, sigsq) ~ block + arm + n + setting + sim, cbind(tr, block), mean, na.action = na.pass)
cat("Trajectories (", unique(tr$sweeps), " sweeps per chain, windows of 1/20): test RMSE / today's default at burn-in 250, coverage, sigma^2; mean over data sets\n", sep = "")
for (v in c("ratio", "cov_pi", "sigsq")) { cat("\n", v, "\n"); w <- reshape(agg[, c("sim", "setting", "n", "arm", "block", v)], idvar = c("sim", "setting", "n", "arm"), timevar = "block", direction = "wide")
  names(w) <- sub(paste0("^", v, "[.]"), "", names(w)); w[-(1:4)] <- round(w[-(1:4)], 3); print(w[rowSums(!is.na(w[-(1:4)])) > 0, ], row.names = FALSE) }
write.csv(num(agg), file.path(args[3], "trajectories.csv"), row.names = FALSE)

s <- read_all(args[2])
ref <- s[s$arm == "base" & s$fit == "short", c("sim", "setting", "n", "rep", "metric", "value")]; names(ref)[6] <- "ref"
s <- merge(s, ref)
ratio <- s$metric %in% c("rmse_f", "rmse_y", "iscore_pi", "rmse_p", "brier", "log_loss", "mae_p", "secs", "width_pi", "width_ci")
s$cmp <- ifelse(ratio, log(s$value / s$ref), s$value - s$ref)
g <- c("arm", "fit", "metric", "sim", "n", "setting")
cell <- aggregate(cbind(value, cmp) ~ ., s[, c(g, "value", "cmp")], mean)
cell$se <- aggregate(cmp ~ ., s[, c(g, "cmp")], function(v) sd(v) / sqrt(length(v)))$cmp
cell$scale <- ifelse(cell$metric %in% unique(s$metric[ratio]), "ratio", "difference")
cell$cmp <- ifelse(cell$scale == "ratio", exp(cell$cmp), cell$cmp)
write.csv(num(cell), file.path(args[3], "screen.csv"), row.names = FALSE)
# pooled over the simulations of one n: mean over the cells, SE from the cells' SEs (the replicates of different cells are independent)
cl <- cell; i <- cl$scale == "ratio"; cl$l <- cl$cmp; cl$l[i] <- log(cl$cmp[i])
cat("\nScreening, against today's default at burn-in 250 on the same data (ratio for errors and times, difference for coverage), pooled over the simulations\n")
for (st in c("regression", "classification")) {
  mets <- if (st == "regression") c("rmse_f", "iscore_pi", "cov_pi", "cov_ci", "sigsq", "secs") else c("rmse_p", "brier", "log_loss", "cov_ci", "secs")
  for (n in sort(unique(cl$n))) {
    x <- cl[cl$setting == st & cl$n == n, ]
    rows <- lapply(c("base", setdiff(unique(x$arm), "base")), function(a) lapply(intersect(c("short", "long", "long_spread"), x$fit), function(b) {
      out <- data.frame(arm = a, fit = b)
      for (m in mets) { y <- x[x$arm == a & x$fit == b & x$metric == m, ]; e <- mean(y$l); se <- sqrt(sum(y$se^2)) / nrow(y)
        out[[m]] <- if (y$scale[1] == "ratio") sprintf("%.3f (%.3f)", exp(e), se * exp(e)) else if (m == "sigsq") sprintf("%.2f", mean(y$value)) else sprintf("%.3f (%.3f)", mean(y$value), se) }
      out }))
    cat("\n", st, "n =", n, "\n"); print(do.call(rbind, unlist(rows, recursive = FALSE)), row.names = FALSE)
    # the error per function
    y <- x[x$metric == mets[1], ]; y$txt <- sprintf("%.3f (%.3f)", y$cmp, y$se * y$cmp)
    w <- reshape(y[, c("arm", "fit", "sim", "txt")], idvar = c("arm", "fit"), timevar = "sim", direction = "wide"); names(w) <- sub("^txt[.]sim-", "", names(w))
    w <- w[order(match(w$arm, c("base", unique(w$arm))), match(w$fit, c("short", "long", "long_spread"))), ]
    cat("\n ", mets[1], "per function\n"); print(w, row.names = FALSE)
  }
}

cat("\nAveraging error: error of the long chains with 250 consecutive draws per chain / with as many draws spread over 10,000 sweeps, paired\n")
raw <- read_all(args[2]); raw <- raw[raw$metric %in% c("rmse_f", "rmse_p"), ]
p <- merge(raw[raw$fit == "long", ], raw[raw$fit == "long_spread", ], by = c("sim", "setting", "n", "rep", "arm", "metric")); p$l <- log(p$value.x / p$value.y)
a <- aggregate(l ~ arm + sim + n + setting, p, function(v) c(mean(v), sd(v) / sqrt(length(v))))
a <- data.frame(a[1:4], ratio = round(exp(a$l[, 1]), 3), se = round(a$l[, 2] * exp(a$l[, 1]), 3)); print(a, row.names = FALSE)
write.csv(a, file.path(args[3], "averaging_error.csv"), row.names = FALSE)
