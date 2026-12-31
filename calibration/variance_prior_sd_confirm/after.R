#!/usr/bin/env Rscript
# What was looked at after the results were known; no part of the rule. Usage: Rscript after.R <directory with the .rds files> <data directory of fetch.R>
args <- commandArgs(trailingOnly = TRUE)
r <- do.call(rbind, lapply(list.files(args[1], "-rep[0-9]+[.]rds$", full.names = TRUE, recursive = TRUE), readRDS)); r$key <- paste(r$id, r$rep)
pick <- function(value, trees) { a <- r[r$value == value & r$num_trees == trees, ]; a[order(a$key), ] }
show <- function(x, d = 4) sprintf("%.*f (%.*f)", d, exp(mean(x)), d, exp(mean(x)) * sd(x) / sqrt(length(x))); points <- function(x) sprintf("%.2f (%.2f)", mean(x), sd(x) / sqrt(length(x)))
info <- unique(r[c("id", "group", "domain", "n")])
cat("## 1 against the mean of the two fits at 1.5 (one more seed), over problems\n\nThe score of the two fits is averaged on the log scale, so half of the chance in the reference is gone.\n\n| mean trees | problems | CRPS | median | RMSE | trimmed log density |\n|---|---|---|---|---|---|\n")
kept <- NULL
for (trees in c(50, 200)) {
  one <- pick("1", trees); a <- pick("1.5", trees); b <- pick("again", trees); m <- function(x) as.numeric(tapply(x, one$id, mean)[info$id])
  k <- data.frame(info, crps = m(log(one$crps) - (log(a$crps) + log(b$crps)) / 2), rmse = m(log(one$rmse) - (log(a$rmse) + log(b$rmse)) / 2), ln = m(one$ln_trimmed - b$ln_trimmed / 2)); k$trees <- trees; kept <- rbind(kept, k)
  for (g in list("real", c("constant", "varying", "jump", "both"))) { u <- k[k$group %in% g, ]; cat("|", trees, "|", if (g[1] == "real") "real data" else "simulations", "|", show(u$crps), "|", sprintf("%.4f", exp(median(u$crps))), "|", show(u$rmse), "|", points(u$ln), "|\n") }
}
u <- kept[kept$group == "real" & kept$trees == 50, ]; y <- lapply(sub("^real-", "", u$id), function(n) readRDS(file.path(args[2], paste0(n, ".rds")))$y)
cat("\n## Where 1 loses, 50 mean trees, real data (same comparison)\n\n| data sets | number | CRPS | RMSE | trimmed log density |\n|---|---|---|---|---|\n")
line <- function(name, at) cat("|", name, "|", sum(at), "|", show(u$crps[at]), "|", show(u$rmse[at]), "|", points(u$ln[at]), "|\n")
for (d in unique(u$domain)) line(d, u$domain == d)
line("training rows below 400", u$n < 400); line("400 and more", u$n >= 400)
spread <- vapply(y, function(v) sd(v) / IQR(v), 0); line("sd / IQR of the response above 1", spread > 1); line("up to 1", spread <= 1)
cat(sprintf("\nrank correlation of sd / IQR of the response with the loss of log density: %.2f\n", cor(spread, -u$ln, method = "spearman")))
cat("\n## Fits whose CRPS is over 3 times that of the constant variance on the same split\n\n| problem | value | mean trees | such fits | of | largest ratio |\n|---|---|---|---|---|---|\n")
for (trees in c(50, 200)) { ref <- pick("constant", trees); for (v in c("1", "1.5", "again")) { a <- pick(v, trees); q <- a$crps / ref$crps; for (i in unique(a$id[q > 3])) cat("|", i, "|", v, "|", trees, "|", sum(q[a$id == i] > 3), "|", sum(a$id == i), "|", sprintf("%.3g", max(q[a$id == i])), "|\n") } }
