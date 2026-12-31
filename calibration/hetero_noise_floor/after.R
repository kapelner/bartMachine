#!/usr/bin/env Rscript
# LOOKED AT AFTERWARDS, once the rule had been applied: the fits that still explode with the floor, the floor against the constant variance, and a fit of the size of the gain without the
# exploded fits. Usage: after.R <directory of the .rds files of study.R>
r <- do.call(rbind, lapply(list.files(commandArgs(TRUE)[1], "\\.rds$", full.names = TRUE, recursive = TRUE), readRDS)); k <- paste(r$id, r$rep); con <- r[r$name == "constant", ]; at <- match(k, paste(con$id, con$rep))
r$w <- r$width / con$width[at]; r$c <- r$crps / con$crps[at]; r$m <- r$rmse / con$rmse[at]; r$exploded <- r$w > 5 | r$c > 2
cat("Exploded fits by problem and setting, where any\n\n"); t <- xtabs(exploded ~ id + name, r[r$name != "constant", ]); print(t[rowSums(t) > 0, c("none", "floor", "long_none", "long_floor", "hi_none", "hi_floor", "lo_none", "lo_floor")])
cat("\nExploded fits: by the width alone, by the CRPS alone, by both\n\n"); for (n in c("none", "floor", "long_none", "long_floor")) { q <- r[r$name == n, ]; cat(sprintf("%-10s %d %d %d; largest width / constant %.3g, largest CRPS / constant %.3g\n", n, sum(q$w > 5 & q$c <= 2), sum(q$w <= 5 & q$c > 2), sum(q$w > 5 & q$c > 2), max(q$w), max(q$c))) }
se <- function(x) sd(x) / sqrt(length(x)); show <- function(q, col) { x <- tapply(log(q[[col]]), q$id, mean); sprintf("%.3f (%.3f)", exp(mean(x)), exp(mean(x)) * se(x)) }
cat("\nAgainst the constant variance: CRPS, RMSE\n\n| problems | no floor | floor | no floor, burn-in 2500 | floor, burn-in 2500 |\n|---|---|---|---|---|\n")
for (g in c("ties sim", "ties real", "none sim", "none real")) cat("|", g, "|", paste(vapply(c("none", "floor", "long_none", "long_floor"), function(n) { q <- r[r$name == n & paste(r$group, r$kind) == g, ]; paste(show(q, "c"), show(q, "m"), sep = ", ") }, ""), collapse = " | "), "|\n")
cat("\nFloor against none, ties, only the replicates in which neither fit exploded: CRPS, RMSE\n\n")
for (p in list(c("floor", "none"), c("long_floor", "long_none"))) { a <- r[r$name == p[1] & r$group == "ties", ]; b <- r[r$name == p[2], ]; b <- b[match(paste(a$id, a$rep), paste(b$id, b$rep)), ]; ok <- !a$exploded & !b$exploded; q <- data.frame(id = a$id, c = a$crps / b$crps, m = a$rmse / b$rmse)[ok, ]; cat(sprintf("%s: %d replicates of %d problems, %s, %s\n", p[1], sum(ok), length(unique(q$id)), show(q, "c"), show(q, "m"))) }
