#!/usr/bin/env Rscript
# Held-out loss of every way to run the model, as a ratio to today's default (4 chains, burn-in 250, 1,000 draws) on the same data, and its work in iterations of one chain. Usage: compare.R <dir with truth, rule1, rule2 .csv.gz>
a <- commandArgs(trailingOnly = TRUE); here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "stop_rules.R"))
rd <- function(n) read.csv(file.path(a[1], paste0(n, ".csv.gz"))); truth <- rd("truth"); r1 <- rd("rule1"); r2 <- rd("rule2"); options(width = 200); key <- c("cell", "set", "C", "group")
r1 <- r1[r1$window == "doubled", ]; r1 <- r1[do.call(order, r1[c(key, "checkpoint")]), ]; r2 <- r2[do.call(order, r2[c(key, "start", "draws")]), ]
TOLS <- c(0.001, 0.002); id1 <- do.call(paste, r1[key]); id2 <- do.call(paste, r2[key])
end_of <- function(d, tol) { id <- do.call(paste, d[key]); if (is.null(tol)) return(d[d$draws == 1000, ]); ok <- d$gap <= tol; hit <- which(ok & c(FALSE, head(ok, -1)) & c(FALSE, head(id, -1) == id[-1]) & d$draws >= 1000)
  u <- unique(id); k <- hit[match(u, id[hit])]; d[ifelse(is.na(k), length(id) + 1L - match(u, rev(id)), k), ] }
ways <- list(); put <- function(name, d) ways[[length(ways) + 1]] <<- cbind(way = name, d[c(key, "start", "draws", "loss", "cover")])
d250 <- r2[r2$start == 250, ]; put("burn-in 250, 1,000 draws", end_of(d250, NULL)); put("burn-in 16,000, 1,000 draws", end_of(r2[r2$start == 16000, ], NULL))
for (tol in TOLS) { put(sprintf("burn-in 250, rule 2 (%g)", tol), end_of(d250, tol))
  ok <- logical(nrow(r1)); for (C in unique(r1$C)) { i <- r1$C == C; ok[i] <- passes(r1[i, ], C, tol, limit = "t_top") }
  s <- r1[ok, ]; s <- s[!duplicated(do.call(paste, s[key])), ]; st <- s$checkpoint[match(id2, do.call(paste, s[key]))]; st[is.na(st)] <- 16000      # gives up at 16,000
  after <- r2[r2$start == st, ]; put(sprintf("rule 1 (%g), 1,000 draws", tol), end_of(after, NULL)); put(sprintf("rule 1, then rule 2 (%g)", tol), end_of(after, tol)) }
w <- do.call(rbind, ways); w$work <- w$C * w$start + w$draws; b <- aggregate(loss ~ cell + set, w[w$C == 4 & w$way == "burn-in 250, 1,000 draws", ], mean); m <- aggregate(cbind(loss, cover, work, draws) ~ way + C + cell + set, w, mean, na.action = na.pass)
m$ratio <- log(m$loss / b$loss[match(paste(m$cell, m$set), paste(b$cell, b$set))]); secs <- aggregate(fit_secs ~ cell, truth, mean)
out <- do.call(rbind, by(m, m[c("C", "way", "cell")], function(g) data.frame(g[1, c("cell", "way", "C")], loss = mean(g$loss), ratio = exp(mean(g$ratio)), se = sd(g$ratio) / sqrt(nrow(g)), cover = mean(g$cover), draws = mean(g$draws), work = mean(g$work), cpu_secs = mean(g$work) * secs$fit_secs[secs$cell == g$cell[1]] / (4 * 16250))))
rownames(out) <- NULL; num <- vapply(out, is.numeric, NA); out[num] <- lapply(out[num], signif, 4); write.csv(out, file.path(a[1], "compare.csv"), row.names = FALSE); print(out, row.names = FALSE)
p <- do.call(rbind, by(m, m[c("C", "way")], function(g) { s <- tapply(g$ratio, g$cell, mean); data.frame(g[1, c("way", "C")], mean_ratio = exp(mean(s)), se = sqrt(sum((tapply(g$ratio, g$cell, sd) / sqrt(tapply(g$ratio, g$cell, length)))^2)) / length(s), work = mean(g$work)) }))
rownames(p) <- NULL; cat("\nmean over the data (each function or data set counts once)\n"); print(p, digits = 4, row.names = FALSE); write.csv(p, file.path(a[1], "compare_mean.csv"), row.names = FALSE)
cat("\nlargest true drift between the 'doubled' windows in any data set, thousandths of var(y), by checkpoint, and its largest ratio to the squared bias\n"); print(round(1000 * tapply(truth$drift_doubled, truth[c("cell", "checkpoint")], max), 2))
