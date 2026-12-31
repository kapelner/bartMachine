#!/usr/bin/env Rscript
# Tables of supreme.R, the set looked at apart from the study and its rule. Usage: supreme_tables.R <directory of its .rds files>
f <- list.files(commandArgs(TRUE)[1],"rds$",recursive=TRUE,full.names=TRUE); L <- lapply(f, readRDS); cat(length(L),"splits; most frequent response", range(sapply(L,`[[`,"top_share")), "\n")
s <- do.call(rbind, lapply(L, function(l) cbind(rep=l$rep, l$scores))); c0 <- s[s$name=="constant",]; i <- match(s$rep,c0$rep); s$ex <- s$width>5*c0$width[i] | s$crps>2*c0$crps[i]
cat("| setting | exploded | CRPS / constant: median, largest | RMSE / constant | coverage | median width / constant | largest s / sd(y) | rows collapsed, % |\n|---|---|---|---|---|---|---|---|\n")
for (n in unique(s$name)) { q <- s[s$name==n,]; k <- match(q$rep,c0$rep); r <- log(q$rmse/c0$rmse[k]); cat(sprintf("| %s | %d of %d | %.3f, %.2g | %.3f (%.3f) | %.1f | %.2f | %.1e | %.1f |\n", n, sum(q$ex), nrow(q), median(q$crps/c0$crps[k]), max(q$crps/c0$crps[k]), exp(mean(r)), sd(r)/sqrt(length(r)), mean(q$cover), exp(mean(log(q$width_median/c0$width_median[k]))), max(q$max_s), mean(q$low_rows))) }
t <- do.call(rbind, lapply(L, `[[`, "trace")); t$which <- c("median draw","largest"); print(aggregate(t[setdiff(names(t),c("floor","which"))], t[c("floor","which")], median), digits=3)
