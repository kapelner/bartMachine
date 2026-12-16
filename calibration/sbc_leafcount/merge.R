# merges the workers' files into sbc_leafcount.csv (complete replicates only, each once)
f <- Sys.glob("work/sbc_*.csv"); d <- do.call(rbind, lapply(f, read.csv)); d <- d[complete.cases(d), ]
d <- d[!duplicated(d[, c("rep", "pt")]), ]; d <- d[d$rep %in% names(which(table(d$rep) == 50)), ]
d <- d[order(d$rep, d$pt), ]; write.csv(d, "sbc_leafcount.csv", row.names = FALSE); cat(length(unique(d$rep)), "replicates\n")
