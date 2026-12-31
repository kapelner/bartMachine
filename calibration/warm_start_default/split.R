#!/usr/bin/env Rscript
# Which data sets screen, choose and judge. Written and run once, before any fit. Usage: split.R <data dir> <out.csv>
# Data sets that share records or a generator are one family and stay together. The judging half is not touched by the screen or by the choice of w.
a <- commandArgs(trailingOnly = TRUE); f <- list.files(a[1], "[.]rds$"); n <- vapply(f, function(g) if (startsWith(g, "ctr23")) 1e6 else length(readRDS(file.path(a[1], g))$y), 0); real <- sub("[.]rds$", "", f[n >= 250])
family <- real; for (k in c("GAMETES", "Hill_Valley", "monk", "pmlb_spect")) family[grepl(k, real)] <- k; family[real %in% c("pmlb_chess", "pmlb_kr_vs_kp")] <- "chess"
sims <- c("friedman200", "friedman1000", "friedman5000", "correlated1000", "p100", "step200", "step1000", "linear200", "linear1000", "sparse1000", "binfriedman1000", "binstep1000")
set.seed(20261231)
deal <- function(names, fam, screen, choose) { u <- sample(unique(fam)); size <- cumsum(vapply(u, function(k) sum(fam == k), 0)); before <- c(0, size[-length(size)]); part <- ifelse(before < screen, "screen", ifelse(before < choose, "choose", "judge")); data.frame(data = names, family = fam, part = part[match(fam, u)]) }
reg <- startsWith(real, "ctr23")
out <- rbind(cbind(deal(real[reg], family[reg], 12, 17), group = "real", type = "reg"), cbind(deal(real[!reg], family[!reg], 14, 21), group = "real", type = "bin"),
  cbind(deal(sims[1:10], sims[1:10], 3, 5), group = "simulated", type = "reg"), cbind(deal(sims[11:12], sims[11:12], 1, 1), group = "simulated", type = "bin"))
write.csv(out, a[2], row.names = FALSE); print(table(out$part, paste(out$group, out$type))); print(out[out$part == "screen", c("data", "family")], row.names = FALSE)
