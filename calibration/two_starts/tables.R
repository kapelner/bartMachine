#!/usr/bin/env Rscript
# Tables over data sets: the conditions, the warning, and what rule B's summaries really had left when it stopped. Usage: tables.R <units dir> <main_out> <results dir>
args <- commandArgs(TRUE); here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "rules.R")); source(file.path(here, "load.R")); options(width = 200)
T <- read.csv(file.path(args[3], "rules_by_set.csv")); V <- read.csv(file.path(args[3], "truth.csv")); CP <- 250 * 2^(0:6)
use <- c("A:t_top", "A:t_top_corrected", "B:exp1_half", "B:exp1", "B:power", "B:exp2", "A+B:exp1_half"); T <- T[T$rule %in% use, ]; T$key <- paste(T$cell, T$set)
# SE of a ratio over data sets: jackknife over the sets
ratio <- function(a, b) { r <- sum(a) / sum(b); n <- length(a); j <- vapply(seq_len(n), function(i) sum(a[-i]) / sum(b[-i]), 0); c(r, sqrt((n - 1) / n * sum((j - mean(j))^2, na.rm = TRUE))) }
G <- list(all = unique(T$cell), hard = c("friedman", "step"), `low noise or slow` = c("auction", "energy", "airfoil", "spacega")); out <- list()
for (g in names(G)) for (r in use) for (d in c(0.15, 0.25, 0.5)) for (C in c(4, 8, 16)) { z <- T[T$cell %in% G[[g]] & T$rule == r & T$delta == d & T$C == C, ]; if (!sum(z$stops)) next
  st <- ratio(z$stops, z$n); e <- ratio(z$early, z$stops); s <- ratio(z$early_sure, z$stops); k <- z$stops > 0; w <- z$stops[k]; wm <- function(v) weighted.mean(v, w, na.rm = TRUE)
  out[[length(out) + 1]] <- data.frame(group = g, rule = r, delta = d, C, stops = st[1], stops_se = st[2], early = e[1], early_se = e[2], early_sure = s[1], cover = wm(z$cover[k]), score = wm(z$score[k]), rmse = wm(z$rmse[k])) }
O <- do.call(rbind, out); write.csv(O, file.path(args[3], "conditions.csv"), row.names = FALSE); print(O[O$delta == 0.25 | O$rule %in% c("A:t_top_corrected", "B:exp1_half"), ], digits = 2, row.names = FALSE)
V$helped <- V$rmse4000 < 0.98; T <- merge(T, V[, c("cell", "set", "helped")]); cat("\nhelped by 4,000 (C = 8):", with(V[V$helped, ], paste(cell, set)), "\n")
Wn <- do.call(rbind, lapply(split(T, list(T$rule, T$delta, T$C), drop = TRUE), function(z) { f <- function(v) c(mean(v), sd(v) / sqrt(length(v))); a <- f(z$warn[z$helped]); b <- f(z$warn[!z$helped]); data.frame(rule = z$rule[1], delta = z$delta[1], C = z$C[1], warn_helped = a[1], se = a[2], warn_not = b[1], se_not = b[2]) }))
write.csv(Wn, file.path(args[3], "warning.csv"), row.names = FALSE); print(Wn[Wn$rule %in% c("A:t_top_corrected", "B:exp1_half", "B:exp1") & Wn$C > 4, ], digits = 2, row.names = FALSE)
rows <- list()
for (f in list.files(args[2], "[.]rds$", full.names = TRUE)) { x <- readRDS(f); D <- load_set(args[1], x$cell, x$set, "stump"); R <- D$ref; S <- D$pools$stump
  z <- function(s) if (is.null(R[[s]])) rep(NA, 7) else vapply(CP, function(t) { b <- (t / 10 + 1):min(1624, t / 10 + 25); (mean(S[[s]][b, ]) - mean(R[[s]])) / R[[paste0(s, "_sd")]] }, 0)     # over the 250 iterations after the checkpoint
  a <- z("sigsq"); l <- z("leaves"); b <- x$truth$ms_bias[x$truth$group == "stump"][order(x$truth$k[x$truth$group == "stump"])]; big <- pmax(abs(a), abs(l), na.rm = TRUE)
  far <- lapply(setNames(nm = c(4, 8, 16)), function(C) { at <- vapply(Filter(function(r) r$C == C, x$runs), function(r) which(r$B[, "exp1_half"] <= 0.25)[1], 1L); at <- at[!is.na(at)]; c(length(at), sum(big[at] > 0.375), sum(big[at])) })
  rows[[length(rows) + 1]] <- data.frame(cell = x$cell, set = x$set, k = CP, sigsq = a, leaves = l, f = root(b), stops8 = far$`8`[1], far8 = far$`8`[2], sum8 = far$`8`[3], stops16 = far$`16`[1], far16 = far$`16`[2], sum16 = far$`16`[3]) }
Q <- do.call(rbind, rows); write.csv(Q, file.path(args[3], "summaries_left.csv"), row.names = FALSE)
cat("\nmean over sets: distance from the reference, posterior SDs\n"); print(aggregate(cbind(sigsq, leaves, f) ~ k + cell, Q, function(v) mean(v), na.action = na.pass), digits = 2, row.names = FALSE)
q <- Q[Q$k == 250, ]; cat("\nRule B (exp1_half, delta 0.25): share of stops where a summary was in truth more than 0.375 SD from its level, and its mean distance\n")
for (C in c("8", "16")) { a <- aggregate(q[paste0(c("stops", "far", "sum"), C)], q["cell"], sum); a$share <- a[[3]] / a[[2]]; a$mean <- a[[4]] / a[[2]]; print(a, digits = 2, row.names = FALSE); r <- ratio(q[[paste0("far", C)]], q[[paste0("stops", C)]]); cat("all:", round(r, 3), "\n") }
