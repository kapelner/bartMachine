#!/usr/bin/env Rscript
# The tables of REPORT.md from the output of analyze.R. Usage: summarize.R <out dir of analyze.R> <results dir> <prefix>
args <- commandArgs(TRUE); here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "rules.R")); options(width = 220)
CP <- 250 * 2^(0:6); X <- lapply(sort(list.files(args[1], "[.]rds$", full.names = TRUE)), readRDS); DELTAS <- c(0.15, 0.25, 0.5); say <- function(x, ...) print(x, row.names = FALSE, digits = 3, ...)
RULES <- c(paste0("A:", LIMITS), paste0("B:", MODELS), paste0("A+B:", MODELS))
passes <- function(r, rule, delta, alpha = ALPHA) {      # one logical per look
  p <- strsplit(rule, ":")[[1]]; A <- function(l) apply(r$A, 2, two_start_limit, delta = delta, limit = l, alpha = alpha)
  switch(p[1], A = A(p[2]), B = r$B[, p[2]] <= delta, `A+B` = A("t_top_corrected") & r$Bhalf[, p[2]] <= delta) }
rows <- list()
for (x in X) { base <- lapply(c(4, 8, 16), function(C) colMeans(do.call(rbind, lapply(Filter(function(r) r$C == C, x$runs), function(r) r$m_stump[1, ])))); names(base) <- c(4, 8, 16)
  for (rule in RULES) for (delta in DELTAS) for (C in c(4, 8, 16)) { rs <- Filter(function(r) r$C == C, x$runs); grp <- if (startsWith(rule, "B")) "stump" else "mixed"; tr <- x$truth[x$truth$group == grp, ]; tr <- tr[order(tr$k), ]
    at <- vapply(rs, function(r) which(passes(r, rule, delta))[1], 1L); lim <- (1.5 * delta)^2; stopped <- !is.na(at)
    M <- t(mapply(function(r, k) (if (grp == "stump") r$m_stump else r$m_mixed)[if (is.na(k)) 7 else k, ], rs, at)); one <- vapply(rs, function(r) passes(r, rule, delta)[1], NA)
    m <- function(v) if (any(stopped)) mean(v[stopped]) else NA; b <- base[[as.character(C)]]
    rows[[length(rows) + 1]] <- data.frame(cell = x$cell, set = x$set, rule, delta, C, n = length(rs), disjoint = min(x$pool[1] / if (grp == "stump") C else C / 2, x$pool[2] / if (grp == "stump") 0.01 else C / 2),
      stops = sum(stopped), early = sum(tr$ms_bias[at[stopped]] > lim), early_sure = sum(tr$ms_bias[at[stopped]] - 2 * tr$se[at[stopped]] > lim), median_stop = if (any(stopped)) median(CP[at[stopped]]) else NA,
      rmse = m(M[, 1]) / b[1], cover = m(M[, 2]), score = m(M[, 3]) / b[3], rmse_all = mean(M[, 1]) / b[1], mean_burn = mean(CP[ifelse(is.na(at), 7, at)]), secs1 = x$secs_per_iter, warn = mean(!one)) } }
T <- do.call(rbind, rows); T$disjoint[startsWith(T$rule, "B")] <- 64 / T$C[startsWith(T$rule, "B")]; write.csv(T, paste0(args[2], "/", args[3], "rules_by_set.csv"), row.names = FALSE)
se_rate <- function(p, d) { n <- sum(d); q <- mean(p); max(sqrt(q * (1 - q) / n), if (length(p) > 1) sd(p) / sqrt(length(p)) else 0) }
S <- do.call(rbind, lapply(split(T, list(T$cell, T$rule, T$delta, T$C), drop = TRUE), function(z) { ns <- sum(z$stops); w <- function(v) weighted.mean(v, z$stops, na.rm = TRUE); se <- function(v) { v <- v[!is.na(v)]; if (length(v) > 1) sd(v) / sqrt(length(v)) else NA }
  data.frame(cell = z$cell[1], rule = z$rule[1], delta = z$delta[1], C = z$C[1], sets = nrow(z), stop_rate = mean(z$stops / z$n), stop_se = se_rate(z$stops / z$n, z$disjoint), median_stop = if (ns) median(rep(z$median_stop, z$stops)) else NA,
    early = if (ns) sum(z$early) / ns else NA, early_sure = if (ns) sum(z$early_sure) / ns else NA, early_of_runs = sum(z$early) / sum(z$n), sets_stop = sum(z$stops > 0), rmse = w(z$rmse), rmse_se = se(z$rmse), cover = w(z$cover), score = w(z$score), score_se = se(z$score),
    rmse_all = mean(z$rmse_all), work = mean((z$C * z$mean_burn + 1000) / (z$C * 250 + 1000)), warn = mean(z$warn)) }))
S <- S[order(S$rule, S$delta, S$C, S$cell), ]; write.csv(S, paste0(args[2], "/", args[3], "rules.csv"), row.names = FALSE)
B <- do.call(rbind, lapply(X, function(x) { m <- function(k) mean(vapply(Filter(function(r) r$C == 8, x$runs), function(r) r$m_stump[k, 1], 0)); t <- x$truth; g <- function(gr) { v <- t$ms_bias[t$group == gr][order(t$k[t$group == gr])]; round(sign(v) * sqrt(abs(v)), 2) }
  data.frame(cell = x$cell, set = x$set, t(setNames(g("stump"), paste0("b", CP))), mixed250 = g("mixed")[1], mixed2000 = g("mixed")[4], mixed16000 = g("mixed")[7], ref_noise = x$ref_noise, ref_gap = x$ref_gap, rmse1000 = m(3) / m(1), rmse4000 = m(5) / m(1), rmse16000 = m(7) / m(1), ms_iter = 1000 * x$secs_per_iter) }))
write.csv(B, paste0(args[2], "/", args[3], "truth.csv"), row.names = FALSE); say(B)
main <- c("A:t_top", "A:t_top_corrected", paste0("B:", MODELS), paste0("A+B:", MODELS))
for (d in c(0.25, 0.5, 0.15)) { cat("\n== delta", d, "\n"); s <- S[S$delta == d & S$rule %in% main, ]; s <- s[s$stop_rate > 0, setdiff(names(s), c("delta", "sets"))]; say(s) }
