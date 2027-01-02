#!/usr/bin/env Rscript
# The tables of README.md. Usage: analyze.R <folder with the csv of study.R and timing.R> <stage> <replicates> [candidate], from the root of the repository.
a <- commandArgs(trailingOnly = TRUE); DATA <- "none"; source("calibration/warm_start_predictors/setup.R"); stage <- a[2]; reps <- as.integer(a[3]); options(width = 200)
f <- list.files(a[1], "[.]csv([.]gz)?$", recursive = TRUE, full.names = TRUE); tm <- grepl("timing__", f); D <- do.call(rbind, lapply(f[!tm], read.csv)); K <- do.call(rbind, lapply(f[tm], read.csv))
arms <- intersect(names(ARMS), unique(D$arm)); u <- units_of(stage, reps)
cat("units:", nrow(unique(D[, c("data", "rep")])), "of", nrow(u), " fits:", sum(D$metric == "failed"), "of", nrow(u) * length(arms), " failed:", sum(D$value[D$metric == "failed"]), " non-finite errors:", sum(!is.finite(D$value[D$metric == "error"])), " R-hat not available:", sum(!is.finite(D$value[D$metric == "rhat_f"])),
  " timed data sets:", length(unique(K$data)), "of", length(unique(u$data)), "\n")
fam <- function(d) ifelse(startsWith(d, "sim_"), d, SETS$family[match(d, SETS$data)]); group <- function(d, p) paste(ifelse(startsWith(d, "sim_"), "simulated", "real"), ifelse(p >= 100, "p>=100", "p<100"))
est <- function(x, f) { x <- tapply(x, f, mean); c(mean(x), if (length(x) > 1) sd(x) / sqrt(length(x)) else NA, length(x)) }
E <- D[D$metric == "error", ]; w <- reshape(E[, c("data", "type", "rep", "n", "p", "arm", "value")], idvar = c("data", "type", "rep", "n", "p"), timevar = "arm", direction = "wide"); names(w) <- sub("value.", "", names(w), fixed = TRUE)
L <- function(base) { r <- log(as.matrix(w[, arms]) / w[[base]]); list(mean = apply(r, 2, function(v) tapply(v, w$data, mean)), se = apply(r, 2, function(v) tapply(v, w$data, function(z) sd(z) / sqrt(length(z))))) }
info <- unique(w[, c("data", "type", "n", "p")]); info <- info[match(sort(unique(w$data)), info$data), ]; g <- group(info$data, info$p)
k <- aggregate(cbind(start, whole) ~ data + arm, K, min); k1 <- aggregate(whole1 ~ data + arm, K[K$round == 1, ], min); k <- merge(k, k1)
at <- function(col) { m <- tapply(k[[col]], list(k$data, k$arm), identity); m[info$data, arms, drop = FALSE] }
start <- at("start"); start <- start - start[, "none"]; whole <- at("whole"); whole1 <- at("whole1")
tables <- function(base) { r <- L(base)$mean
  for (h in c(sort(unique(g)), "real p>=100 reg", "real p>=100 bin")) { i <- if (h %in% g) g == h else g == "real p>=100" & info$type == sub(".* ", "", h); if (!any(i)) next
    cat("\n==", h, "against", base, ":", sum(i), "data sets\n"); x <- t(vapply(arms, function(arm) { e <- est(r[i, arm], fam(info$data[i])); t1 <- est(log(whole[i, arm] / whole[i, base]), fam(info$data[i])); t2 <- est(log(whole1[i, arm] / whole1[i, base]), fam(info$data[i]))
      c(error = exp(e[1]), se = e[2], time = exp(t1[1]), se_t = t1[2], time_1core = exp(t2[1]), warm_time = if (arm == "none") NA else exp(mean(log(pmax(start[i, arm], 1e-3) / pmax(start[i, base], 1e-3)))), warm_sec = mean(start[i, arm])) }, numeric(7))); print(round(x, 3)) } }
tables("full5"); tables("full2")
cat("\nOther metrics, mean difference from full5 (SE over families); data sets with an R-hat that is not available are left out of it\n")
for (m in c("cover_y", "cover_f", "rhat_f", "rhat_f_max", "rhat_rest")) { M <- D[D$metric == m, ]; if (!nrow(M)) next; v <- tapply(M$value, list(M$data, M$arm), mean)[, arms, drop = FALSE]; v <- v[rowSums(!is.finite(v)) == 0, , drop = FALSE]; gg <- group(rownames(v), info$p[match(rownames(v), info$data)])
  for (h in unique(gg)) { b <- v[gg == h, , drop = FALSE]; x <- vapply(arms, function(arm) est(b[, arm] - b[, "full5"], fam(rownames(b)))[1:2], numeric(2)); cat(sprintf("%-10s %-17s full5 %.3f | ", m, h, mean(b[, "full5"])), paste(sprintf("%s %+.4f (%.4f)", arms, x[1, ], x[2, ]), collapse = ", "), "\n") } }
r <- L("full5"); cat("\nBy data set: error ratio to full5\n"); o <- order(g, info$p); print(data.frame(p = info$p, round(exp(r$mean[, arms]), 3))[o, ]); cat("\nStandard errors of the logarithms\n"); print(round(r$se[o, arms], 3)); cat("\nSeconds of the whole chain\n"); print(round(whole[o, ], 2)); cat("\nSeconds of the warm start\n"); print(round(start[o, ], 2))
hi <- info$p >= 100; real <- !startsWith(info$data, "sim_"); ratio <- function(i, arm) est(r$mean[i, arm], fam(info$data[i])); failed <- tapply(E$value, E$arm, function(v) sum(!is.finite(v)))[arms]; nfail <- tapply(D$value[D$metric == "failed"], D$arm[D$metric == "failed"], sum)[arms]
if (stage == "screen") { cand <- intersect(CANDIDATES, arms); x <- data.frame(real = vapply(cand, function(z) exp(ratio(hi & real, z)[1]), 0), sim = vapply(cand, function(z) exp(ratio(hi & !real, z)[1]), 0), high_p = exp(r$mean["r_treemodel_high_p", cand]),
  time = vapply(cand, function(z) exp(est(log(whole[hi & real, z] / whole[hi & real, "full5"]), fam(info$data[hi & real]))[1]), 0), bad = (failed + nfail)[cand]); x$stays <- x$real <= 1.02 & x$sim <= 1.02 & x$high_p <= 1.10 & x$bad == 0
  cat("\nTHE SCREEN\n"); print(round(x, 3)); s <- x[x$stays, ]; if (nrow(s)) { s <- s[s$time <= 1.03 * min(s$time), ]; cat("goes on:", rownames(s)[which.min(log(s$real) + log(s$sim))], "\n") } else cat("none goes on\n")
} else { z <- a[4]; h <- hi & real; t5 <- est(log(whole[h, z] / whole[h, "full5"]), fam(info$data[h])); t2 <- est(log(whole[h, z] / whole[h, "full2"]), fam(info$data[h])); r2 <- L("full2"); e2 <- est(r2$mean[h, z], fam(info$data[h])); er <- ratio(h, z); es <- ratio(hi & !real, z)
  loss <- hi & r$mean[, z] - 2 * r$se[, z] > log(1.05); dif <- function(m, i) { M <- D[D$metric == m, ]; v <- tapply(M$value, list(M$data, M$arm), mean); v <- v[rownames(v) %in% info$data[i], ]; est(v[, z] - v[, "full5"], fam(rownames(v))) }; cy <- dif("cover_y", h); rh <- dif("rhat_f", hi)
  cat("\nTHE RULE for", z, "\n1 time:", exp(t5[1]), "upper", exp(t5[1] + 2 * t5[2]), exp(t5[1]) <= 0.8 && exp(t5[1] + 2 * t5[2]) <= 0.9, "\n2 error, upper: real", exp(er[1] + 2 * er[2]), "simulated", exp(es[1] + 2 * es[2]), max(er[1] + 2 * er[2], es[1] + 2 * es[2]) <= log(1.02),
    "\n3 losses:", info$data[loss], !any(loss), "\n4 coverage", cy[1], "R-hat", rh[1], cy[1] >= -0.01 && rh[1] <= 0.01, "\n5 against full2: time", exp(t2[1]), "error", exp(e2[1]), "SE", e2[2], (exp(t2[1]) <= 0.95 && e2[1] <= 2 * e2[2]) || e2[1] < -2 * e2[2], "\n6 bad fits:", failed[z] + nfail[z], "\n") }
