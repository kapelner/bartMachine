#!/usr/bin/env Rscript
# The tables of the screen (and of the choice and the judgement, if they are run). Usage: analyze.R <raw folder(s), comma-separated> <split.csv> <out dir> <prefix>
a <- commandArgs(trailingOnly = TRUE); options(width = 200); S <- read.csv(a[2])
D <- do.call(rbind, lapply(strsplit(a[1], ",")[[1]], function(k) do.call(rbind, lapply(list.files(k, "[.]csv$", full.names = TRUE), read.csv))))
D <- cbind(D, S[match(D$data, S$data), c("family", "group", "part")]); save_ <- function(d, n) { v <- vapply(d, is.numeric, NA); d[v] <- lapply(d[v], signif, 5); write.csv(d, file.path(a[3], paste0(a[4], "_", n, ".csv")), row.names = FALSE) }
cat("data sets", length(unique(D$data)), " units", nrow(unique(D[c("data", "rep")])), "\n")
wide <- function(m) { d <- if (m == "cpu") { u <- unique(D[c("data", "type", "rep", "n", "n_test", "family", "group", "arm", "cpu")]); names(u)[9] <- "value"; u } else D[D$metric == m, c("data", "type", "rep", "n", "n_test", "family", "group", "arm", "value")]
  w <- reshape(d, idvar = c("data", "type", "rep", "n", "n_test", "family", "group"), timevar = "arm", direction = "wide"); names(w) <- sub("^value[.]", "", names(w)); w }
# mean log ratio (or difference) per data set; real data: splits share records, so the variance of the mean over J splits is s^2 (1 / J + n_test / n_train) (Nadeau and Bengio 2003)
per_data <- function(w, x, b, diff = FALSE) { v <- if (diff) w[[x]] - w[[b]] else log(w[[x]] / w[[b]]); do.call(rbind, lapply(split(seq_along(v), w$data), function(i) { J <- length(i); q <- w[i[1], ]
  data.frame(data = q$data, family = q$family, group = q$group, type = q$type, J = J, mean = mean(v[i]), se = sd(v[i]) * sqrt(1 / J + if (q$group == "real") q$n_test / q$n else 0)) })) }
# the standard error over data sets, clustered by family (data sets that share records or a generator); never below the plain one
over <- function(p) { K <- nrow(p); m <- mean(p$mean); e <- tapply(p$mean - m, p$family, sum); G <- length(e); c(K, m, max(sd(p$mean) / sqrt(K), if (G > 1) sqrt(G / (G - 1) * sum(e^2)) / K else 0)) }
PAIRS <- list(c("w5", "w0"), c("w15", "w0"), c("w30", "w0"), c("w60", "w0"), c("b15", "w0"), c("b60", "w0"), c("T5", "w0"), c("T15", "w0"), c("T30", "w0"), c("T60", "w0"), c("w5", "T5"), c("w15", "T15"), c("w30", "T30"), c("w60", "T60"),
  c("f0", "w0"), c("f5", "f0"), c("f15", "f0"), c("f30", "f0"), c("f60", "f0"))
SUBSETS <- list(real = quote(group == "real"), "real regression" = quote(group == "real" & type != "bin"), "real classification" = quote(group == "real" & type == "bin"), simulated = quote(group == "simulated"))
rows <- list(); losses <- list(); by <- list()
for (m in c("error", "log_loss", "pi_score", "ci_score", "pi_width", "leaves", "sigsq_rel", "cpu")) { if (m != "cpu" && !m %in% D$metric) next; w <- wide(m); for (P in PAIRS) { if (!all(P %in% names(w))) next; p <- per_data(w, P[1], P[2], diff = m == "log_loss")
  if (m == "error") { p$lower95 <- p$mean - qt(0.95, p$J - 1) * p$se; by[[length(by) + 1]] <- data.frame(arm = P[1], against = P[2], p); l <- p[which(p$lower95 > log(1.02)), ]; if (nrow(l)) losses[[length(losses) + 1]] <- data.frame(arm = P[1], against = P[2], data = l$data, ratio = exp(l$mean), lower95 = exp(l$lower95)) }
  for (s in names(SUBSETS)) { q <- p[eval(SUBSETS[[s]], p), ]; if (nrow(q) < 2) next; o <- over(q); g <- if (m == "log_loss") identity else exp
    rows[[length(rows) + 1]] <- data.frame(metric = m, arm = P[1], against = P[2], subset = s, K = o[1], ratio = g(o[2]), se = if (m == "log_loss") o[3] else exp(o[2]) * o[3], z = o[2] / o[3], median = g(median(q$mean)), better = mean(q$mean < 0), worst = g(max(q$mean)), best = g(min(q$mean))) } } }
R <- do.call(rbind, rows); save_(R, "ratios"); B <- do.call(rbind, by); save_(B, "by_data"); L <- do.call(rbind, losses); if (!is.null(L)) save_(L, "losses")
for (m in unique(R$metric)) { cat("\n==", m, if (m == "log_loss") "(difference)" else "(ratio)", "\n"); print(R[R$metric == m & (m %in% c("error", "cpu") | R$subset %in% c("real", "simulated", "real classification")), -1], digits = 3, row.names = FALSE) }
cat("\n== losses above 2% beyond the noise\n"); print(L, digits = 3, row.names = FALSE)
cv <- D[D$metric %in% c("pi_cover", "ci_cover"), ]; if (nrow(cv)) { m <- aggregate(value ~ data + group + arm + metric, cv, mean); C <- aggregate(value ~ arm + group + metric, m, function(v) c(mean = mean(v), se = sd(v) / sqrt(length(v)), below93 = mean(v < 0.93))); C <- do.call(data.frame, C); save_(C, "coverage"); cat("\n== coverage\n"); print(C[order(C$metric, C$group, match(C$arm, unique(D$arm))), ], digits = 3, row.names = FALSE) }
