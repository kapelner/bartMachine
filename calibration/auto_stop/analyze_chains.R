#!/usr/bin/env Rscript
# Applies both rules to random groups of C chains of a pool of saved chains, and measures the truth on the whole pool and the reference chains. No fit is made.
# With the units of chains.R also the held-out loss: RMSE of f (simulated; of P(y = 1) for class), RMSE of y or log loss (real data).
# Usage: analyze_chains.R <dir of the pool's units (auto_burn_in/study.R or chains.R)> <dir of the reference units> <repository root> <out dir>
args <- commandArgs(trailingOnly = TRUE); ROOT <- args[3]
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
source(file.path(args[3], "calibration", "stationary_prior", "common.R")); load_study_definitions(args[3])
source(file.path(args[3], "calibration", "auto_burn_in", "cells.R")); source(file.path(here, "stop_rules.R")); source(file.path(here, "problems.R"))
OUT <- args[4]; dir.create(OUT, showWarnings = FALSE, recursive = TRUE); SIZES <- c(4L, 8L, 16L); GROUPS <- 64L
read_kind <- function(dir, cell, set, kind) lapply(list.files(dir, sprintf("^%s_%d_%s_[0-9]+[.]rds$", cell, set, kind), full.names = TRUE), readRDS)
bind <- function(l) { d <- dim(l[[1]]); a <- aperm(array(unlist(l), c(d, length(l))), c(1, 2, 4, 3)); dim(a) <- c(d[1], d[2] * length(l), d[3]); stopifnot(identical(a[, d[2] + 1L, d[3]], l[[2]][, 1, d[3]])); a }
sq_noise <- function(m) mean(apply(m, 1, var)) / ncol(m)     # m: rows x chains: the noise in the squared error of the mean over chains
analyze <- function(cell, set) {
  d <- problem(cell, set); reg <- !d$class; key <- data.frame(cell = cell, set = set); set.seed(set)
  scale <- if (reg) function(v) v / 1000 else function(v) pnorm(v / 1000)      # classification: probabilities
  truth_f <- if (is.null(d$truth)) NA else d$truth; vy <- var(d$y)
  pool <- read_kind(args[1], cell, set, "pool"); if (is.null(pool[[1]][["f"]])) { stopifnot(all(vapply(pool, `[[`, NA, "same_as_saved"))); pool <- Map(function(p, s) { p[["f"]] <- s[["f"]]; p }, pool, read_kind(args[2], cell, set, "pool")) }
  it <- pool[[1]]$it; x <- scale(bind(lapply(pool, `[[`, "f"))); M <- dim(x)[2]
  held <- !is.null(pool[[1]]$sums)
  if (held) { sums <- aperm(array(unlist(lapply(pool, `[[`, "sums")), c(dim(pool[[1]]$sums), length(pool))), c(1, 2, 4, 3)); dim(sums) <- c(dim(sums)[1], M, dim(sums)[4]); marks <- pool[[1]]$marks; count <- pool[[1]]$count
    if (!is.null(pool[[1]]$draws)) { draws <- bind(lapply(pool, `[[`, "draws")) / 1000; draw_it <- it[pool[[1]]$draw_index]; ft <- d$ft[seq_len(dim(draws)[3])] } else draws <- NULL }
  loss <- function(p) if (!is.null(d$ft)) sqrt(mean((p - d$ft)^2)) else if (reg) sqrt(mean((p - d$yt)^2)) else { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -mean(d$yt * log(p) + (1 - d$yt) * log(1 - p)) }
  secs <- mean(vapply(pool, `[[`, 0, "fit_secs")); rm(pool); R <- dim(x)[3]; last <- max(it)
  ref <- read_kind(args[2], cell, set, "ref"); rk <- ref[[1]]$it > max(ref[[1]]$it) / 2; r <- scale(bind(lapply(ref, `[[`, "f"))[rk, , ]); rm(ref); rm_ <- t(apply(r, 2:3, mean)); rr <- rowMeans(rm_); r_noise <- sq_noise(rm_) / vy
  cs <- apply(x, 2:3, cumsum)                                                   # window means from cumulative sums
  upto <- function(t) findInterval(t + 1e-6, it)
  wmean <- function(a, b) { i <- upto(a); j <- upto(b); t((cs[j, , ] - if (i > 0) cs[i, , ] else 0) / (j - i)) }   # rows x chains, iterations (a, b]
  looks <- CHECKPOINTS[CHECKPOINTS + 250 <= last]
  dw <- lapply(WINDOWS, function(w) lapply(looks, function(t) { a <- w(t); wmean(a[2, 1], a[2, 2]) - wmean(a[1, 1], a[1, 2]) }))
  # the truth: drift between the windows (whole pool) and squared bias just after the checkpoint, against the reference; SEs by leaving out a chain
  jack <- function(f, n) { v <- vapply(seq_len(n), f, 0); sqrt((n - 1) / n * sum((v - mean(v))^2)) }
  truth <- do.call(rbind, lapply(seq_along(looks), function(k) {
    m <- wmean(looks[k], looks[k] + 250); b2 <- function(m, q) (mean((rowMeans(m) - rowMeans(q))^2) - sq_noise(m) * 1 - sq_noise(q)) / vy
    o <- cbind(key, checkpoint = looks[k], bias2 = b2(m, rm_), bias2_se = sqrt(jack(function(i) b2(m[, -i], rm_), M)^2 + jack(function(i) b2(m, rm_[, -i]), ncol(rm_))^2), rmse_all = sqrt(mean((rowMeans(m) - truth_f)^2)))
    for (w in names(WINDOWS)) { p <- drift_parts(dw[[w]][[k]], vy); o[[paste0("drift_", w)]] <- p[["drift"]]; o[[paste0("drift_se_", w)]] <- p[["jack_se"]] }
    o }))
  truth <- cbind(truth, ref_noise = r_noise, var_y = vy, noise_share = d$noise_sd^2 / vy, chains = M, fit_secs = secs, n = nrow(d$X), n_test = nrow(d$Xt))
  ids <- lapply(SIZES, function(C) do.call(rbind, lapply(seq_len(ceiling(GROUPS / (M %/% C))), function(i) matrix(sample(M)[seq_len(C * (M %/% C))], ncol = C)))[seq_len(GROUPS), ])
  rule1 <- do.call(rbind, lapply(seq_along(SIZES), function(s) do.call(rbind, lapply(names(WINDOWS), function(w) do.call(rbind, lapply(seq_along(looks), function(k)
    cbind(key, C = SIZES[s], group = seq_len(GROUPS), window = w, checkpoint = looks[k], t(apply(ids[[s]], 1, function(id) drift_parts(dw[[w]][[k]][, id], vy))))))))))
  rule2 <- do.call(rbind, lapply(seq_along(SIZES), function(s) { C <- SIZES[s]
    do.call(rbind, lapply(looks, function(b) { N <- 250 * 2^(0:8); N <- N[b + N / C <= last]
      do.call(rbind, lapply(N, function(n) { m <- wmean(b, b + n / C); all <- rowMeans(m); v <- apply(m, 1, var); i <- which(it > b & it <= b + n / C); i <- i[unique(round(seq(1, length(i), length.out = min(length(i), 1000 / C))))]
        if (held) { ma <- match(b, marks); mb <- match(b + n / C, marks); tm <- t((sums[mb, , ] - sums[ma, , ]) / (count[mb] - count[ma]))
          if (!is.null(draws)) { w <- draw_it > b & draw_it <= b + n / C; if (n / C > 250) w <- w & (if (n / C <= 2000 && b == 250) (draw_it - FIRST) %% (2 * THIN) == 0 else (draw_it - FIRST) %% (5 * THIN) == 0) } }
        cbind(key, C = C, group = seq_len(GROUPS), start = b, draws = n, t(apply(ids[[s]], 1, function(id) { g <- m[, id]; a <- rowMeans(g); o <- (M * all - C * a) / (M - C)
          q <- matrixStats::rowQuantiles(t(matrix(x[i, id, ], ncol = R)), probs = c(0.025, 0.975))
          c(gap = gap(g, vy), err_ref = mean((a - rr)^2) / vy - r_noise, err_pool = mean((a - o)^2) / vy - mean(v) / (M - C) / vy, rmse_train = sqrt(mean((a - truth_f)^2)), cover_train = mean(truth_f >= q[, 1] & truth_f <= q[, 2]),
            loss = if (held) loss(rowMeans(tm[, id])) else NA, cover = if (held && !is.null(draws)) { q <- matrixStats::rowQuantiles(t(matrix(draws[w, id, ], ncol = dim(draws)[3])), probs = c(0.025, 0.975)); mean(ft >= q[, 1] & ft <= q[, 2]) } else NA) }))) })) })) }))
  list(truth = truth, rule1 = rule1, rule2 = rule2)
}
sets <- unique(do.call(rbind, strsplit(list.files(args[1], "_pool_.*rds$"), "_"))[, 1:2, drop = FALSE])
res <- mclapply(seq_len(nrow(sets)), function(i) analyze(sets[i, 1], as.integer(sets[i, 2])), mc.cores = min(WORKERS, 4), mc.preschedule = FALSE)
bad <- vapply(res, inherits, NA, "try-error"); if (any(bad)) { print(res[bad]); quit(status = 1) }
for (n in names(res[[1]])) { t <- do.call(rbind, lapply(res, `[[`, n)); num <- vapply(t, is.double, NA); t[num] <- lapply(t[num], signif, 5); write.csv(t, gzfile(file.path(OUT, paste0(n, ".csv.gz"))), row.names = FALSE) }
print(do.call(rbind, lapply(res, `[[`, "truth")), digits = 3)
