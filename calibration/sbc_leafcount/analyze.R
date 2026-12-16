# Analysis of the exact SBC with the leaf-count fix (sbc_leafcount.csv[.xz]) against the exact SBC of the unfixed
# sampler (../sbc_exact/sbc_exact.csv.xz), paired by replicate (same seeds; same data unless a prior tree of the old
# run was rejected and redrawn, see sbc_driver.R). If sbc_leafcount_oldsampler.csv[.xz] exists (the unfixed sampler on
# exactly this run's data) it is compared too. Also the direct stationarity check (db/). Run from this directory.
rd <- function(f) if (file.exists(paste0(f, ".xz"))) read.csv(xzfile(paste0(f, ".xz"))) else read.csv(f)
full <- function(x) x[x$rep %in% names(which(table(x$rep) == 50)), ]
N <- full(rd("sbc_leafcount.csv"))
O <- full(read.csv(xzfile("../sbc_exact/sbc_exact.csv.xz")))
C <- if (file.exists("sbc_leafcount_oldsampler.csv") || file.exists("sbc_leafcount_oldsampler.csv.xz")) full(rd("sbc_leafcount_oldsampler.csv")) else NULL
reps <- sort(intersect(unique(N$rep), unique(O$rep)))
cat("fixed sampler: replicates", length(unique(N$rep)), "; paired with ../sbc_exact:", length(reps), "\n")

binned <- function(r, max_rank, nb) as.numeric(table(cut(r, seq(-0.5, max_rank + 0.5, length.out = nb + 1))))
show_hist <- function(h, label) {
  n <- sum(h)
  cat(label, " N =", n, "\n"); print(rbind(count = h, pct_of_uniform = round(100 * h / (n / length(h)))))
  cat(sprintf("naive chi-sq uniformity p = %.3g\n", chisq.test(h)$p.value))
}
edge <- function(x, col, max_rank, k) {
  e <- tapply(x[[col]] < k | x[[col]] > max_rank - k, x$rep, mean)
  lo <- tapply(x[[col]] < k, x$rep, mean); hi <- tapply(x[[col]] > max_rank - k, x$rep, mean)
  exp <- 2 * k / (max_rank + 1); se <- sd(e) / sqrt(length(e))
  list(est = mean(e), se = se, exp = exp, z = (mean(e) - exp) / se, lo = mean(lo), hi = mean(hi))
}
show_edge <- function(ed, label) cat(sprintf("%s: %.4f (expect %.4f)  cluster SE %.4f  z = %.2f   [low %.4f, high %.4f]\n",
  label, ed$est, ed$exp, ed$se, ed$z, ed$lo, ed$hi))
perrep <- function(x) data.frame(rep = sort(unique(x$rep)),
  edge = as.numeric(tapply(x$rank_f <= 9 | x$rank_f >= 90, x$rep, mean)),
  cov = as.numeric(tapply(x$cov95, x$rep, mean)), width = as.numeric(tapply(x$width95, x$rep, mean)),
  s2rank = as.numeric(tapply(x$sigsq_rank, x$rep, mean)), unspl = as.numeric(tapply(x$trees_unsplittable, x$rep, mean)),
  secs = as.numeric(tapply(x$secs, x$rep, mean)))
s2_out <- function(P) mean(P$s2rank < 0.025 | P$s2rank > 0.975)
summ <- function(x, label) {
  P <- perrep(x)
  cat(sprintf("\n---- %s (%d replicates)\n", label, nrow(P)))
  show_hist(binned(x$rank_f, 99, 10), "f(x*) rank among 99 thinned draws, 10 bins")
  cat("20 bins (% of uniform):", round(100 * binned(x$rank_f, 99, 20) / (nrow(x) / 20)), "\n")
  show_edge(edge(x, "rank_f", 99, 10), "edge share (ranks 0-9 or 90-99)")
  show_edge(edge(x, "rank_f16", 16, 2), "16 draws, edge share (ranks 0-1 or 15-16)")
  show_edge(edge(x, "rank_f4", 4, 1), "4 draws (last of each chain), edge share (rank 0 or 4)")
  cat(sprintf("f 95%% coverage %.4f (cluster SE %.4f)  mean width %.4f\n", mean(P$cov), sd(P$cov) / sqrt(nrow(P)), mean(P$width)))
  S <- x[!duplicated(x$rep), ]
  cat(sprintf("sigma^2 outside central 95%%: %.4f (SE %.4f; below %.4f, above %.4f); rank among 99, 10 bins, chi-sq p = %.3g\n",
    s2_out(P), sqrt(s2_out(P) * (1 - s2_out(P)) / nrow(P)), mean(P$s2rank < 0.025), mean(P$s2rank > 0.975),
    chisq.test(binned(S$rank_s2, 99, 10))$p.value))
  cat(sprintf("secs/rep %.1f\n", mean(P$secs)))
  invisible(P)
}
cat("\n==== exact SBC, fixed sampler vs unfixed (../sbc_exact), same seeds\n")
PN <- summ(N, "fixed sampler (this run)")
summ(O[O$rep %in% reps, ], "unfixed sampler (../sbc_exact), the same replicates")
if (!is.null(C)) summ(C, "unfixed sampler on this run's data (sbc_leafcount_oldsampler)")

paired <- function(A, B, la, lb) {
  PA <- perrep(A); PB <- perrep(B); rr <- intersect(PA$rep, PB$rep)
  PA <- PA[match(rr, PA$rep), ]; PB <- PB[match(rr, PB$rep), ]
  for (v in c("edge", "cov", "width")) {
    d <- PA[[v]] - PB[[v]]; tt <- t.test(d)
    cat(sprintf("paired %-5s %s - %s: %+.4f (SE %.4f, 95%% CI %+.4f..%+.4f, p = %.3g)\n", v, la, lb, mean(d), sd(d) / sqrt(length(d)),
      tt$conf.int[1], tt$conf.int[2], tt$p.value))
  }
  s <- table(fixed = PA$s2rank < 0.025 | PA$s2rank > 0.975, old = PB$s2rank < 0.025 | PB$s2rank > 0.975)
  cat("sigma^2 outside central 95% (rows: ", la, ", columns: ", lb, "):\n", sep = ""); print(s)
  cat(sprintf("  McNemar p = %.3g\n", mcnemar.test(s)$p.value))
}
cat("\n==== paired by replicate\n")
paired(N, O[O$rep %in% reps, ], "fixed", "unfixed(sbc_exact)")
same <- vapply(reps, function(r) isTRUE(all.equal(N$sigma_true[N$rep == r][1], O$sigma_true[O$rep == r][1])), TRUE)
cat(sprintf("replicates with identical data in both runs (no prior tree rejected in ../sbc_exact): %d of %d\n", sum(same), length(same)))
paired(N[N$rep %in% reps[same], ], O[O$rep %in% reps[same], ], "fixed", "unfixed(sbc_exact), identical data only")
if (!is.null(C)) paired(N, C, "fixed", "unfixed(same data)")

cat("\n==== by the number of prior trees with a one-record leaf (per replicate)\n")
br <- function(x, label) {
  P <- perrep(x); g <- cut(P$unspl, c(-Inf, 4, 7, 10, Inf), labels = c("0-4", "5-7", "8-10", "11+"))
  cat(label, "\n")
  for (lv in levels(g)) { p <- P[g == lv, ]
    cat(sprintf("  %-5s trees: edge share %.4f (SE %.4f)  f coverage %.4f  (%d reps)\n", lv, mean(p$edge), sd(p$edge) / sqrt(nrow(p)), mean(p$cov), nrow(p))) }
  print(round(summary(lm(edge ~ unspl, data = P))$coef, 5))
}
br(N, "fixed sampler")
br(O[O$rep %in% reps, ], "unfixed sampler (../sbc_exact)")
if ("unsplittable_leaves" %in% names(N)) {
  S <- N[!duplicated(N$rep), ]
  cat(sprintf("fixed run: prior trees with a one-record leaf per replicate mean %.2f; one-record leaves per replicate mean %.2f\n",
    mean(S$trees_unsplittable), mean(S$unsplittable_leaves)))
}

cat("\n==== direct stationarity check (db_check.R; one tree, n = 6, p = 2; exact posterior over the 36 partitions)\n")
for (f in Sys.glob("db/db_*.txt")) writeLines(readLines(f))
pool <- function(files, label) {   # pooled runs of the fixed sampler at the default setting
  d <- lapply(files, read.csv); k <- vapply(files, function(f) as.integer(sub(".*: (\\d+) runs.*", "\\1", readLines(sub("csv$", "txt", f))[1])), 1L)
  m <- Reduce(`+`, Map(function(x, w) x$mcmc * w, d, k)) / sum(k)
  v <- Reduce(`+`, Map(function(x, w) (x$se^2 * w) * w, d, k)) / sum(k)^2   # var of the pooled mean
  z <- (m - d[[1]]$exact_cgm) / sqrt(v); big <- d[[1]]$exact_cgm >= 0.005
  cat(sprintf("%s pooled (%d runs): TV %.4f  max|z| %.1f  sum z^2 %.1f over %d cells\n", label, sum(k),
    0.5 * sum(abs(m - d[[1]]$exact_cgm)), max(abs(z[big])), sum(z[big]^2), sum(big)))
}
pool(c("db/db_after_default.csv", "db/db_after_default_rerun.csv"), "after [default] vs exact_cgm,")
