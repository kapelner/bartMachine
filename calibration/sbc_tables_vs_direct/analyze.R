arms <- c(A = "sbc_A.csv.xz", B = "sbc_B.csv.xz", C = "sbc_C.csv.xz")
d <- lapply(arms, read.csv)
common <- Reduce(intersect, lapply(d, function(x) unique(x$rep)))
common <- common[sapply(common, function(r) all(sapply(d, function(x) sum(x$rep == r) == 50)))]
d <- lapply(d, function(x) x[x$rep %in% common, ])
cat("reps in common:", length(common), "\n\n")
br <- seq(-0.5, 99.5, length.out = 11)
hist10 <- function(x) as.numeric(table(cut(x$rank_f, br)))
perrep <- function(x) {
  e <- tapply(x$rank_f <= 9 | x$rank_f >= 90, x$rep, mean)
  lo <- tapply(x$rank_f <= 9, x$rep, mean); hi <- tapply(x$rank_f >= 90, x$rep, mean)
  data.frame(rep = as.integer(names(e)), edge = as.numeric(e), lo = as.numeric(lo), hi = as.numeric(hi),
    cov = as.numeric(tapply(x$cov95, x$rep, mean)), width = as.numeric(tapply(x$width95, x$rep, mean)),
    s2ratio = as.numeric(tapply(x$sigsq_mean / x$sigma_true^2, x$rep, mean)),
    s2rank = as.numeric(tapply(x$sigsq_rank, x$rep, mean)), secs = as.numeric(tapply(x$secs, x$rep, mean)))
}
P <- lapply(d, perrep)
for (a in names(d)) {
  h <- hist10(d[[a]]); N <- sum(h)
  cat("== arm", a, " N =", N, "\n")
  print(rbind(count = h, pct_of_uniform = round(100 * h / (N / 10))))
  cat(sprintf("naive chi-sq uniformity p = %.3g\n", chisq.test(h)$p.value))
  p <- P[[a]]
  cat(sprintf("edge fraction (ranks 0-9 or 90-99, expect 0.200): %.4f  cluster SE %.4f  z = %.2f   [low %.4f, high %.4f]\n",
    mean(p$edge), sd(p$edge) / sqrt(nrow(p)), (mean(p$edge) - 0.2) / (sd(p$edge) / sqrt(nrow(p))), mean(p$lo), mean(p$hi)))
  cat(sprintf("95%% CI coverage of f: %.4f (SE %.4f)  mean width %.4f\n", mean(p$cov), sd(p$cov) / sqrt(nrow(p)), mean(p$width)))
  cat(sprintf("posterior mean sigma^2 / true sigma^2: median %.3f mean %.3f; P(draw < true) mean %.3f, frac reps with true sigma^2 outside central 95%%: %.3f\n",
    median(p$s2ratio), mean(p$s2ratio), mean(p$s2rank), mean(p$s2rank < 0.025 | p$s2rank > 0.975)))
  cat(sprintf("secs/rep %.2f\n", mean(p$secs)))
  h100 <- hist10(d[[a]][d[[a]]$rep <= 100, ])
  cat("first 100 reps (same seeds as the study's report):", h100, sprintf(" naive p = %.3g\n\n", chisq.test(h100)$p.value))
}
cmp <- function(a, b) {
  x <- P[[a]]; y <- P[[b]]; stopifnot(all(x$rep == y$rep))
  dd <- x$edge - y$edge
  tt <- t.test(dd)
  cat(sprintf("%s - %s: edge fraction diff %.4f (paired SE %.4f, 95%% CI %.4f..%.4f, p = %.3g); coverage diff %.4f (p = %.3g); width ratio %.4f\n",
    a, b, mean(dd), sd(dd) / sqrt(length(dd)), tt$conf.int[1], tt$conf.int[2], tt$p.value,
    mean(x$cov - y$cov), t.test(x$cov - y$cov)$p.value, mean(x$width) / mean(y$width)))
  cat(sprintf("   naive chi-sq homogeneity of 10-bin histograms p = %.3g\n", chisq.test(rbind(hist10(d[[a]]), hist10(d[[b]])))$p.value))
  cat(sprintf("   sigma^2 ratio diff (paired) %.4f, p = %.3g\n", mean(x$s2ratio - y$s2ratio), t.test(x$s2ratio - y$s2ratio)$p.value))
}
cmp("A", "B"); cmp("A", "C"); cmp("B", "C")
# 20-bin view of A and B
br20 <- seq(-0.5, 99.5, length.out = 21)
cat("\n20 bins (% of uniform):\n")
for (a in names(d)) cat(a, round(100 * as.numeric(table(cut(d[[a]]$rank_f, br20))) / (nrow(d[[a]]) / 20)), "\n")
