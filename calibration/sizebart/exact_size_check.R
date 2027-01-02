#!/usr/bin/env Rscript
# Does the prototype (prototype.patch) sample the right posterior of the number of trees and the trees? In the manner of calibration/stationarity/exact_check.R,
# whose enumeration of the trees is used: 4 records (2 of them tied), 1 to 3 trees, all ensembles enumerated, leaf values integrated out in closed form and sigma^2
# numerically. Then a simulation from the prior: with a residual variance that drowns the data the draws must follow the prior.
# Usage: exact_size_check.R <library with the patched package> <repository root> [runs = 16] [draws per run = 200000]
args <- commandArgs(TRUE); engine <- loadNamespace("bartMachine", lib.loc = c(args[1], .libPaths()))
RUNS <- if (length(args) > 2) as.integer(args[3]) else 16L; DRAWS <- if (length(args) > 3) as.integer(args[4]) else 200000L
CORES <- as.integer(Sys.getenv("BARTMACHINE_THREADS", "4"))
ALPHA <- 0.7; BETA <- 0.5; NU <- 3; LAMBDA <- 0.02; V <- 0.25; A <- 1; B <- 2; psplit <- function(d) ALPHA / (1 + d)^BETA
for (e in as.list(parse(file.path(args[2], "calibration", "stationarity", "exact_check.R"))))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]])[1] %in% c("enumerate", "sparse_prior")) eval(e, globalenv())
y <- c(-1, 0.3, 1.2, 0.8); yt <- (y - min(y)) / diff(range(y)) - 0.5
ln_bb <- function(M, most) lchoose(most, M) + lbeta(A + M, B + most - M) - lbeta(A, B)
ls2 <- seq(-14, 9, length.out = 1500); ln_sig <- -NU / 2 * ls2 - NU * LAMBDA / (2 * exp(ls2))  # the prior density of log sigma^2, up to a constant
posterior <- function(X, most, sparse) {
  trees <- enumerate(X, seq_along(y), 0, integer(0), list(sparse = sparse)); stopifnot(length(trees) < 200)
  keys <- vapply(trees, `[[`, "", "key"); C <- lapply(trees, function(t) { Z <- matrix(0, 4, 4); for (S in t$leaves) Z[S, S] <- 1; Z })
  part <- vapply(C, function(z) paste(z[upper.tri(z)], collapse = ""), ""); seen <- new.env()
  out <- do.call(rbind, lapply(seq_len(most), function(M) {
    i <- as.matrix(expand.grid(rep(list(seq_along(trees)), M))); i <- i[apply(i, 1, function(r) !is.unsorted(r)), , drop = FALSE]  # multisets
    ways <- apply(i, 1, function(r) factorial(M) / prod(factorial(table(r))))
    lik <- apply(i, 1, function(r) { k <- paste(c(M, sort(part[r])), collapse = "|")
      if (is.null(seen[[k]])) { e <- eigen(Reduce(`+`, C[r]) * V / M, symmetric = TRUE); q <- as.numeric(crossprod(e$vectors, yt))^2
        v <- outer(exp(ls2), e$values, `+`); seen[[k]] <- sum(exp(-0.5 * rowSums(log(v)) - 0.5 * colSums(q / t(v)) + ln_sig)) }
      seen[[k]] })
    w <- apply(i, 1, function(r) prod(vapply(trees[r], `[[`, 0, "w")))
    rules <- if (sparse) lapply(seq_len(nrow(i)), function(r) list(rules = unlist(lapply(trees[i[r, ]], `[[`, "rules"))))
    data.frame(M = M, key = apply(i, 1, function(r) paste(sort(keys[r]), collapse = " + ")), p = ways * lik * w * exp(ln_bb(M, most)), rules = if (sparse) I(rules) else NA) }))
  if (sparse) out$p <- out$p * sparse_prior(out$rules, ncol(X), draws = 2e6)
  setNames(out$p / sum(out$p), out$key)
}
settings <- function(most, sparse, seed, ...) modifyList(list(classification = FALSE, num_trees = most, num_burn_in = 1000L, thin = 1L, num_cuts = 0L, alpha = ALPHA, beta = BETA, k = 0.5 / sqrt(V), nu = NU,
  chisq_quantile = NU * LAMBDA, sample_var_y = 1, prob_grow = 2.5 / 9, prob_prune = 2.5 / 9, dispersed_starts = FALSE, mem_cache_for_speed = TRUE, num_chains = 1L, num_samples = DRAWS, sparse = sparse, seed = seed), list(...))
sizes_of <- function(f, most) { start <- f$tree_start[-length(f$tree_start)] + 1L; matrix(!(f$split_attribute[start] < 0 & f$value[start] == 0), nrow = most) }   # an empty tree has the value 0 exactly
check <- function(name, X, most, sparse, moves) {
  exact <- posterior(X, most, sparse)
  freqs <- do.call(rbind, parallel::mclapply(seq_len(RUNS), function(run) { Sys.setenv(SIZEBART = paste(c(A, B, 1 + run %% most, moves, 0), collapse = ","))
    f <- engine$bart_forest_arrays_cpp(engine$bart_build_cpp(X, y, settings(most, sparse, run), 1L, FALSE, FALSE)$forest)
    start <- f$tree_start[-length(f$tree_start)] + 1L; size <- diff(f$tree_start); node <- ifelse(f$split_attribute < 0, "L", sprintf("%d,%.6f", f$split_attribute, f$value))
    id <- vapply(split(node, rep(seq_along(size), size)), paste, "", collapse = ";"); first <- which(!duplicated(id))
    key_at <- function(t, i) { a <- start[t] + i; if (f$split_attribute[a] < 0) "L" else sprintf("(%s,%s,%s)", node[a], key_at(t, f$left_child[a]), key_at(t, f$left_child[a] + 1L)) }
    keys <- vapply(first, key_at, "", 0L); k <- matrix(keys[match(id, id[first])], nrow = most); k[!sizes_of(f, most)] <- NA
    code <- apply(k, 2, function(r) paste(r, collapse = "#")); u <- unique(code)
    ens <- vapply(strsplit(u, "#", fixed = TRUE), function(r) paste(sort(r[r != "NA"]), collapse = " + "), "")
    n <- tapply(tabulate(match(code, u)), ens, sum); if (!all(names(n) %in% names(exact))) stop("impossible: ", setdiff(names(n), names(exact))[1])
    out <- setNames(numeric(length(exact)), names(exact)); out[names(n)] <- n / DRAWS; out }, mc.cores = CORES, mc.preschedule = FALSE))
  if (!is.numeric(freqs)) stop(name, ": ", freqs[1])
  M <- 1 + lengths(regmatches(names(exact), gregexpr(" + ", names(exact), fixed = TRUE)))
  z_of <- function(fr, ex) (colMeans(fr) - ex) / (apply(fr, 2, sd) / sqrt(RUNS))
  big <- exact >= 0.002; z <- z_of(freqs[, big], exact[big]); by_M <- t(rowsum(t(freqs), M)); eM <- tapply(exact, M, sum); zM <- z_of(by_M, eM)
  ratio <- mean(z^2) / ((RUNS - 1) / (RUNS - 3)); ok <- ratio < 2.5 && max(abs(z)) < 6 && max(abs(zM)) < 5
  cat(sprintf("%-34s %s %6d ensembles  total variation %.4f  %3d big cells: mean z^2 %.2f, largest |z| %.1f   P(M): exact %s, sampled %s, z %s\n", name, if (ok) "ok  " else "FAIL", length(exact),
    0.5 * sum(abs(colMeans(freqs) - exact)), sum(big), ratio, max(abs(z)), paste(sprintf("%.4f", eM), collapse = " "), paste(sprintf("%.4f", colMeans(by_M)), collapse = " "), paste(sprintf("%.1f", zM), collapse = " ")))
  ok
}
X1 <- matrix(c(1, 2, 3, 3)); X2 <- cbind(c(1, 2, 3, 3), c(2, 1, 3, 3))
ok <- c(
  check("stump moves", X2, 2L, FALSE, c(1, 0, 0)), check("partner moves", X2, 2L, FALSE, c(0, 2, 0)), check("graft and stump moves", X2, 2L, FALSE, c(1, 0, 3)),
  check("all, one predictor, up to 3 trees", X1, 3L, FALSE, c(1, 2, 2)), check("all, two predictors", X2, 2L, FALSE, c(1, 2, 2)), check("all, sparse prior", X2, 2L, TRUE, c(1, 2, 2)))
# the prior, by a likelihood that tells nothing: M of 1, ..., 200 trees and the leaves per tree, 100 records, 5 predictors
set.seed(1); X <- matrix(runif(500), 100); yy <- rnorm(100); ALPHA <- 0.95; BETA <- 2
flat <- function(seed, size) { if (size) Sys.setenv(SIZEBART = "1,5,34,1,10,10,0") else Sys.unsetenv("SIZEBART")
  f <- engine$bart_forest_arrays_cpp(engine$bart_build_cpp(X, yy, settings(200L, FALSE, seed, k = 2, sample_var_y = 1e8, num_samples = 20000L), 1L, FALSE, FALSE)$forest)
  on <- if (size) sizes_of(f, 200L) else matrix(TRUE, 200, 20000); leaves <- matrix((diff(f$tree_start) + 1) / 2, nrow = 200); M <- colSums(on)
  c(M = mean(M), P10 = mean(M <= 10), P91 = mean(M > 91), leaves = sum(leaves[on]) / sum(M), leaves_small = sum((leaves * on)[, M <= 20]) / sum(M[M <= 20])) }
r <- do.call(rbind, parallel::mclapply(1:12, flat, size = TRUE, mc.cores = CORES)); r0 <- do.call(rbind, parallel::mclapply(1:12, flat, size = FALSE, mc.cores = CORES))
p <- exp(lchoose(200, 1:200) + lbeta(1 + 1:200, 205 - 1:200)); p <- p / sum(p); want <- c(sum(1:200 * p), sum(p[1:10]), sum(p[92:200]), mean(r0[, "leaves"]), mean(r0[, "leaves"]))
z <- (colMeans(r) - want) / sqrt(apply(r, 2, var) / 12 + c(0, 0, 0, 1, 1) * var(r0[, "leaves"]) / 12); cat("prior simulation: wanted, sampled, z\n"); print(rbind(wanted = want, sampled = colMeans(r), z = z), digits = 4)
ok <- c(ok, max(abs(z)) < 4); cat(if (all(ok)) "RESULT ok\n" else "RESULT fail\n"); quit(status = as.integer(!all(ok)))
