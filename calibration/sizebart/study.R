#!/usr/bin/env Rscript
# Step 4 (RULE-4.md): the prototype against fixed numbers of trees and cross-validation. Needs the patched package. Usage: study.R <out dir> <repository root> <data dir> <shard> <shards> <first rep> <last rep>
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "setup.R"))
ARMS4 <- list(t50 = c(50, 250), t100 = c(100, 250), t200 = c(200, 250), size = c(200, 250), t50_long = c(50, 1000), t200_long = c(200, 1000), size_long = c(200, 1000))
MOVES <- "1,5,34,1,10,10,1"
names_ <- c(names(SIMS), sub("[.]rds$", "", list.files(DATA, "[.]rds$"))); stopifnot(length(names_) == length(SIMS) + 35)
units <- list(); for (r in as.integer(args[6]):as.integer(args[7])) for (n in names_) units[[length(units) + 1]] <- list(id = paste(n, r, sep = "__"), name = n, rep = r)
units <- units[seq_along(units) %% as.integer(args[5]) == as.integer(args[4]) %% as.integer(args[5])]
rhat <- function(x) { h <- nrow(x) %/% 2; s <- cbind(x[seq_len(h), , drop = FALSE], x[nrow(x) + 1 - seq_len(h), , drop = FALSE]); w <- mean(apply(s, 2, var)); if (w == 0) NA else sqrt((h - 1) / h + var(colMeans(s)) / w) }
ess <- function(x) sum(apply(x, 2, function(v) { if (var(v) == 0) return(0); a <- ar(v, aic = TRUE); min(length(v), length(v) * var(v) / (a$var.pred / (1 - sum(a$ar))^2)) }))
unit <- function(u) {
  d <- get_data(u$name, u$rep); base <- 1000L * (sum(utf8ToInt(u$name) * seq_len(nchar(u$name))) %% 100000L) + 50L * u$rep
  set.seed(base); fold <- sample(rep_len(1:5, length(d$y)))
  do.call(rbind, lapply(seq_along(ARMS4), function(s) tryCatch({
    a <- ARMS4[[s]]; arm <- names(ARMS4)[s]; sized <- startsWith(arm, "size"); trace <- tempfile()
    if (sized) Sys.setenv(SIZEBART = MOVES, SIZEBART_TRACE = trace) else Sys.unsetenv(c("SIZEBART", "SIZEBART_TRACE"))
    t0 <- proc.time(); m <- fit(d$X, d$y, a[1], base + s, burn = a[2]); v <- c(cpu = cpu(t0)); Sys.unsetenv(c("SIZEBART", "SIZEBART_TRACE")); v <- c(v, metrics(m, d))
    if (sized) { x <- as.matrix(read.csv(trace, header = FALSE)); stopifnot(nrow(x) == CHAINS, ncol(x) == 12 + a[2] + DRAWS / CHAINS)   # a line per chain: tried and accepted moves, then M after every iteration
      M <- t(x[, -seq_len(12 + a[2])]); rate <- colSums(x[, seq(2, 12, 2)]) / colSums(x[, seq(1, 11, 2)])
      v <- c(v, M = mean(M), M_lo = quantile(M, 0.05, names = FALSE), M_hi = quantile(M, 0.95, names = FALSE), M_rhat = rhat(M), M_ess = ess(M), setNames(rate, paste0("accepted_", c("stump_birth", "stump_death", "partner_birth", "partner_death", "graft_birth", "graft_death")))) }
    if (arm %in% c("t50", "t200")) { oof <- numeric(length(d$y)); t0 <- proc.time()
      for (j in 1:5) oof[fold == j] <- predict(fit(d$X[fold != j, , drop = FALSE], d$y[fold != j], a[1], base + 5L + 5L * s + j, chains = 1L), d$X[fold == j, , drop = FALSE], verbose = FALSE)
      v <- c(v, cv_error = sqrt(mean((oof - d$y)^2)), cv_cpu = cpu(t0)) }
    v <- c(v, failed = 0)
    data.frame(data = u$name, rep = u$rep, n = length(d$y), p = ncol(d$X), n_test = length(d$yt), arm = arm, metric = names(v), value = unname(v))
  }, error = function(e) { cat("FIT FAILED", u$id, names(ARMS4)[s], conditionMessage(e), "\n")
    data.frame(data = u$name, rep = u$rep, n = length(d$y), p = ncol(d$X), n_test = length(d$yt), arm = names(ARMS4)[s], metric = "failed", value = 1) })))
}
run_units(units, unit, args[1])
