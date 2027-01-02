#!/usr/bin/env Rscript
# Step 1b: every size on every data set and replicate, with the out-of-fold error that cross-validation would see. Usage: sizes.R <out dir> <repository root> <data dir> <shard> <shards> <first rep> <last rep>
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "setup.R"))
SIZES <- c(10L, 25L, 50L, 100L, 200L)
names_ <- c(names(SIMS), sub("[.]rds$", "", list.files(DATA, "[.]rds$"))); stopifnot(length(names_) == length(SIMS) + 35)
units <- list(); for (r in as.integer(args[6]):as.integer(args[7])) for (n in names_) units[[length(units) + 1]] <- list(id = paste(n, r, sep = "__"), name = n, rep = r)
units <- units[seq_along(units) %% as.integer(args[5]) == as.integer(args[4]) %% as.integer(args[5])]
unit <- function(u) {
  d <- get_data(u$name, u$rep); base <- 1000L * (sum(utf8ToInt(u$name) * seq_len(nchar(u$name))) %% 100000L) + 50L * u$rep
  set.seed(base); fold <- sample(rep_len(1:5, length(d$y)))
  do.call(rbind, lapply(seq_along(SIZES), function(s) tryCatch({
    t0 <- proc.time(); m <- fit(d$X, d$y, SIZES[s], base + s); t_fit <- cpu(t0); v <- metrics(m, d)
    oof <- numeric(length(d$y)); t0 <- proc.time()
    for (j in 1:5) oof[fold == j] <- predict(fit(d$X[fold != j, , drop = FALSE], d$y[fold != j], SIZES[s], base + 5L + 5L * s + j, chains = 1L), d$X[fold == j, , drop = FALSE], verbose = FALSE)
    v <- c(v, cv_error = sqrt(mean((oof - d$y)^2)), cpu = t_fit, cv_cpu = cpu(t0), failed = 0)
    data.frame(data = u$name, rep = u$rep, n = length(d$y), p = ncol(d$X), n_test = length(d$yt), size = SIZES[s], metric = names(v), value = unname(v))
  }, error = function(e) { cat("FIT FAILED", u$id, SIZES[s], conditionMessage(e), "\n")
    data.frame(data = u$name, rep = u$rep, n = length(d$y), p = ncol(d$X), n_test = length(d$yt), size = SIZES[s], metric = "failed", value = 1) })))
}
run_units(units, unit, args[1])
