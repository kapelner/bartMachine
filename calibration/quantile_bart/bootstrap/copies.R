#!/usr/bin/env Rscript
# What do the copies of a record in a resample do to a refit? See README.md here.
#   R_LIBS=<private install> scripts/dev/run_copy.sh <parent> calibration/quantile_bart/bootstrap/copies.R <out.rds> [data sets = 6] [resamples = 30]
# Ordinary fits. At the records themselves: how far the refit moves towards a response that is in the resample 0, 1, 2 or more times; and the scale of the errors and the size of the
# trees, against the ordinary fit to the data and against fits to as many different records without copies (0.632 n) and to n new records.
source(file.path(Sys.getenv("RUN_DIR"), "code", "simulation.R"))
args <- commandArgs(trailingOnly = TRUE)
num_data <- if (length(args) > 1) as.integer(args[2]) else 6L
B <- if (length(args) > 2) as.integer(args[3]) else 30L
kinds <- c("original", "bootstrap", "distinct", "new")
out <- list()
for (i in seq_len(num_data)) for (n in c(500L, 2000L)) for (p in c(0.5, 0.95)) {
  d <- simulate("skewed", n, 5500000L + 10L * i + n)
  f <- predict(fit(d, seq_len(n), p, ORDINARY, 1), d$X, verbose = FALSE)
  tasks <- expand.grid(kind = kinds, b = seq_len(B), stringsAsFactors = FALSE)
  r <- mclapply(seq_len(nrow(tasks)), function(j) {
    kind <- tasks$kind[j]
    set.seed(10000L * i + tasks$b[j])
    rows <- switch(kind, original = , new = seq_len(n), RESAMPLING[[kind]]$rows(n))
    data <- if (kind == "new") simulate("skewed", n, 5600000L + 1000L * i + tasks$b[j] + n) else d
    m <- fit(data, rows, p, ORDINARY, 100L + tasks$b[j])
    s <- mean(sqrt(get_sigsqs(m)))
    leaves <- mean(bartMachine:::get_num_leaves_by_chain(m)) / 50  # per tree
    move <- NA
    if (kind %in% c("bootstrap", "distinct")) {
      toward <- (predict(m, d$X, verbose = FALSE) - f) * sign(d$y - f)
      move <- tapply(toward, list(ifelse(d$y > f, "above", "below"), factor(pmin(tabulate(rows, n), 3), 0:3)), mean)
    }
    list(s = s, leaves = leaves, move = move)
  }, mc.cores = workers)
  if (any(vapply(r, inherits, TRUE, "try-error"))) stop(r[[which(vapply(r, inherits, TRUE, "try-error"))[1]]])
  for (kind in kinds) {
    k <- which(tasks$kind == kind)
    moves <- if (kind %in% c("bootstrap", "distinct")) apply(simplify2array(lapply(r[k], `[[`, "move")), 1:2, mean, na.rm = TRUE) else matrix(NA_real_, 2, 4, dimnames = list(NULL, 0:3))
    out[[length(out) + 1]] <- data.frame(data = i, n, quantile = p, kind, sd_errors = mean(vapply(r[k], `[[`, 0, "s")), leaves = mean(vapply(r[k], `[[`, 0, "leaves")),
      above = moves[1, , drop = FALSE], below = moves[2, , drop = FALSE], row.names = NULL)
  }
  saveRDS(do.call(rbind, out), args[1])
}
d <- do.call(rbind, out); options(width = 200)
print(aggregate(d[-(1:4)], d[c("kind", "quantile", "n")], mean), digits = 3)
