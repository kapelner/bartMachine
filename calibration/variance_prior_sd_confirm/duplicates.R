#!/usr/bin/env Rscript
# Looks for data sets of this study that share columns with a data set of the earlier ones, or with each other, whatever their names. Two columns (predictors or responses) match if at least
# 90% of the different values of the one with fewer, and at least 30 of them, occur in the other; numbers of up to 3 digits are left out, as they agree by chance. Prints every pair with a match; they are judged by hand.
# Usage, from the root: duplicates.R <data directory of fetch.R> <data directory of ../variance_prior_sd/fetch.R>, after Rscript datasets/download_data.R
args <- commandArgs(trailingOnly = TRUE)
read_dir <- function(dir) { f <- list.files(dir, "[.]rds$", full.names = TRUE); setNames(lapply(f, function(p) { d <- readRDS(p); c(asplit(d$x, 2), list(d$y)) }), sub("[.]rds$", "", basename(f))) }
new <- read_dir(args[1]); old <- read_dir(args[2])
for (n in c("r_boston", "r_concretedata", "r_ozone", "r_wine_red", "r_cpu", "r_baseballsalary", "r_triazine", "r_ankara", "r_forestfires", "r_parkinsonstotal")) {
  f <- file.path("datasets", paste0(n, ".csv")); if (file.exists(f)) old[[n]] <- Filter(is.numeric, as.list(utils::read.csv(f))) else cat("not checked:", n, "\n")
}
values <- function(d) Filter(function(v) length(v) >= 30, lapply(d, function(v) { v <- as.numeric(v); v <- v[is.finite(v)]; unique(signif(v[abs(v - signif(v, 3)) > 1e-9 * abs(v)], 6)) }))
new <- lapply(new, values); all <- c(new, lapply(old, values))
cat(length(new), "new data sets,", length(old), "earlier ones\n")
matches <- function(a, b) sum(vapply(a, function(u) any(vapply(b, function(v) { if (length(u) > length(v)) { w <- u; u <- v; v <- w }; mean(u %in% v) >= 0.9 }, NA)), NA))
for (i in seq_along(new)) for (j in seq_along(all)) if (j > i) { m <- matches(new[[i]], all[[j]]); if (m > 0) cat(names(new)[i], "and", names(all)[j], ":", m, "of", length(new[[i]]), "columns\n") }
