#!/usr/bin/env Rscript
# Looks for sources that share columns with a source of the first study or with each other, whatever their names: two columns (predictors or targets) match
# if at least 90% of the distinct values with more than 3 significant digits of the one with fewer, and at least 30 of them, occur in the other. Prints the pairs with 2 or more matching
# columns, or a matching target; they are judged by hand (README). Usage: duplicates.R <new data dir> <old data dir> <datasets dir>
args <- commandArgs(trailingOnly = TRUE)
read_dir <- function(dir) { f <- list.files(dir, "[.]rds$", full.names = TRUE); setNames(lapply(f, function(p) { d <- readRDS(p); c(as.list(d$X), list(TARGET = d$y)) }), sub("[.]rds$", "", basename(f))) }
new <- read_dir(args[1]); old <- read_dir(args[2])
USED <- c("r_boston", "r_concretedata", "r_ozone", "r_wine_red", "r_cpu", "r_baseballsalary", "r_triazine", "r_ankara", "r_compactiv", "r_pole", "c_breastcancer", "c_ionosphere")
for (nm in USED) { f <- file.path(args[3], paste0(nm, ".csv")); if (file.exists(f)) old[[nm]] <- as.list(utils::read.csv(f, header = FALSE, skip = 1, nrows = 9000)) else cat("not checked:", nm, "\n") }
sig <- function(d) Filter(function(v) length(v) >= 30, lapply(d, function(v) if (is.numeric(v)) unique(signif(v[v != round(v) & abs(v - signif(v, 3)) > 1e-9 * abs(v)], 5)) else NULL))
new <- lapply(new, sig); old <- lapply(old, sig)
matches <- function(a, b) sum(vapply(a, function(u) any(vapply(b, function(v) { if (length(u) > length(v)) { w <- u; u <- v; v <- w }; mean(u %in% v) >= 0.9 }, NA)), NA))
all <- c(new, old)
for (i in seq_along(new)) for (j in seq_along(all)) if (j > i) { m <- matches(new[[i]], all[[j]]); if (m >= 2 || (m == 1 && length(new[[i]]) <= 3)) cat(names(new)[i], names(all)[j], m, "of", length(new[[i]]), "columns\n") }
