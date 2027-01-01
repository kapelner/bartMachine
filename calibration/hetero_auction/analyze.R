#!/usr/bin/env Rscript
# Tables of study.R. Usage: analyze.R <directory of its .rds files> [those of later runs, whose settings replace the earlier ones]. Ratios of the RMSE and CRPS to those of the constant-variance model at the default length on the same split: geometric
# means with standard errors over splits. "large": the held-out responses above the upper quartile. s: medians over rows and draws, in units of sd(y).
args <- commandArgs(TRUE); r <- NULL
for (a in args) { files <- list.files(a, "\\.rds$", full.names = TRUE, recursive = TRUE); stopifnot(!anyDuplicated(basename(files))); new <- do.call(rbind, lapply(files, readRDS))
  for (n in c("rmse_mean", "max_s")) if (is.null(new[[n]])) new[[n]] <- NA
  cat(sprintf("%s: %d fits\n", basename(a), nrow(new))); r <- rbind(r[!r$setting %in% new$setting, ], new) }
cat(sprintf("%d fits used, commits %s, with non-finite draws %d\n", nrow(r), paste(unique(substr(r$sha, 1, 8)), collapse = " "), sum(r$nonfinite > 0)))
row <- function(...) cat("|", paste(c(...), collapse = " | "), "|\n"); header <- function(...) { row(...); cat("|", strrep("---|", length(c(...))), "\n", sep = "") }
se <- function(x) sd(x) / sqrt(length(x)); order_of <- vapply(strsplit(regmatches(script <- readLines("calibration/hetero_auction/study.R"), gregexpr("S\\(\"[^\"]+\"", script)) |> unlist(), "\""), `[`, "", 2)
ratio <- function(a, base, column) { x <- log(a[[column]] / base[[column]][match(a$rep, base$rep)]); x <- x[is.finite(x)]; if (length(x)) sprintf("%.3f (%.3f)", exp(mean(x)), exp(mean(x)) * se(x)) else "" }
num <- function(x, d = 2) if (all(is.na(x))) "" else sprintf("%.*f", d, mean(x))
for (s in unique(r$set)[order(unique(r$set) != "auction_verification")]) { q <- r[r$set == s, ]; b <- q[q$setting == "constant", ]
  cat("\n## ", s, "\n\n", sep = ""); header("setting", "splits", "RMSE / constant", "RMSE of predict(), log(y) only", "RMSE of the median split, share of sd(y)", "large y", "other y", "a single chain", "training data", "CRPS / constant", "coverage", "held-out log density", "log density of the training data", "s, large y", "s, other", "median R-hat of f", "large y", "accepted moves, %", "nodes per mean tree", "seconds")
  for (a in intersect(order_of, q$setting)) { v <- q[q$setting == a, ]; row(a, nrow(v), ratio(v, b, "rmse"), if (startsWith(a, "log")) sprintf("%.3g to %.3g", min(v$rmse_mean / b$rmse[match(v$rep, b$rep)]), max(v$rmse_mean / b$rmse[match(v$rep, b$rep)])) else "", sprintf("%.3f", median(v$rmse / v$sd_y)), ratio(v, b, "rmse_large"), ratio(v, b, "rmse_other"), ratio(v, b, "rmse_chain"), ratio(v, b, "rmse_train"), ratio(v, b, "crps"), num(v$cover, 1), num(v$ln), num(v$ln_train),
    if (startsWith(a, "log")) c("", "") else sprintf("%.4f", c(mean(v$s_large / v$sd_y), mean(v$s_other / v$sd_y))), num(v$rhat), num(v$rhat_large), num(100 * v$acceptance, 1), num(v$nodes, 1), num(v$secs, 0)) } }
