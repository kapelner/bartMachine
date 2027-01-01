#!/usr/bin/env Rscript
# Downloads the data sets that sources.csv keeps (left_out empty), an .rds each with a numeric matrix of predictors (factors as dummies), and writes fetched.csv.
# PMLB and Rdatasets at a fixed commit, OpenML by the number of the data set. Cleaned as calibration/run_study.R does (its clean_external(): missing predictors
# imputed, at most 30 levels a factor), but with at most 20,000 rows, so that the splits of a large set share few rows.
# tied: fewer than 20 different responses, or one response with at least 10% of the rows. Such data are not what the model is for
# (calibration/hetero_noise_collapse/README.md), and the study reports them apart.
# Rows that occur twice, response included, are kept once in the others.
# Usage, from the root of the repository: fetch.R <data directory>. Stops if one of them is missing.
to <- commandArgs(trailingOnly = TRUE)[1]; here <- "calibration/variance_prior_sd_confirm"
dir.create(to, showWarnings = FALSE, recursive = TRUE)
for (e in as.list(parse("calibration/run_study.R")))  # its definitions, not its runs
  if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% c("with_retries", "download_to_temp", "read_arff", "clean_external", "openml"))
    eval(e, globalenv())
EXTERNAL_MAX_N <- 20000L
PMLB <- "https://github.com/EpistasisLab/pmlb/raw/7c1f4bdc00136dc2e55c87fa6b8ba6e8af6d1a68/datasets"
RDATASETS <- "https://raw.githubusercontent.com/vincentarelbundock/Rdatasets/1dcc2bf5f955cc1224a3e1307256e1fe86b68dae/csv"
options(timeout = 900, warn = 1)
engine <- loadNamespace("bartMachine")
s <- read.csv(file.path(here, "sources.csv")); s$left_out[is.na(s$left_out)] <- ""; s$seed <- 970000L + seq_len(nrow(s)); s <- s[s$left_out == "", ]
info <- list()
for (i in seq_len(nrow(s))) {
  g <- s[i, ]
  if (g$collection == "PMLB") {
    d <- utils::read.delim(gzfile(download_to_temp(sprintf("%s/%s/%s.tsv.gz", PMLB, g$id, g$id), ".tsv.gz"))); licence <- "MIT (PMLB)"
  } else if (g$collection == "Rdatasets") {
    d <- utils::read.csv(download_to_temp(sprintf("%s/%s.csv", RDATASETS, g$id), ".csv"), stringsAsFactors = TRUE)[-1]; licence <- paste("GPL-3 (Rdatasets), from the R package", dirname(g$id))
  } else {
    about <- openml("data", g$id)$data_set_description
    d <- read_arff(download_to_temp(about$url, ".arff")); licence <- if (is.null(about$licence)) "not stated" else about$licence[1]
    d <- d[, setdiff(names(d), c(unlist(about$ignore_attribute), unlist(about$row_id_attribute))), drop = FALSE]
  }
  dropped <- intersect(strsplit(g$drop, ";")[[1]], names(d))
  if (g$collection == "Rdatasets" && length(dropped) != length(strsplit(g$drop, ";")[[1]])) stop(g$name, " lacks a column to drop: ", g$drop)
  if (!g$target %in% names(d)) stop("no column ", g$target, " in ", g$name)
  y <- as.numeric(as.character(d[[g$target]]))
  cl <- clean_external(d[, setdiff(names(d), c(g$target, dropped)), drop = FALSE], y, g$seed)
  x <- unname(engine$pre_process_training_data(cl$X)$data); stopifnot(is.finite(x), is.finite(cl$y), nrow(x) == length(cl$y))
  top <- max(table(cl$y)) / length(cl$y); distinct <- length(unique(cl$y))
  tied <- distinct < 20 || top >= 0.1; again <- duplicated(cbind(x, cl$y))
  if (!tied) { x <- x[!again, , drop = FALSE]; cl$y <- cl$y[!again] }  # a row that occurs twice would be in both parts of a split
  saveRDS(list(x = x, y = cl$y, kind = g$kind, tied = tied), file.path(to, paste0(g$name, ".rds")))
  info[[i]] <- data.frame(name = g$name, collection = g$collection, id = g$id, licence = licence, rows = nrow(x), columns = ncol(x), distinct_y = distinct, top_share = round(top, 3),
    tied = tied, repeated_rows = round(mean(again), 3), kind = g$kind)
  cat(sprintf("%-18s %5d x %3d, %5d responses, top %.3f, repeated rows %.3f, sd/IQR %.2f, columns: %s\n", g$name, nrow(x), ncol(x), distinct, top, mean(again), sd(cl$y) / IQR(cl$y),
    substr(paste(names(cl$X), collapse = " "), 1, 150)))
}
write.csv(do.call(rbind, info), file.path(to, "fetched.csv"), row.names = FALSE)
found <- sub("[.]rds$", "", list.files(to, "[.]rds$")); if (!setequal(found, s$name)) stop("not as in sources.csv: ", paste(c(setdiff(found, s$name), setdiff(s$name, found)), collapse = ", "))
