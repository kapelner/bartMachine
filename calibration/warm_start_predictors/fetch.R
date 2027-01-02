#!/usr/bin/env Rscript
# The real data sets of datasets.csv, an .rds each: a numeric matrix x (factors as dummies) and y. Usage: fetch.R <data folder>, from the root of the repository.
to <- commandArgs(trailingOnly = TRUE)[1]; dir.create(to, showWarnings = FALSE, recursive = TRUE); options(timeout = 600)
for (e in as.list(parse("calibration/run_study.R"))) if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
  as.character(e[[2]]) %in% c("EXTERNAL_MAX_N", "with_retries", "download_to_temp", "read_arff", "clean_external")) eval(e, globalenv())
engine <- loadNamespace("bartMachine"); sets <- read.csv("calibration/warm_start_predictors/datasets.csv")
description <- function(id) { for (k in 1:8) { text <- tryCatch(paste(readLines(sprintf("https://www.openml.org/api/v1/json/data/%d", id), warn = FALSE), collapse = "\n"), error = conditionMessage)
  out <- tryCatch(jsonlite::parse_json(text, simplifyVector = TRUE)$data_set_description, error = function(e) NULL); if (!is.null(out)) return(out); Sys.sleep(15 * k) }; stop("no answer about ", id) }
read_sparse <- function(path) {                                              # rows such as {0 CHEMBL1,5 1,...}; what is not given is 0
  l <- readLines(path, warn = FALSE); at <- grep("^@data", l, ignore.case = TRUE)[1]; a <- l[seq_len(at)]; a <- a[grepl("^@attribute", a, ignore.case = TRUE)]
  nm <- gsub("['\"]", "", sub("^@\\S+\\s+('[^']*'|\"[^\"]*\"|\\S+)\\s.*$", "\\1", a)); rows <- l[-seq_len(at)]; rows <- rows[startsWith(trimws(rows), "{")]
  x <- matrix(0, length(rows), length(nm), dimnames = list(NULL, nm))
  for (i in seq_along(rows)) { z <- strsplit(trimws(strsplit(gsub("[{}]", "", rows[i]), ",")[[1]]), "\\s+"); z <- z[lengths(z) == 2]; j <- as.integer(vapply(z, `[`, "", 1)) + 1L
    x[i, j] <- suppressWarnings(as.numeric(vapply(z, `[`, "", 2))) }
  as.data.frame(x[, colSums(is.na(x)) == 0, drop = FALSE], check.names = FALSE) }          # the name of the molecule is the only text
for (i in seq_len(nrow(sets))) {
  s <- sets[i, ]
  if (s$source == "repo") { d <- read.csv(file.path("datasets", paste0(s$data, ".csv"))); y <- d[[if (s$data == "r_german_credit") "Amount" else ncol(d)]]; d <- d[, names(d) != (if (s$data == "r_german_credit") "Amount" else names(d)[ncol(d)])]
  } else { a <- description(s$id); f <- download_to_temp(a$url, ".arff"); d <- if (grepl("sparse", a$format, ignore.case = TRUE)) read_sparse(f) else read_arff(f)
    d <- d[, setdiff(names(d), c(a$ignore_attribute, a$row_id_attribute)), drop = FALSE]; stopifnot(a$default_target_attribute %in% names(d)); y <- d[[a$default_target_attribute]]; d <- d[, names(d) != a$default_target_attribute, drop = FALSE] }
  if (s$type == "bin") { l <- as.character(y); u <- unique(l[!is.na(l)]); n <- suppressWarnings(as.numeric(u)); u <- if (anyNA(n)) sort(u, method = "radix") else u[order(n)]
    y <- ifelse(is.na(l), NA, as.numeric(match(l, u) > ceiling(length(u) / 2))) } else y <- as.numeric(as.character(y))           # of several classes, the first half against the others
  d[] <- lapply(d, function(v) { if (is.factor(v) || is.character(v)) { v <- as.character(v); l <- unique(v[!is.na(v)]); if (!anyNA(suppressWarnings(as.numeric(l)))) return(as.numeric(v)); if (length(l) == 2) return(as.numeric(v == max(l))); factor(v) } else v })
  d <- clean_external(d, y, 960000L + i); x <- unname(engine$pre_process_training_data(d$X)$data); stopifnot(all(is.finite(x)), all(is.finite(d$y)), s$type == "reg" || all(d$y %in% 0:1))
  saveRDS(list(x = x, y = d$y, type = s$type), file.path(to, paste0(s$data, ".rds")))
  cat(sprintf("%-20s %5d rows %5d columns, mean of y %.3f, %d different\n", s$data, nrow(x), ncol(x), mean(d$y), length(unique(d$y))))
}
stopifnot(length(list.files(to, "[.]rds$")) == nrow(sets))
