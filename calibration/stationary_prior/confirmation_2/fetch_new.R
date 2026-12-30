#!/usr/bin/env Rscript
# Downloads the sources that sources.csv keeps (left_out empty), cleaned like the collections of the first study (clean_external() of
# ../../run_study.R: at most 3,000 rows drawn with a fixed seed, imputed missing values, at most 30 levels a factor), one .rds per source in a
# git-ignored folder. Resumable. A numeric target is kept as it is; a class target becomes 0/1, with 1 the rarer class.
# Usage: fetch_new.R <data dir> <repository root>     Also writes <data dir>/fetched.csv: OpenML's licence field, target, rows and columns kept.
args <- commandArgs(trailingOnly = TRUE)
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
STUDY_NAMES <- c("EXTERNAL_MAX_N", "with_retries", "download_to_temp", "read_arff", "clean_external", "PMLB_RAW", "PMLB_DATA")
for (e in as.list(parse(file.path(args[2], "calibration", "run_study.R"))))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% STUDY_NAMES) eval(e, globalenv())
dir.create(args[1], recursive = TRUE, showWarnings = FALSE)
options(timeout = 900)
s <- read.csv(file.path(here, "sources.csv")); s$left_out[is.na(s$left_out)] <- ""; s$no <- seq_len(nrow(s)); s <- s[s$left_out == "", ]
failed <- character(); info <- list()
for (i in seq_len(nrow(s))) {
  name <- paste0(if (s$task[i] == "regression") "new_r_" else "new_c_", make.names(s$name[i])); file <- file.path(args[1], paste0(name, ".rds"))
  if (!file.exists(file)) tryCatch({
    if (s$collection[i] == "PMLB") {
      d <- utils::read.delim(gzfile(download_to_temp(sprintf("%s/%s/%s.tsv.gz", PMLB_DATA, s$name[i], s$name[i]), ".tsv.gz"))); target <- "target"; licence <- "MIT (PMLB)"
    } else {
      desc <- with_retries(jsonlite::fromJSON(sprintf("https://www.openml.org/api/v1/json/data/%s", s$id[i])))$data_set_description
      d <- read_arff(download_to_temp(desc$url, ".arff")); target <- desc$default_target_attribute; licence <- if (is.null(desc$licence)) "not stated" else desc$licence[1]
      d <- d[, setdiff(names(d), c(unlist(desc$ignore_attribute), unlist(desc$row_id_attribute))), drop = FALSE]
      if (!target %in% names(d)) target <- names(d)[match(make.names(target), make.names(names(d)))]
      stopifnot(!is.na(target))
    }
    y <- d[[target]]
    if (s$task[i] == "classification") { t <- table(as.character(y)); stopifnot(length(t) == 2); y <- as.integer(as.character(y) == names(t)[which.min(t)]) } else y <- as.numeric(as.character(y))
    cl <- clean_external(d[, setdiff(names(d), target), drop = FALSE], y, 960000L + s$no[i])
    saveRDS(list(X = cl$X, y = cl$y, name = name, collection = s$collection[i], id = s$id[i], target = target, licence = licence), file)
    cat(name, "ok", dim(cl$X), "\n")
  }, error = function(e) { failed <<- c(failed, name); cat(name, "FAILED", conditionMessage(e), "\n") })
  if (file.exists(file)) { x <- readRDS(file)
    info[[name]] <- data.frame(name = name, collection = x$collection, id = x$id, target = x$target, licence = x$licence, rows = length(x$y), columns = ncol(x$X), distinct_y = length(unique(x$y))) }
}
write.csv(do.call(rbind, info), file.path(args[1], "fetched.csv"), row.names = FALSE)
cat("failed:", if (length(failed)) failed else "none", "\n")
