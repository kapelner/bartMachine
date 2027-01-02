# Real data of OpenML for the crash corpus (crash_corpus.R), downloaded when they are needed and kept in the folder CRASH_CORPUS_CACHE (default: a temporary one):
#   cc18   OpenML-CC18, the curated suite of 72 classification data sets (https://www.openml.org/s/99): up to 46 classes and 3,072 predictors
#   genes  more predictors than rows: gene expression, mass spectra and the like, up to 54,621 predictors; also near-infrared spectra of soil, whose neighbouring
#          columns are almost equal
#   Rscript scripts/crash_corpus/openml.R cc18,genes    downloads them, several at a time, and exits with 1 if one is missing
# A data set has at most OPENML_MAX_N rows, drawn with a seed of its own, so it is the same in every run. Missing values and constant columns stay.

OPENML_MAX_N <- 1000L
CC18 <- c(3L, 6L, 11L, 12L, 14L, 15L, 16L, 18L, 22L, 23L, 28L, 29L, 31L, 32L, 37L, 38L, 44L, 46L, 50L, 54L, 151L, 182L, 188L, 300L, 307L, 458L, 469L, 554L, 1049L, 1050L, 1053L, 1063L,
  1067L, 1068L, 1461L, 1462L, 1464L, 1468L, 1475L, 1478L, 1480L, 1485L, 1486L, 1487L, 1489L, 1494L, 1497L, 1501L, 1510L, 1590L, 4134L, 4534L, 4538L, 6332L, 23381L, 23517L, 40499L, 40668L,
  40670L, 40701L, 40923L, 40927L, 40966L, 40975L, 40978L, 40979L, 40982L, 40983L, 40984L, 40994L, 40996L, 41027L)
GENES <- c(riboflavin = 46983L, liverTox = 46133L, soil_cv = 47076L, soil_h = 47079L, # regression
  GCM = 1106L, OVA_Breast = 1128L, lymphoma_11classes = 1109L, ovarianTumour = 1086L, amazon_reviews = 1457L, arcene = 1458L, Colon = 45087L, SRBCT = 45101L)
names(CC18) <- paste0("cc18_", CC18)
names(GENES) <- paste0("genes_", names(GENES))

with_retries <- function(f, tries = 4L) {
  for (i in seq_len(tries)) {
    out <- tryCatch(f(), error = identity)
    if (!inherits(out, "error")) return(out)
    if (i < tries) Sys.sleep(10 * i)
  }
  stop(out)
}

# The header of an ARFF file and max_n of its records, read in pieces, as some files have hundreds of MB
sampled_arff <- function(path, max_n) {
  con <- file(path, "r")
  on.exit(close(con))
  header <- character()
  repeat {
    line <- readLines(con, 1L, warn = FALSE)
    if (length(line) == 0) stop("no @data in ", path)
    header <- c(header, line)
    if (grepl("^\\s*@data", line, ignore.case = TRUE)) break
  }
  kept <- character()
  key <- numeric()
  at <- integer()
  read <- 0L
  while (length(lines <- readLines(con, 2000L, warn = FALSE))) {
    lines <- lines[grepl("\\S", lines) & !startsWith(lines, "%")]
    kept <- c(kept, lines)
    key <- c(key, stats::runif(length(lines)))
    at <- c(at, read + seq_along(lines))
    read <- read + length(lines)
    if (length(kept) > max_n) {
      best <- order(key)[seq_len(max_n)]
      kept <- kept[best]; key <- key[best]; at <- at[best]
    }
  }
  # foreign does not know the type "integer"
  attribute <- grepl("^\\s*@attribute", header, ignore.case = TRUE)
  header[attribute] <- sub("\\s+integer\\s*$", " NUMERIC", header[attribute], ignore.case = TRUE)
  small <- tempfile(fileext = ".arff")
  on.exit(unlink(small), add = TRUE)
  # nor quotes and percent signs with a backslash, as in 'Dinki\'s'
  writeLines(gsub("\\%", "%", gsub("\\'", "", c(header, kept[order(at)]), fixed = TRUE), fixed = TRUE), small, useBytes = TRUE)
  foreign::read.arff(small)
}

read_openml <- function(id) {
  cache <- Sys.getenv("CRASH_CORPUS_CACHE", file.path(tempdir(), "openml"))
  dir.create(cache, recursive = TRUE, showWarnings = FALSE)
  kept <- file.path(cache, paste0(id, ".rds"))
  if (file.exists(kept)) return(readRDS(kept))
  set.seed(id)
  description <- with_retries(function() {
    answer <- tempfile()
    utils::download.file(sprintf("https://www.openml.org/api/v1/json/data/%d", id), answer, quiet = TRUE)
    jsonlite::fromJSON(answer)$data_set_description
  })
  raw <- tempfile(fileext = ".arff")
  on.exit(unlink(raw))
  options(timeout = max(1200, getOption("timeout")))
  with_retries(function() if (utils::download.file(description$url, raw, mode = "wb", quiet = TRUE) != 0) stop("download of ", id, " failed"))
  data <- sampled_arff(raw, OPENML_MAX_N)
  target <- description$default_target_attribute
  if (!isTRUE(target %in% names(data))) stop("no column ", target, " in data set ", id)
  data <- data[!is.na(data[[target]]), , drop = FALSE]
  y <- data[[target]]
  if (is.character(y)) y <- factor(y)
  out <- list(X = data[setdiff(names(data), c(target, description$ignore_attribute, description$row_id_attribute))], y = as.numeric(if (is.factor(y)) droplevels(y) else y))
  part <- paste0(kept, ".", Sys.getpid())
  saveRDS(out, part)
  file.rename(part, kept)
  out
}

if (sys.nframe() == 0L) { # run as a script
  wanted <- strsplit(commandArgs(trailingOnly = TRUE)[1], ",", fixed = TRUE)[[1]]
  ids <- c(if ("cc18" %in% wanted) CC18, if ("genes" %in% wanted) GENES)
  if (length(ids) == 0) stop("usage: openml.R cc18,genes")
  said <- parallel::mclapply(seq_along(ids), function(i) tryCatch({
    d <- read_openml(ids[[i]])
    sprintf("%s: %d rows, %d predictors, %d values of the response, %.1f%% missing", names(ids)[i], nrow(d$X), ncol(d$X), length(unique(d$y)), 100 * mean(vapply(d$X, function(v) mean(is.na(v)), 0)))
  }, error = function(e) paste0("FAILED ", names(ids)[i], ": ", conditionMessage(e))), mc.cores = 3L, mc.preschedule = FALSE)
  said <- vapply(said, function(s) if (is.character(s)) s[1] else "FAILED: the process ended", "")
  writeLines(said)
  quit(status = if (any(startsWith(said, "FAILED"))) 1L else 0L)
}
