# Rscript count.R BATCH: fits, failures and non-finite results per batch
for (b in commandArgs(TRUE)) { f <- list.files(file.path("calibration/centre_of_f/runs", b), "rds$", full.names = TRUE); l <- lapply(f, readRDS)
  bad <- unlist(lapply(l, function(r) r$failed)); fin <- unlist(lapply(l, function(r) vapply(r$fits, function(v) all(is.finite(unlist(v[c("rmse", "ln", "mae", "sigma")]))), NA)))
  cat(b, ":", length(f), "files,", length(fin), "results,", length(bad), "failed,", sum(!fin), "not finite; seconds per file", mean(sapply(l, function(r) sum(sapply(r$fits, `[[`, "secs")))), "\n"); if (length(bad)) print(table(paste(names(bad), bad)))
  print(table(sub("-[0-9]+$", "", sub(".rds", "", basename(f), fixed = TRUE)))) }
