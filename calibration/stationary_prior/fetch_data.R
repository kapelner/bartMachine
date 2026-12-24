#!/usr/bin/env Rscript
# Downloads the OpenML-CTR23 and PMLB collections exactly as run_study.R's bench-ctr23-* and bench-pmlb-* do (same selection, cleaning and seeds,
# at most 3,000 rows), one .rds per data set (not kept in the repository), so that the fits need no network. Resumable; a failure is reported.
# Usage: fetch_data.R <data dir> <repository root>
args <- commandArgs(trailingOnly = TRUE)
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
source(file.path(here, "common.R")); load_study_definitions(args[2])
dir.create(args[1], recursive = TRUE, showWarnings = FALSE)
options(timeout = 300)
failed <- character()
save_one <- function(id, expr) {
  if (length(list.files(args[1], pattern = paste0("^", id, "[.]rds$")))) return(invisible())
  tryCatch({ saveRDS(expr, file.path(args[1], paste0(id, ".rds"))); cat(id, "ok\n") },
    error = function(e) { failed <<- c(failed, id); cat(id, "FAILED", conditionMessage(e), "\n") })
}
study <- with_retries(jsonlite::fromJSON(sprintf("https://www.openml.org/api/v1/json/study/%d", CTR23_STUDY)))$study
for (task_id in sort(as.integer(study$tasks$task_id))) save_one(paste0("ctr23_", task_id), {
  task <- with_retries(jsonlite::fromJSON(sprintf("https://www.openml.org/api/v1/json/task/%d", task_id)))$task
  source <- task$input$data_set[task$input$name == "source_data", , drop = FALSE]
  desc <- with_retries(jsonlite::fromJSON(sprintf("https://www.openml.org/api/v1/json/data/%s", source$data_set_id)))$data_set_description
  d <- read_arff(download_to_temp(desc$url, ".arff"))
  target <- source$target_feature
  if (!is.null(desc$ignore_attribute)) d <- d[, setdiff(names(d), desc$ignore_attribute), drop = FALSE]
  if (!is.null(desc$row_id_attribute)) d <- d[, setdiff(names(d), desc$row_id_attribute), drop = FALSE]
  c(clean_external(d[, setdiff(names(d), target), drop = FALSE], as.numeric(d[[target]]), 940000L + task_id), name = paste0("ctr23_", desc$name))
})
stats <- utils::read.delim(download_to_temp(file.path(PMLB_RAW, "pmlb", "all_summary_stats.tsv"), ".tsv"))
chosen <- subset(stats, task == "classification" & n_classes == 2 & n_instances >= 100 & n_instances <= 5000 & n_features <= 100 & !startsWith(dataset, "_deprecated"))
for (ds in sort(chosen$dataset)) save_one(paste0("pmlb_", ds), {
  d <- utils::read.delim(gzfile(download_to_temp(sprintf("%s/%s/%s.tsv.gz", PMLB_DATA, ds, ds), ".tsv.gz")))
  cl <- clean_external(d[, setdiff(names(d), "target"), drop = FALSE], d$target, 950000L + match(ds, chosen$dataset))
  list(X = cl$X, y = as.integer(cl$y == sort(unique(cl$y))[2]), name = paste0("pmlb_", ds))
})
source(file.path(args[2], "datasets", "download_data.R"))
for (nm in names(DOWNLOADED_MD5)) tryCatch(ensure_datasets(nm, file.path(args[2], "datasets")), error = function(e) { failed <<- c(failed, nm); cat(nm, "FAILED", conditionMessage(e), "\n") })
cat("failed:", if (length(failed)) failed else "none", "\n")
