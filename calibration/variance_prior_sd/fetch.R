#!/usr/bin/env Rscript
# Downloads the 35 regression tasks of OpenML-CTR23 as calibration/run_study.R does (its functions, cleaning and seeds), an .rds each with a numeric matrix of predictors
# (factors as dummies). Usage: fetch.R <data directory>, from the root of the repository. Stops if one of them is missing.
to <- commandArgs(trailingOnly = TRUE)[1]
dir.create(to, showWarnings = FALSE, recursive = TRUE)
for (e in as.list(parse("calibration/run_study.R"))) {  # its definitions, not its runs
  if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% c("EXTERNAL_MAX_N", "with_retries", "download_to_temp", "read_arff",
    "clean_external", "CTR23_STUDY")) eval(e, globalenv())
}
options(timeout = 300)
engine <- loadNamespace("bartMachine")
json <- function(what, id) {  # the server answers now and then with a page that is not JSON
  url <- sprintf("https://www.openml.org/api/v1/json/%s/%s", what, id)
  for (attempt in 1:8) {
    text <- tryCatch(paste(readLines(url, warn = FALSE), collapse = "\n"), error = conditionMessage)
    out <- tryCatch(jsonlite::parse_json(text, simplifyVector = TRUE), error = function(e) NULL)
    if (!is.null(out)) return(out)
    cat("attempt", attempt, "at", url, "gave:", substr(gsub("[[:space:]]+", " ", text), 1, 300), "\n")
    Sys.sleep(15 * attempt)
  }
  stop("no answer from ", url)
}
# the data set and the response of a task: an object until December 2026, since then XML in a text (run_study.R knows only the former)
source_of <- function(task) {
  at <- task$input$name == "source_data"
  if (!is.null(task$input$data_set)) return(as.list(task$input$data_set[at, c("data_set_id", "target_feature")]))
  field <- function(name) sub(sprintf(".*<oml:%s>([^<]*)</oml:%s>.*", name, name), "\\1", task$input$value[at])
  list(data_set_id = field("data_set_id"), target_feature = field("target_feature"))
}
tasks <- sort(as.integer(json("study", CTR23_STUDY)$study$tasks$task_id))
for (task_id in tasks) {
  source <- source_of(json("task", task_id)$task)
  about <- json("data", source$data_set_id)$data_set_description
  stopifnot(length(about$url) == 1)
  d <- read_arff(download_to_temp(about$url, ".arff"))
  d <- d[, setdiff(names(d), c(about$ignore_attribute, about$row_id_attribute)), drop = FALSE]
  stopifnot(source$target_feature %in% names(d))
  cleaned <- clean_external(d[, setdiff(names(d), source$target_feature), drop = FALSE], as.numeric(d[[source$target_feature]]), 940000L + task_id)
  x <- unname(engine$pre_process_training_data(cleaned$X)$data)
  saveRDS(list(x = x, y = cleaned$y), file.path(to, paste0("ctr23_", gsub("[^A-Za-z0-9]", "_", about$name), ".rds")))
  cat(sprintf("%-40s %5d rows %4d columns, %d different responses\n", about$name, nrow(x), ncol(x), length(unique(cleaned$y))))
}
stopifnot(length(list.files(to, "[.]rds$")) == length(tasks), length(tasks) == 35)
