# The 35 regression data sets of OpenML-CTR23 as run_study.R reads them, one .rds each. Usage: fetch.R <data dir> <repository root>
args <- commandArgs(trailingOnly = TRUE)
source(file.path(args[2], "calibration", "stationary_prior", "common.R")); load_study_definitions(args[2]); options(timeout = 300)
dir.create(args[1], recursive = TRUE, showWarnings = FALSE)
for (id in sort(as.integer(openml("study", CTR23_STUDY)$study$tasks$task_id))) saveRDS(with_retries(read_ctr23(id)), file.path(args[1], paste0("ctr23_", id, ".rds")))
n <- length(list.files(args[1], "[.]rds$")); cat(n, "data sets\n"); stopifnot(n == 35)
