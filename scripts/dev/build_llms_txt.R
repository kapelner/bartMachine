# Rscript scripts/dev/build_llms_txt.R <package directory> <output directory>
# Writes llms.txt and llms-full.txt (https://llmstxt.org), the documentation that coding assistants fetch first, from the
# package's own Rd files and DESCRIPTION, so they cannot drift from the help pages. The pkgdown workflow runs it and puts the two
# files at the site root. llms.txt: what the package is, how to start, the functions most tasks need, links. llms-full.txt: every
# help page as plain text, the renamed-arguments table of NEWS.md and the export format.
args <- commandArgs(TRUE)
pkg <- normalizePath(args[1])
out <- args[2]
dir.create(out, showWarnings = FALSE, recursive = TRUE)

desc <- read.dcf(file.path(pkg, "DESCRIPTION"))[1, ]
site <- sub("/?$", "/", trimws(strsplit(desc[["URL"]], ",")[[1]][1]))
exports <- sub("^export\\((.*)\\)$", "\\1", grep("^export\\(", readLines(file.path(pkg, "NAMESPACE")), value = TRUE))
db <- tools::Rd_db(dir = pkg)
names(db) <- sub("\\.Rd$", "", basename(names(db)))
tag_text <- function(rd, tag) {
  part <- Filter(function(x) identical(attr(x, "Rd_tag"), tag), rd)
  if (!length(part)) return("")
  trimws(gsub("\\s+", " ", paste(unlist(part[[1]]), collapse = "")))
}
aliases <- lapply(db, function(rd) unlist(lapply(Filter(function(x) identical(attr(x, "Rd_tag"), "\\alias"), rd), unlist)))
topic_of <- function(fun) { hit <- names(Filter(function(a) fun %in% a, aliases)); if (length(hit)) hit[1] else NA }
title_of <- function(fun) { t <- topic_of(fun); if (is.na(t)) "" else tag_text(db[[t]], "\\title") }
ref_url <- function(fun) { t <- topic_of(fun); if (is.na(t)) site else paste0(site, "reference/", t, ".html") }

# The functions most tasks need, in the order a task meets them; any that the version at hand does not export are skipped.
core <- c("set_bart_machine_num_cores", "bartMachine", "bartMachineCV", "predict.bartMachine", "calc_credible_intervals",
          "calc_prediction_intervals", "bart_machine_convergence_diagnostics", "investigate_var_importance",
          "var_selection_by_permute", "cov_importance_test", "pd_plot", "k_fold_cv", "bart_machine_save", "bart_machine_load",
          "bart_machine_causal", "bart_machine_survival", "bart_machine_competing_risks", "bart_machine_hurdle", "bart_machine_count",
          "check_calibration", "bart_machine_progress")
core <- core[core %in% exports | core == "predict.bartMachine"]
others <- setdiff(sort(exports), core)

line <- function(f) sprintf("- [%s](%s): %s", f, ref_url(f), title_of(f))

# The other 13 languages, from the install table of bindings/LANGUAGES.md (next to the package in the repository), and the tools for agents.
languages_md <- file.path(pkg, "..", "bindings", "LANGUAGES.md")
repo <- "https://github.com/kapelner/bartMachine/blob/master/"
languages <- if (file.exists(languages_md)) {
  md <- readLines(languages_md)
  table_end <- which(md == "## What every package has")[1]
  install <- md[seq_len(table_end - 1)]
  install <- install[grepl("^\\| ", install)][-(1:2)]
  cells <- lapply(strsplit(install, " \\| "), function(x) trimws(gsub("^\\| |\\|$", "", x)))
  cells <- Filter(function(x) x[1] != "R", cells)
  c("## Other languages", "",
    "The same engine in 13 more languages: for the same data, options and seed they give R's numbers bit for bit, and all read and write the same model file (`bart_machine_save()` / `bart_machine_load()`).", "",
    vapply(cells, function(x) sprintf("- %s: `%s`, %s", x[1], gsub("`", "", x[2]), x[3]), ""), "",
    sprintf("- [What each language can do, and its names for R's functions and arguments](%sbindings/LANGUAGES.md)", repo), "",
    "## For agents", "",
    sprintf("- [Agent Skill with tested recipes for R and the 13 other languages](%sskills/bartmachine/SKILL.md)", repo),
    sprintf("- [MCP server](%smcp/README.md), started by `Rscript -e \"bartMachine::mcp_serve()\"`: fits, predictions with intervals, causal, survival, hurdle and count models, and checks of a model as tools, for assistants that don't write code", repo), "")
} else character()
llms <- c(
  sprintf("# bartMachine %s", desc[["Version"]]), "",
  sprintf("> %s", trimws(gsub("\\s+", " ", desc[["Description"]]))), "",
  "Notes for coding agents:", "",
  "- Install from CRAN with `install.packages(\"bartMachine\")`. From version 2.0.0 the engine is C++ (no Java); a compiler is needed only to install from source.",
  "- The package uses one thread unless told otherwise: call `set_bart_machine_num_cores(n)` once per session. With `seed`, results are identical for any number of threads, compiler and platform.",
  "- Pass `seed` to `bartMachine()` for reproducible fits; use `num_chains` > 1 to check convergence with `bart_machine_convergence_diagnostics()`.",
  "- For classification the response must be a factor. With two levels `predict()` returns the probability of the first level, with more a matrix with a column per class, and with `type = \"class\"` the classes.",
  "- Missing predictor values: `use_missing_data = TRUE`, and `missing_indicators = TRUE` when missingness may carry information.",
  "- Argument names changed in 2.1.0 (e.g. `num_samples`, `conf_level`, `num_permutations`); old names still work with a warning until 4.0.0. See the table in llms-full.txt.",
  "- Arguments after `...` must be given by full name.", "",
  "## Functions most tasks need", "", vapply(core, line, ""), "",
  "## Other functions", "", vapply(others, line, ""), "",
  languages,
  "## More", "",
  sprintf("- [Full text of every help page](%sllms-full.txt)", site),
  sprintf("- [Vignette](%sarticles/bartMachine.html)", site),
  sprintf("- [Source](%s)", trimws(strsplit(desc[["URL"]], ",")[[1]][3])))
writeLines(llms, file.path(out, "llms.txt"))

rd_text <- function(topic) {
  tc <- textConnection("txt", "w", local = TRUE)
  tools::Rd2txt(db[[topic]], out = tc, options = list(underline_titles = FALSE, width = 100))
  close(tc)
  txt
}
topics <- unique(na.omit(vapply(c(core, others), topic_of, "")))
topics <- c(topics, setdiff(names(db), topics))
news <- readLines(file.path(pkg, "NEWS.md"))
renamed <- {
  start <- grep("^## Renamed arguments", news)[1]
  if (is.na(start)) character() else {
    end <- c(grep("^#", news), length(news) + 1); end <- end[end > start][1] - 1
    news[start:end]
  }
}
export_format <- file.path(pkg, "inst", "export_format.md")
full <- c(llms, "", renamed, "", if (file.exists(languages_md)) c(readLines(languages_md), ""), "# Help pages", "",
          unlist(lapply(topics, function(t) c(paste0("## ", t), "", "```", rd_text(t), "```", ""))),
          if (file.exists(export_format)) c("# The export format", "", readLines(export_format)))
writeLines(full, file.path(out, "llms-full.txt"))
cat("wrote", file.path(out, "llms.txt"), "(", length(llms), "lines ) and llms-full.txt (", length(full), "lines )\n")
