#!/usr/bin/env Rscript
# Makes the web version of the vignette, bartMachine/vignettes/bartMachine.Rmd, from the vignette itself
# (bartMachine/vignettes/bartMachine.Rnw). pkgdown shows it as the "Get started" article of the site.
#
#   Rscript scripts/vignette/build_web_vignette.R
#
# It also puts the PDF in bartMachine/pkgdown/assets, so that the site has both. Both outputs are generated: they are
# git-ignored, left out of the package build, and must not be edited. Needs pandoc and LaTeX, which supplies the numbers
# of the sections, equations, figures and tables so that the web page matches the PDF.

root <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])), "..", ".."))
vignette_dir <- file.path(root, "bartMachine", "vignettes")
filter <- file.path(root, "scripts", "vignette", "web_vignette.lua")
work <- tempfile("web_vignette")
dir.create(work)
file.copy(list.files(vignette_dir, "\\.(png|bib)$", full.names = TRUE), work)
tex <- readLines(file.path(vignette_dir, "bartMachine.Rnw"), encoding = "UTF-8")
setwd(work)

# The numbers that LaTeX gives to the labels.
writeLines(tex, "numbers.tex", useBytes = TRUE)
tools::texi2pdf("numbers.tex", clean = FALSE, quiet = TRUE)
assets <- file.path(root, "bartMachine", "pkgdown", "assets")
dir.create(assets, recursive = TRUE, showWarnings = FALSE)
stopifnot(file.copy("numbers.pdf", file.path(assets, "bartMachine.pdf"), overwrite = TRUE))
aux <- readLines("numbers.aux")
pattern <- "^\\\\newlabel\\{([^}@]+)\\}\\{\\{([^}]*)\\}.*$"
aux <- grep(pattern, aux, value = TRUE)
numbers <- setNames(sub(pattern, "\\2", aux), sub(pattern, "\\1", aux))
writeLines(paste(names(numbers), numbers, sep = "\t"), "numbers.tsv")

# Code: R input without the prompts, so that it can be copied, highlighted and linked to the help pages.
in_input <- cumsum(grepl("^\\\\begin\\{CodeInput\\}", tex)) > cumsum(grepl("^\\\\end\\{CodeInput\\}", tex))
tex[in_input] <- sub("^(R> |R>$|\\+ {0,1})", "", tex[in_input])
tex <- tex[!grepl("^\\\\(begin|end)\\{CodeChunk\\}|^\\\\DefineVerbatimEnvironment|^\\\\renewcommand\\{\\\\_\\}|^%", tex)]
tex <- sub("\\begin{CodeInput}", "\\begin{lstlisting}[language=R]", tex, fixed = TRUE)
tex <- sub("\\end{CodeInput}", "\\end{lstlisting}", tex, fixed = TRUE)
tex <- gsub("{CodeOutput}", "{verbatim}", tex, fixed = TRUE)

# References: pandoc does not number them, so put in the numbers. A web page has no page numbers.
tex <- paste(tex, collapse = "\n")
tex <- gsub(",\\s+page~\\\\pageref\\{[^}]+\\}", "", tex)
refs <- unique(regmatches(tex, gregexpr("\\\\ref\\{[^}]+\\}", tex))[[1]])
for (ref in refs) {
  label <- sub("^\\\\ref\\{(.*)\\}$", "\\1", ref)
  if (is.na(numbers[label])) stop("undefined reference: ", label)
  tex <- gsub(ref, sprintf("\\hyperref[%s]{%s}", label, numbers[label]), tex, fixed = TRUE)
}
writeLines(tex, "web.tex", useBytes = TRUE)

Sys.setenv(WEB_VIGNETTE_NUMBERS = file.path(work, "numbers.tsv"))
status <- system2("pandoc", c("web.tex", "--from=latex", "--to=html5", "--output=web.html", "--mathjax", "--section-divs",
  "--shift-heading-level-by=1", shQuote(paste0("--lua-filter=", filter)), "--citeproc",
  "--bibliography=v70i04.bib", "--metadata=link-citations:true",
  "--wrap=preserve", "--fail-if-warnings"))
if (status != 0) stop("pandoc failed")
html <- readLines("web.html", encoding = "UTF-8")

writeLines(c(
  "---",
  "title: \"bartMachine: Machine Learning with Bayesian Additive Regression Trees\"",
  "author: \"Adam Kapelner and Justin Bleich\"",
  "output: rmarkdown::html_document",
  "---",
  "",
  "<!-- Generated from bartMachine.Rnw by scripts/vignette/build_web_vignette.R. Do not edit. -->",
  "",
  "This article is also available as a [PDF](../bartMachine.pdf).",
  "",
  "````{=html}", html, "````"
), file.path(vignette_dir, "bartMachine.Rmd"), useBytes = TRUE)
message("wrote ", file.path(vignette_dir, "bartMachine.Rmd"))
