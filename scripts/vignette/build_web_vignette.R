#!/usr/bin/env Rscript
# Makes the web version of the vignette, bartMachine/vignettes/bartMachine.Rmd, from the vignette itself
# (bartMachine/vignettes/bartMachine.Rnw). pkgdown shows it as the "Get started" article of the site.
#
#   Rscript scripts/vignette/build_web_vignette.R
#
# It also puts the PDF in bartMachine/pkgdown/assets, so that the site has both; the Rmd and that PDF are git-ignored,
# left out of the package build, and must not be edited. And it writes the package's two prebuilt vignettes,
# bartMachine/vignettes/bartMachine.pdf and bartMachine-html.html, and scripts/vignette/prebuilt.sha256: commit these
# three after changing the vignette, its figures or this script (the vignette-freshness workflow checks it). Needs
# pandoc and LaTeX, which supplies the numbers of the sections, equations, figures and tables so that the web page
# matches the PDF, and jsonlite.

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
# R CMD check warns when gs and qpdf could shrink a PDF in inst/doc much: shrink it here (needs Ghostscript and qpdf)
sizes <- tools::compactPDF("numbers.pdf", gs_quality = "ebook")
if (nrow(sizes)) print(sizes)
assets <- file.path(root, "bartMachine", "pkgdown", "assets")
dir.create(assets, recursive = TRUE, showWarnings = FALSE)
stopifnot(file.copy("numbers.pdf", file.path(assets, "bartMachine.pdf"), overwrite = TRUE))
# ... and in the package, as its prebuilt PDF vignette (see the end of this script)
stopifnot(file.copy("numbers.pdf", file.path(vignette_dir, "bartMachine.pdf"), overwrite = TRUE))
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

# pandoc puts parentheses around \citealp too. The marks around it let without_parentheses() take them off in the HTML.
tex <- gsub("(\\\\citealp(\\[[^]]*\\])*\\{[^}]+\\})", "CITEALPBEGIN\\1CITEALPEND", tex, perl = TRUE)
without_parentheses <- function(html) {
  html <- paste(html, collapse = "\n")
  html <- gsub("(?s)CITEALPBEGIN(<span[^>]*>)\\((.*?)\\)(</span>)CITEALPEND", "\\1\\2\\3", html, perl = TRUE)
  html <- gsub("CITEALPBEGINCITEALPEND", "", html, fixed = TRUE) # alt texts of figures, where pandoc leaves citations out
  if (grepl("CITEALP", html)) stop("a \\citealp was not converted")
  html
}
writeLines(tex, "web.tex", useBytes = TRUE)

Sys.setenv(WEB_VIGNETTE_NUMBERS = file.path(work, "numbers.tsv"))
status <- system2("pandoc", c("web.tex", "--from=latex", "--to=html5", "--output=web.html", "--mathjax", "--section-divs",
  "--shift-heading-level-by=1", shQuote(paste0("--lua-filter=", filter)), "--citeproc",
  "--bibliography=v70i04.bib", "--metadata=link-citations:true",
  "--wrap=preserve", "--fail-if-warnings"))
if (status != 0) stop("pandoc failed")
html <- without_parentheses(readLines("web.html", encoding = "UTF-8"))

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

# The same page as a second vignette of the package, bartMachine-html.html. The package ships both vignettes prebuilt
# (engine R.rsp::asis, see bartMachine.pdf.asis and bartMachine-html.html.asis), without the Rnw and its figures, which
# would make the tarball about 1 MB larger. The HTML must work as a single file, so the figures are embedded; the
# equations are shown by MathJax, loaded from its CDN as on the site.
writeLines("<p>This vignette is also available as a <a href=\"bartMachine.pdf\">PDF</a>.</p>", "before.html")
status <- system2("pandoc", c("web.tex", "--from=latex", "--to=html5", "--output=standalone.html",
  "--mathjax=https://cdn.jsdelivr.net/npm/mathjax@3/es5/tex-chtml-full.js",
  "--section-divs", "--shift-heading-level-by=1", shQuote(paste0("--lua-filter=", filter)), "--citeproc",
  "--bibliography=v70i04.bib", "--metadata=link-citations:true", "--standalone", "--toc",
  shQuote("--metadata=title:bartMachine: Machine Learning with Bayesian Additive Regression Trees"),
  shQuote("--metadata=author:Adam Kapelner and Justin Bleich"), "--include-before-body=before.html",
  "--wrap=preserve", "--fail-if-warnings"))
if (status != 0) stop("pandoc failed")
standalone <- without_parentheses(readLines("standalone.html", encoding = "UTF-8"))
# The figures as data URIs (pandoc's --embed-resources would also try to embed MathJax).
for (png in unique(regmatches(standalone, gregexpr("(?<=src=\")[^\"]+\\.png(?=\")", standalone, perl = TRUE))[[1]])) {
  uri <- paste0("data:image/png;base64,", jsonlite::base64_enc(readBin(png, "raw", file.size(png))))
  standalone <- gsub(paste0("src=\"", png, "\""), paste0("src=\"", uri, "\""), standalone, fixed = TRUE)
}
stopifnot(!grepl("src=\"[^\"]+\\.png\"", standalone))
# The note goes after the doctype: a comment before it puts browsers in quirks mode.
standalone <- sub("<!DOCTYPE html>\n", paste0("<!DOCTYPE html>\n<!-- Generated from bartMachine.Rnw by ",
  "scripts/vignette/build_web_vignette.R. Do not edit. -->\n"), standalone, fixed = TRUE)
writeLines(standalone, file.path(vignette_dir, "bartMachine-html.html"), useBytes = TRUE)
message("wrote ", file.path(vignette_dir, "bartMachine-html.html"))

# The hashes of the sources and of both prebuilt vignettes, which the vignette-freshness workflow compares with the
# files. Commit bartMachine.pdf, bartMachine-html.html and this file together with the change to the vignette.
manifest <- system2(file.path(root, ".github", "scripts", "vignette-manifest.sh"), stdout = TRUE)
if (!is.null(attr(manifest, "status"))) stop("vignette-manifest.sh failed")
writeLines(manifest, file.path(root, "scripts", "vignette", "prebuilt.sha256"))
message("wrote ", file.path(root, "scripts", "vignette", "prebuilt.sha256"))
