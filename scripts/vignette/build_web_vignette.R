#!/usr/bin/env Rscript
# Makes the web version of the vignette, R/vignettes/bartMachine.Rmd, from the vignette itself
# (R/vignettes/bartMachine.Rnw). pkgdown shows it as the "Get started" article of the site.
#
#   Rscript scripts/vignette/build_web_vignette.R
#
# It also puts the PDF in R/pkgdown/assets, so that the site has both; the Rmd and that PDF are git-ignored,
# left out of the package build, and must not be edited. And it writes the package's prebuilt vignettes,
# R/vignettes/bartMachine.pdf, bartMachine-html.html, burn-in.Rmd and burn-in.html (from bindings/vignette/burn-in.src.md, the page on the burn-in for all languages), and scripts/vignette/prebuilt.sha256: commit these
# after changing the vignette, its figures or this script (the vignette-freshness workflow checks it). Locally it
# also rebuilds the vignette article of the pkgdown site in R/docs (see the end of this file). Needs
# pandoc and LaTeX, which supplies the numbers of the sections, equations, figures and tables so that the web page
# matches the PDF, and jsonlite.

root <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])), "..", ".."))
vignette_dir <- file.path(root, "R", "vignettes")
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
assets <- file.path(root, "R", "pkgdown", "assets")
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
  "author: \"Adam Kapelner\"",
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
  shQuote("--metadata=author:Adam Kapelner"), "--include-before-body=before.html",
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

# The page on the burn-in for all languages, R/vignettes/burn-in.html, from burn-in.Rmd, which runs no code: burn_in_page.py makes it from
# bindings/vignette/burn-in.src.md and the example in every language's vignette; its figure is made by burn_in_figure.R. The package ships the HTML
# only; the site makes its page from the Rmd.
if (system2("python3", c(shQuote(file.path(root, "scripts", "vignette", "burn_in_page.py")), "assemble")) != 0) stop("burn_in_page.py failed")
status <- system2("pandoc", c(shQuote(file.path(vignette_dir, "burn-in.Rmd")), "--from=markdown", "--to=html5", "--output=burn-in.html", "--standalone", "--metadata=lang:en", "--wrap=preserve", "--fail-if-warnings"))
if (status != 0) stop("pandoc failed")
burn_in <- paste(readLines("burn-in.html", encoding = "UTF-8"), collapse = "\n")
for (png in unique(regmatches(burn_in, gregexpr("(?<=src=\")[^\"]+\\.png(?=\")", burn_in, perl = TRUE))[[1]])) {
  bytes <- readBin(file.path(vignette_dir, png), "raw", file.size(file.path(vignette_dir, png)))
  burn_in <- gsub(paste0("src=\"", png, "\""), paste0("src=\"data:image/png;base64,", jsonlite::base64_enc(bytes), "\""), burn_in, fixed = TRUE)
}
burn_in <- sub("<!DOCTYPE html>\n", "<!DOCTYPE html>\n<!-- Generated from bindings/vignette/burn-in.src.md by scripts/vignette/burn_in_page.py and build_web_vignette.R. Do not edit. -->\n", burn_in, fixed = TRUE)
writeLines(burn_in, file.path(vignette_dir, "burn-in.html"), useBytes = TRUE)
message("wrote ", file.path(vignette_dir, "burn-in.html"))

# The hashes of the sources and of the prebuilt vignettes, which the vignette-freshness workflow compares with the
# files. Commit bartMachine.pdf, bartMachine-html.html and this file together with the change to the vignette.
manifest <- system2(file.path(root, ".github", "scripts", "vignette-manifest.sh"), stdout = TRUE)
if (!is.null(attr(manifest, "status"))) stop("vignette-manifest.sh failed")
writeLines(manifest, file.path(root, "scripts", "vignette", "prebuilt.sha256"))
message("wrote ", file.path(root, "scripts", "vignette", "prebuilt.sha256"))

# The local pkgdown site (R/docs, git-ignored): rebuild its vignette article, copy the PDF and make the pages of the
# other languages' vignettes (scripts/vignette/build_language_pages.py), so that
# docs/articles/bartMachine.html never lags behind the vignette. Skipped on CI (CI=true), where the pkgdown workflow
# builds the whole site right after this script; set BARTMACHINE_SKIP_PKGDOWN=1 to skip it locally. Uses the installed
# bartMachine (R_LIBS) and compiles nothing.
if (Sys.getenv("CI") != "true" && Sys.getenv("BARTMACHINE_SKIP_PKGDOWN") != "1") {
  if (!requireNamespace("pkgdown", quietly = TRUE)) {
    message("pkgdown is not installed: R/docs/articles/bartMachine.html was NOT rebuilt")
  } else {
    pkg <- file.path(root, "R")
    docs <- file.path(pkg, "docs")
    if (!dir.exists(docs)) pkgdown::init_site(pkg)
    pkgdown::build_article("bartMachine", pkg = pkg, new_process = FALSE, quiet = TRUE)
    pkgdown::build_article("burn-in", pkg = pkg, new_process = FALSE, quiet = TRUE)
    # the "Source" link of the article: point it to the file that is in the repository (as the pkgdown workflow does)
    page <- file.path(docs, "articles", "bartMachine.html")
    html <- sub("HEAD/(R/)?vignettes/bartMachine\\.Rmd", "HEAD/R/vignettes/bartMachine.Rnw", readLines(page))
    writeLines(sub("<code>vignettes/bartMachine.Rmd", "<code>vignettes/bartMachine.Rnw", html, fixed = TRUE), page)
    # and that of the page on the burn-in, to its one source
    page_burn_in <- file.path(docs, "articles", "burn-in.html")
    html <- sub("HEAD/(R/)?vignettes/burn-in\\.Rmd", "HEAD/bindings/vignette/burn-in.src.md", readLines(page_burn_in))
    writeLines(sub("<code>vignettes/burn-in.Rmd", "<code>bindings/vignette/burn-in.src.md", html, fixed = TRUE), page_burn_in)
    file.copy(file.path(assets, "bartMachine.pdf"), file.path(docs, "bartMachine.pdf"), overwrite = TRUE)
    message("wrote ", page, " and ", file.path(docs, "bartMachine.pdf"))
    # and the vignettes of the other languages, which the site's "Other languages" menu links
    if (system2("python3", c(shQuote(file.path(root, "scripts", "vignette", "build_language_pages.py")), shQuote(docs))) != 0){
      stop("scripts/vignette/build_language_pages.py failed")
    }
  }
}
