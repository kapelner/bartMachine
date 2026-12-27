# Rscript scripts/dev/check_skill_recipes.R [recipes.md]: runs every ```r block of the skill's recipes in order, in one session,
# and fails on the first error or warning. Run against a 2.x install: R_LIBS=<library> (scripts/dev/run skill-recipes does it).
file <- commandArgs(TRUE)[1]
if (is.na(file)) file <- "skills/bartmachine/references/recipes.md"
lines <- readLines(file)
starts <- which(lines == "```r"); ends <- which(lines == "```")
env <- new.env()
options(warn = 2)
pdf(NULL)
for (i in seq_along(starts)) {
  end <- min(ends[ends > starts[i]])
  code <- lines[(starts[i] + 1):(end - 1)]
  heading <- tail(grep("^## ", lines[seq_len(starts[i])], value = TRUE), 1)
  cat("== ", heading, "\n", sep = "")
  ok <- tryCatch({ eval(parse(text = code), envir = env); TRUE },
                 error = function(e) { cat("FAILED: ", conditionMessage(e), "\n", sep = ""); FALSE })
  if (!ok) { cat("RESULT skill-recipes fail", heading, "\n"); quit(status = 1) }
}
cat("RESULT skill-recipes ok", length(starts), "blocks\n")
