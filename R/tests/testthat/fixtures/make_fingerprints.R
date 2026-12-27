# Writes fixtures/fingerprints.rds, the results of the seeded fits of fingerprint_fits.R, from the repository root:
#   R_LIBS=<library> Rscript R/tests/testthat/fixtures/make_fingerprints.R
# Only together with a NEWS entry under "Changes in results" (see fingerprint_fits.R).
suppressMessages(library(bartMachine))
here = "R/tests/testthat/fixtures"
source(file.path(here, "fingerprint_fits.R"))
res = fingerprint_results()
res$version = as.character(packageVersion("bartMachine"))
saveRDS(res, file.path(here, "fingerprints.rds"), version = 2)
cat("wrote", length(res) - 1, "results of bartMachine", res$version, "to", file.path(here, "fingerprints.rds"), "\n")
