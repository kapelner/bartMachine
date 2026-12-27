# The suite takes some minutes, so it only runs when NOT_CRAN is "true" (devtools::test(), GitHub Actions R-CMD-check);
# CRAN runs the short test-cran-smoke.R.
library(testthat)
library(bartMachine)
if (identical(Sys.getenv("NOT_CRAN"), "true")) {
  test_check("bartMachine")
} else {
  test_check("bartMachine", filter = "cran-smoke")
}
