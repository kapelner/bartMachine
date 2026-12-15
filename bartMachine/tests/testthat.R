# The suite is slow and needs a JVM with several GB of heap, so it only runs when NOT_CRAN is "true"
# (devtools::test(), GitHub Actions R-CMD-check). CRAN checks skip it.
if (identical(Sys.getenv("NOT_CRAN"), "true")) {
  # JVM options must be set before bartMachine (and so rJava) is loaded. BART_TEST_JAVA_XMX lets
  # memory-limited machines such as CI runners lower the heap.
  if (is.null(getOption("java.parameters"))) {
    options(java.parameters = c(
      paste0("-Xmx", Sys.getenv("BART_TEST_JAVA_XMX", "20g")),
      "--add-modules=jdk.incubator.vector",
      "-XX:+UseZGC",
      # extra JVM flags, e.g. the JaCoCo agent in test-coverage.yaml
      strsplit(Sys.getenv("BART_TEST_JAVA_OPTS"), " +")[[1]]
    ))
  }
  library(testthat)
  library(bartMachine)
  test_check("bartMachine")
}
