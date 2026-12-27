# Copies the reference models of the other kinds (bindings/reference/wrappers and bindings/reference/multiclass), which every language's tests
# reproduce, into fixtures/reference_kinds for test-reference-kinds.R: the model files, data and settings as they are, the expected numbers
# (*_predictions.txt) gzipped. Run it from the root of the repository after the reference models are regenerated:
#   Rscript bartMachine/tests/testthat/fixtures/make_reference_kinds.R
for (group in c("wrappers", "multiclass")){
  from = file.path("bindings", "reference", group)
  to = file.path("bartMachine", "tests", "testthat", "fixtures", "reference_kinds", group)
  unlink(to, recursive = TRUE)
  dir.create(to, recursive = TRUE)
  for (file in list.files(from)){
    if (grepl("_predictions\\.txt$", file)){
      out = gzfile(file.path(to, paste0(file, ".gz")), "wb", compression = 9)
      writeLines(readLines(file.path(from, file)), out)
      close(out)
    } else {
      file.copy(file.path(from, file), file.path(to, file))
    }
  }
}
# the .rds copies the tests read instead of the decimal text (make_exact_copies.R explains why)
source(file.path("bartMachine", "tests", "testthat", "fixtures", "make_exact_copies.R"))
