# Writes an .rds copy, next to it, of every numeric text fixture that the tests compare bit for bit: the data and expected numbers of
# the reference models (reference_kinds/*/data.csv, reference_kinds/wrappers/event_times.csv, reference_kinds/*/*_predictions.txt.gz,
# engine_v1/*/data.csv and predictions.csv). The tests read the copy (helper-exact-fixtures.R) instead of parsing the decimal text.
#
# Why: R parses decimal numbers with its own R_strtod, which accumulates in long double. Where long double is wider than double (x86)
# the result is the correctly rounded double, the one every other language's strtod gives; where it is not (Apple's ARM processors,
# where long double is double), R can be one unit in the last place off. The reference models were made from the correctly rounded
# values, so on macOS R's fits of the parsed data differed in the last bits (R-CMD-check of 2.3.0, 2026-12-21), while every other
# language's tests passed there. The .rds holds the doubles themselves.
#
# Run from the root of the repository, on a platform whose long double is wider than double (it stops otherwise), after the fixtures
# are copied again (make_reference_kinds.R runs it at its end):
#   Rscript bartMachine/tests/testthat/fixtures/make_exact_copies.R
if (.Machine$sizeof.longdouble <= 8){
  stop("long double is no wider than double here, so R's parse of decimal text may not be correctly rounded: run this on x86")
}
fixtures = file.path("bartMachine", "tests", "testthat", "fixtures")
read_csv_fixture = function(file){
  header = names(utils::read.csv(file, nrows = 1))
  if ("g" %in% header) utils::read.csv(file, stringsAsFactors = FALSE, colClasses = c(g = "character")) else utils::read.csv(file, stringsAsFactors = FALSE)
}
read_numbers_fixture = function(file){  # <name>_predictions.txt.gz: a line per quantity, its name then its numbers
  connection = gzfile(file)
  on.exit(close(connection))
  l = strsplit(readLines(connection), " ")
  setNames(lapply(l, function(v) as.numeric(v[-1])), vapply(l, `[`, "", 1))
}
csvs = c(Sys.glob(file.path(fixtures, "reference_kinds", "*", "data.csv")), Sys.glob(file.path(fixtures, "reference_kinds", "*", "event_times.csv")),
  Sys.glob(file.path(fixtures, "engine_v1", "*", "data.csv")), Sys.glob(file.path(fixtures, "engine_v1", "*", "predictions.csv")))
for (file in csvs){
  saveRDS(read_csv_fixture(file), sub("\\.csv$", ".rds", file), version = 3)
}
numbers = Sys.glob(file.path(fixtures, "reference_kinds", "*", "*_predictions.txt.gz"))
for (file in numbers){
  saveRDS(read_numbers_fixture(file), sub("\\.txt\\.gz$", ".rds", file), version = 3)
}
cat("wrote", length(csvs) + length(numbers), "exact copies\n")
