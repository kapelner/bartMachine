# The six data sets that bartMachine's benchmark_datasets had before 2.3.0, for the scripts that reproduce results
# with them; download_data.R downloads those that are not in this folder yet. They left the package because their terms conflict with its license or are not stated (NEWS.md, 2.3.0).
# folder: this folder. Returns a list of data frames, equal to those of the package.
benchmark_datasets_removed <- function(folder = "datasets") {
  source(file.path(folder, "download_data.R"), local = TRUE); ensure_datasets(folder = folder)
  read <- function(name) read.csv(file.path(folder, paste0("r_", name, ".csv")))
  boston <- read("boston")
  boston <- boston[, c("y", setdiff(names(boston), c("y", "TOWNNO", "TRACT", "LON", "LAT")))]
  names(boston) <- c("medv", tolower(names(boston)[-1]))
  boston[] <- lapply(boston, as.numeric)
  boston$chas <- factor(boston$chas)
  list(ankara = read("ankara"), baseball = read("baseballsalary"), boston = boston, compactiv = read("compactiv"), ozone = read("ozone"), pole = read("pole"))
}
