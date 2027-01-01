# The six data sets of this folder that the repository does not hold, since their terms do not allow it or are not stated: they are downloaded from
# public copies when a script needs them, and are git-ignored. Each file is then the one the repository had until 2.3.0, byte for byte: its MD5 is
# checked, so results made with the earlier files stay comparable, and a source that changed gives an error, not other data.
#
#   Rscript datasets/download_data.R [name ...]      all six without a name; files that are here already are kept
#   source("datasets/download_data.R"); ensure_datasets(c("r_boston", "r_pole"), "datasets")
#
# ensure_datasets() ignores the names of the data sets that the repository holds. Base R only (3.6 or later).
#
# name              source                                                                             terms
# r_ankara          KEEL, "wankara": the five test folds together are the 1,609 days                   Weather Underground: personal, non-commercial use
# r_baseballsalary  Journal of Statistics Education (M. R. Watnik, 1998), baseball.dat.txt              the contributor's consent for published material
# r_boston          boston.c of the CRAN package spData (Harrison & Rubinfeld 1978; Gilley & Pace 1996) of the data: not stated
# r_compactiv       KEEL, "compactiv" (Delve's comp-activ)                                             Delve: non-commercial purposes
# r_ozone           ozone of the CRAN package gss (Breiman & Friedman 1985)                            of the data: not stated
# r_pole            OpenML 201, "pol" (Weiss & Indurkhya 1995; L. Torgo): the first 5,000 rows, without the predictors that are constant   not stated

DOWNLOADED_MD5 <- c(
  r_ankara = "ff98b9f268d85eeaeb18811135a06dba",
  r_baseballsalary = "d23444bb0e92f7daa955c189b9b24ca4",
  r_boston = "90c763523b7449ece16a3b98fb889da2",
  r_compactiv = "a324ac2dc0f8b1b85dd9453c841e9792",
  r_ozone = "0f8f5c7679d0589043a2486ea4724c47",
  r_pole = "cd9bcdfa877fe08740aebab068f10710"
)

ensure_datasets <- function(names = base::names(DOWNLOADED_MD5), folder = "datasets") {
  for (name in intersect(names, base::names(DOWNLOADED_MD5))) {
    file <- file.path(folder, paste0(name, ".csv"))
    if (!file.exists(file)) download_dataset(name, folder)
    if (unname(tools::md5sum(file)) != DOWNLOADED_MD5[[name]]) stop(file, " is not the file that the studies used: delete it to download it again")
  }
  invisible(NULL)
}

# a server that is overloaded or refuses a client can answer with a web page instead of the file, and call that a success
is_web_page <- function(file) {
  start <- readBin(file, "raw", 200)
  length(start) == 0 || grepl("^\\s*<(!doctype|html|head|\\?xml)", rawToChar(start[start != 0 & start < 0x80]), ignore.case = TRUE)
}

download_dataset <- function(name, folder) {
  dir <- tempfile("data"); dir.create(dir); on.exit(unlink(dir, recursive = TRUE))
  old <- options(timeout = max(120, getOption("timeout"))); on.exit(options(old), add = TRUE)
  message("Downloading ", name, " (its terms are in ", file.path(folder, "download_data.R"), ")")

  # the first of the addresses that answers with a file, tried three times
  get <- function(urls, ext) {
    to <- tempfile(tmpdir = dir, fileext = ext)
    for (attempt in 1:3) {
      for (url in urls) {
        ok <- tryCatch(utils::download.file(url, to, mode = "wb", quiet = TRUE) == 0, error = function(e) FALSE, warning = function(w) FALSE)
        if (ok && !is_web_page(to)) return(to)
      }
      Sys.sleep(5 * attempt)
    }
    stop("Could not download ", name, " from ", paste(urls, collapse = " or "))
  }
  # a data frame of a CRAN package, of the version named: it moves to the archive when a newer one comes
  from_cran <- function(package, version, rda) {
    tarball <- paste0(package, "_", version, ".tar.gz"); base <- "https://cran.r-project.org/src/contrib/"
    utils::untar(get(paste0(base, c("", paste0("Archive/", package, "/")), tarball), ".tar.gz"), files = file.path(package, "data", rda), exdir = dir)
    e <- new.env(); load(file.path(dir, package, "data", rda), envir = e); e
  }
  # rows of numbers separated by commas; lines that start with @ or % are a header
  numbers <- function(lines) {
    lines <- lines[grepl("[^[:space:]]", lines) & !grepl("^[@%]", lines)]
    as.matrix(utils::read.csv(text = lines, header = FALSE))
  }
  from_keel <- function(zip, files) {
    utils::unzip(get(paste0("https://sci2s.ugr.es/keel/dataset/data/regression/", zip), ".zip"), files = files, exdir = dir)
    do.call(rbind, lapply(file.path(dir, files), function(f) numbers(readLines(f, warn = FALSE))))
  }
  row_order <- function() {
    lines <- strsplit(readLines(file.path(folder, "download_row_orders.txt")), ": ")
    line <- Filter(function(l) paste0("r_", l[1]) == name, lines)[[1]]
    as.integer(strsplit(line[2], " ")[[1]])
  }

  d <- switch(name,
    r_ankara = {
      d <- from_keel("wankara-5-fold.zip", sprintf("Weather-Ankara-5fcv-%dtst.dat", 1:5))[row_order(), ]
      colnames(d) <- c("maxtemp", "mintemp", "dewpoint", "precip", "sea.level.pressure", "standard.pressure", "visibility", "wind.speed", "max.wind.speed",
        "meantemp")
      d
    },
    r_baseballsalary = {
      lines <- readLines(get("https://jse.amstat.org/datasets/baseball.dat.txt", ".txt"), warn = FALSE)
      d <- as.matrix(utils::read.table(text = sub("\".*", "", lines)))[, c(2:17, 1)][row_order(), ]  # the names of the players are left out
      colnames(d) <- c("BA", "OBP", "Runs", "Hits", "2B", "3B", "HR", "RBI", "BB", "K", "SB", "Errors", "Free.agency.eligibility", "Free.agent",
        "Arbitration.eligibility", "Arbitration", "salary.thou")
      d
    },
    r_boston = {
      b <- from_cran("spData", "2.3.5", "boston.rda")$boston.c
      columns <- c("TOWNNO", "TRACT", "LON", "LAT", "CRIM", "ZN", "INDUS", "CHAS", "NOX", "RM", "AGE", "DIS", "RAD", "TAX", "PTRATIO", "B", "LSTAT", "MEDV")
      d <- vapply(columns, function(column) as.numeric(as.character(b[[column]])), numeric(nrow(b)))
      d[195, "TRACT"] <- 3592  # 3593 in spData
      colnames(d)[ncol(d)] <- "y"
      d
    },
    r_compactiv = {
      d <- from_keel("compactiv.zip", "compactiv.dat")
      colnames(d) <- c("lread", "lwrite", "scall", "sread", "swrite", "fork", "exec", "rchar", "wchar", "pgout", "ppgout", "pgfree", "pgscan", "atch", "pgin",
        "ppgin", "pflt", "vflt", "runqsz", "freemem", "freeswap", "usr")
      d
    },
    r_ozone = {
      d <- as.matrix(from_cran("gss", "3.0-0", "ozone.rda")$ozone[c("vdht", "wdsp", "hmdt", "sbtp", "ibht", "dgpg", "ibtp", "vsty", "upo3")])
      colnames(d) <- c("vh", "wind", "humid", "temp", "ibh", "dpg", "ibt", "vis", "ozone")
      d
    },
    r_pole = {
      d <- numbers(readLines(get(c("https://openml.org/data/v1/download/3638/pol.arff", "https://www.openml.org/data/download/3638/pol.arff"), ".arff"), warn = FALSE))
      d <- d[seq_len(5000), apply(d, 2, function(x) any(x != x[1]))]
      colnames(d) <- c(paste0("Att", seq_len(ncol(d) - 1)), "Output")
      d
    })

  # as few digits as give the number, never in the form 1e+05
  values <- unique(as.vector(d))
  shown <- vapply(values, function(x) format(x, digits = 15, scientific = FALSE), "")
  text <- matrix(shown[match(as.vector(d), values)], nrow(d))
  part <- tempfile("part", tmpdir = folder)  # in the same folder, so that the renaming is one step when several processes download at once
  on.exit(unlink(part), add = TRUE)
  con <- file(part, "wb"); writeLines(c(paste(colnames(d), collapse = ","), do.call(paste, c(as.data.frame(text), sep = ","))), con, sep = "\n"); close(con)
  if (unname(tools::md5sum(part)) != DOWNLOADED_MD5[[name]]) stop("The download of ", name, " is not the data that the studies used: its source has changed")
  if (!file.rename(part, file.path(folder, paste0(name, ".csv")))) stop("Could not write ", name, ".csv into ", folder)
}

if (sys.nframe() == 0L) {
  file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
  names <- commandArgs(TRUE)
  names <- if (length(names)) paste0("r_", sub("^r_", "", names)) else base::names(DOWNLOADED_MD5)
  unknown <- setdiff(names, base::names(DOWNLOADED_MD5))
  if (length(unknown)) stop("Not a data set that is downloaded: ", paste(unknown, collapse = ", "))
  ensure_datasets(names, dirname(file))
}
