# The data sets of the crash corpus (crash_corpus.R): small, and as awkward as data get. Each is a function of nothing, called with the seed of the
# case set, that returns list(X =, y =): a data frame of predictors, never changed for the model's convenience, and a numeric response without
# missing values. The models derive their own responses from y (models.R).

# A response that depends on the predictors, whatever their types: the ranks of up to three columns, plus noise
signal_of <- function(X) {
  n <- nrow(X)
  score <- function(column) {
    if (is.list(column) || length(dim(column)) == 2) return(NULL)
    r <- rank(if (is.factor(column)) as.integer(column) else column, na.last = "keep") / n
    r[is.na(r)] <- 0.5
    r
  }
  scores <- Filter(Negate(is.null), lapply(utils::head(as.list(X), 3), score))
  Reduce(`+`, scores, numeric(n)) + stats::rnorm(n, 0, 0.2)
}

plain_X <- function(n = 60) data.frame(x1 = stats::runif(n), x2 = stats::rnorm(n), x3 = stats::rexp(n), g = factor(sample(c("a", "b", "c"), n, TRUE)))
with_X <- function(X, y = signal_of(X)) list(X = X, y = y)
plus <- function(...) with_X(cbind(plain_X(), ...))

GENERATED <- list(
  plain = function() with_X(plain_X()),
  # columns
  one_column = function() with_X(plain_X()["x1"]),
  constant_column = function() plus(zero = 0, seven = rep(7, 60)),
  only_constant_columns = function() with_X(data.frame(a = rep(1, 40), b = 0), stats::rnorm(40)),
  duplicated_columns = function() { X <- plain_X(); with_X(cbind(X, x1b = X$x1, x1c = -X$x1, gb = X$g)) },
  almost_constant_column = function() plus(almost = c(1, rep(0, 59)), jitter = 1 + c(1, rep(0, 59)) * .Machine$double.eps),
  binary_columns = function() with_X(as.data.frame(matrix(sample(0:1, 600, TRUE), 60))),
  wide = function() with_X(as.data.frame(matrix(stats::rnorm(25 * 200), 25))),
  integers_at_the_limit = function() plus(i = sample(c(-.Machine$integer.max, .Machine$integer.max, 0L), 60, TRUE)),
  types = function() plus(l = sample(c(TRUE, FALSE), 60, TRUE), ch = sample(c("u", "v"), 60, TRUE), d = as.Date("2020-01-01") + sample(900, 60),
    t = as.POSIXct("2020-01-01", tz = "UTC") + stats::runif(60, 0, 1e7), dt = as.difftime(stats::runif(60), units = "hours")),
  matrix_column = function() { X <- plain_X(); X$m <- matrix(stats::rnorm(120), 60); with_X(X) },
  list_column = function() { X <- plain_X(); X$l <- as.list(seq_len(60)); with_X(X) },
  # factors
  many_levels = function() { X <- plain_X(400); X$h <- factor(sample(paste0("L", 1:300), 400, TRUE)); with_X(X) },
  a_level_per_row = function() plus(id = factor(paste0("id", 1:60))),
  one_level = function() plus(one = factor(rep("only", 60))),
  unused_levels = function() { X <- plain_X(); X$g <- factor(X$g, levels = c("z", "a", "y", "b", "c", "x")); with_X(X) },
  odd_levels = function() plus(o = factor(sample(c("", " ", "NA", "a b", "a_b", "\u00e9\u4e2d", "x\"y'", "1"), 60, TRUE))),
  missing_as_level = function() plus(o = addNA(factor(sample(c("u", "v", NA), 60, TRUE)))),
  ordered_factor = function() plus(o = factor(sample(c("lo", "mid", "hi"), 60, TRUE), levels = c("lo", "mid", "hi"), ordered = TRUE)),
  # names
  odd_names = function() { X <- plain_X(); X$b <- 1:60 / 60; names(X) <- c("a b", "if", "\u00b5;\"", "x[1]", "1"); with_X(X) },
  names_of_the_package = function() { X <- plain_X(); X$b <- stats::runif(60); names(X) <- c("y", "treatment", "propensity", "time", "(Intercept)"); with_X(X) },
  name_like_a_dummy = function() plus(g_a = stats::runif(60), M_x1 = stats::runif(60)),
  duplicated_names = function() { X <- plain_X(); names(X) <- c("x", "x", "z", "g"); with_X(X) },
  # missing values
  missing_everywhere = function() { X <- plain_X(); for (j in 1:4) X[sample(60, 20), j] <- NA; with_X(X) },
  column_all_missing = function() plus(m = NA_real_, l = NA),
  column_mostly_missing = function() plus(m = c(1, 2, rep(NA, 58)), nan = c(NaN, stats::runif(59))),
  row_all_missing = function() { X <- plain_X(); y <- signal_of(X); X[c(3, 9), ] <- NA; with_X(X, y) },
  no_complete_row = function() { X <- plain_X(); y <- signal_of(X); X[cbind(1:60, rep(1:4, 15))] <- NA; with_X(X, y) },
  # numbers
  huge_predictor = function() plus(h = stats::rnorm(60) * 1e300, h2 = sample(c(-1, 1), 60, TRUE) * .Machine$double.xmax),
  tiny_predictor = function() plus(t = stats::rnorm(60) * 1e-300, d = stats::runif(60) * 4.9e-322),
  infinite_predictor = function() plus(i = c(Inf, -Inf, stats::rnorm(58))),
  mixed_scales = function() plus(big = stats::runif(60, 0, 1e15), small = stats::runif(60, 0, 1e-15), offset = 1e15 + 1:60),
  # the response
  huge_response = function() { X <- plain_X(); with_X(X, signal_of(X) * 1e300) },
  tiny_response = function() { X <- plain_X(); with_X(X, signal_of(X) * 1e-300) },
  offset_response = function() { X <- plain_X(); with_X(X, 1e12 + signal_of(X)) },
  outlier_response = function() { X <- plain_X(); with_X(X, replace(signal_of(X), 5, 1e8)) },
  almost_constant_response = function() with_X(plain_X(), c(1, rep(0, 59))),
  tied_response = function() { X <- plain_X(); with_X(X, round(signal_of(X))) },
  exact_response = function() { X <- plain_X(); with_X(X, 2 * X$x1 - X$x2) },
  # rows
  two_rows = function() with_X(plain_X(2)[1:2], c(0, 1)),
  three_rows = function() with_X(plain_X(3), c(0, 1, 5)),
  five_rows = function() with_X(plain_X(5)),
  same_rows = function() { X <- plain_X(4)[rep(1:4, 15), ]; with_X(X) },
  row_names = function() { X <- plain_X(); rownames(X) <- paste("row", 60:1); with_X(X) }
)

# ---- more shapes, names, types and numbers ----

column_of <- function(kind, n) switch(kind,
  uniform = stats::runif(n), normal = stats::rnorm(n), skewed = exp(2 * stats::rnorm(n)), heavy = stats::rt(n, 1), count = stats::rpois(n, 2), binary = sample(0:1, n, TRUE),
  constant = rep(3, n), almost_constant = replace(rep(0, n), sample(n, 1), 1), index = seq_len(n), reversed = rev(seq_len(n)) / n, periodic = sin(seq_len(n)),
  ties = round(stats::rnorm(n)), large = stats::rnorm(n) * 1e12, small = stats::rnorm(n) * 1e-12, close = 1 + sample(8, n, TRUE) * .Machine$double.eps,
  logical = sample(c(TRUE, FALSE), n, TRUE), text = sample(c("p", "q", "r"), n, TRUE), factor2 = factor(sample(c("no", "yes"), n, TRUE)),
  factor5 = factor(sample(letters[1:5], n, TRUE), levels = letters[1:5]), factor_many = factor(sample(paste0("k", seq_len(max(2, n %/% 3))), n, TRUE)),
  ordered = factor(sample(c("s", "m", "l"), n, TRUE), levels = c("s", "m", "l"), ordered = TRUE), rare_level = factor(replace(rep("usual", n), 1, "once")),
  infinite = replace(stats::rnorm(n), sample(n, 1), Inf))
COLUMN_KINDS <- c("uniform", "normal", "skewed", "heavy", "count", "binary", "constant", "almost_constant", "index", "reversed", "periodic", "ties", "large", "small", "close", "logical",
  "text", "factor2", "factor5", "factor_many", "ordered", "rare_level", "infinite")

# A data set of any shape: rows, columns of any kinds, missing values, duplicated rows and the response are all drawn, so that every seed has other ones
random_data <- function() {
  n <- sample(c(3, 4, 6, 10, 25, 60, 150, 400), 1)
  p <- sample(c(1, 2, 3, 6, 15, 40), 1)
  X <- as.data.frame(lapply(sample(COLUMN_KINDS, p, TRUE), column_of, n = n), col.names = paste0("v", seq_len(p)), stringsAsFactors = FALSE)
  if (stats::runif(1) < 0.3) X <- X[sample(n, n, TRUE), , drop = FALSE]
  y <- signal_of(X)
  if (stats::runif(1) < 0.4) {
    share <- sample(c(0.02, 0.3, 0.9), 1)
    for (j in which(stats::runif(p) < 0.5)) X[stats::runif(n) < share, j] <- NA
  }
  y <- switch(sample(6, 1), y, exp(3 * y), round(2 * y), y * 1e6 - 1e7, stats::rnorm(n), replace(y, sample(n, 1), 50))
  if (length(unique(y)) < 2) y[1] <- y[1] + 1
  with_X(X, y)
}

GENERATED <- c(GENERATED, list(
  one_row = function() with_X(plain_X(1), 1),
  three_rows_hundred_columns = function() with_X(as.data.frame(matrix(stats::rnorm(300), 3))),
  thousand_columns = function() with_X(as.data.frame(matrix(stats::rnorm(20 * 1000), 20))),
  many_rows = function() with_X(plain_X(5000)),
  square = function() with_X(as.data.frame(matrix(stats::rnorm(900), 30))),
  one_column_fewer_than_rows = function() with_X(as.data.frame(matrix(stats::rnorm(870), 30))), # a linear regression leaves no residuals
  # almost as many columns as rows: the regression behind the prior of sigma^2 has few degrees of freedom, or one
  few_degrees_of_freedom = function() with_X(as.data.frame(matrix(stats::rnorm(30 * 26), 30))),
  one_degree_of_freedom = function() with_X(as.data.frame(matrix(stats::rnorm(30 * 28), 30))),
  # correlated covariates: 0.99 between any two, all but equal, one the sum of others, and more of them than rows with only 3 dimensions
  correlated = function() { z <- stats::rnorm(60); with_X(as.data.frame(z + 0.1 * matrix(stats::rnorm(60 * 8), 60))) },
  nearly_equal_columns = function() { X <- plain_X(); with_X(cbind(X, near = X$x1 + 1e-9 * stats::rnorm(60), nearer = X$x1 * (1 + 4 * .Machine$double.eps * sample(0:1, 60, TRUE)))) },
  sum_of_columns = function() { X <- plain_X(); with_X(cbind(X, total = X$x1 + X$x2 + X$x3, share = X$x1 / 3 - X$x2)) },
  correlated_wide = function() { z <- stats::rnorm(25); with_X(as.data.frame(z + 0.1 * matrix(stats::rnorm(25 * 100), 25))) },
  wide_of_low_rank = function() with_X(as.data.frame(matrix(stats::rnorm(75), 25) %*% matrix(stats::rnorm(300), 3))),
  correlated_with_missing = function() { z <- stats::rnorm(60); X <- as.data.frame(z + 0.1 * matrix(stats::rnorm(60 * 8), 60)); X[matrix(stats::runif(480) < 0.2, 60)] <- NA; with_X(X) },
  nested_factors = function() { city <- sample(12, 60, TRUE); plus(city = factor(city), state = factor((city - 1) %/% 3), country = factor(city > 6)) },
  only_factors = function() with_X(as.data.frame(lapply(stats::setNames(2:25, paste0("f", 2:25)), function(k) factor(sample(seq_len(k), 80, TRUE), levels = seq_len(k))))),
  one_factor = function() with_X(plain_X()["g"]),
  one_binary_column = function() with_X(data.frame(b = rep(0:1, 30))),
  every_kind = function() with_X(as.data.frame(lapply(stats::setNames(nm = COLUMN_KINDS), column_of, n = 90), stringsAsFactors = FALSE)),
  duplicated_rows_many = function() { X <- plain_X(8)[sample(8, 200, TRUE), ]; rownames(X) <- NULL; with_X(X) },
  # names
  long_names = function() { X <- plain_X(); names(X) <- paste0(strrep(c("a", "b", "c", "d"), 3000), 1:4); with_X(X) },
  names_with_breaks = function() { X <- plain_X(); names(X) <- c("a\nb", "tab\there", "\U0001F600", "back\\slash%s"); with_X(X) },
  empty_name = function() { X <- plain_X(); names(X)[1] <- ""; with_X(X) },
  missing_name = function() { X <- plain_X(); names(X)[2] <- NA; with_X(X) },
  names_by_case = function() { X <- plain_X(); names(X) <- c("v", "V", "X", "x"); with_X(X) },
  names_like_features = function() plus(M_x2 = replace(stats::runif(60), 1:9, NA), x_time = stats::runif(60), g_order_1 = stats::runif(60), M_g_a = stats::runif(60)),
  # levels
  levels_by_case = function() plus(o = factor(sample(c("a", "A", "b", "B"), 60, TRUE))),
  numeric_levels = function() plus(o = factor(sample(c("10", "9", "1e3", "0x1F", "-1"), 60, TRUE))),
  long_levels = function() plus(o = factor(sample(paste0(strrep("z", 5000), 1:3), 60, TRUE))),
  levels_with_breaks = function() plus(o = factor(sample(c("a\nb", "a\tb", "%d %s", "\U0001F600"), 60, TRUE))),
  factor_all_missing = function() plus(o = factor(rep(NA, 60), levels = c("u", "v"))),
  factor_one_observed = function() plus(o = factor(c("u", rep(NA, 59)))),
  # types
  complex_column = function() plus(z = complex(real = stats::runif(60), imaginary = 1)),
  raw_column = function() plus(r = as.raw(sample(0:9, 60, TRUE))),
  nested_data_frame = function() { X <- plain_X(); X$d <- data.frame(u = stats::runif(60), v = stats::runif(60)); with_X(X) },
  factor_in_data_frame = function() { X <- plain_X(); X$d <- data.frame(u = stats::runif(60), f = factor(rep(c("s", "t"), 30))); with_X(X) },
  one_column_matrix = function() { X <- plain_X(); X$s <- scale(X$x1); with_X(X) },
  time_series_column = function() { X <- plain_X(); X$s <- stats::ts(stats::runif(60), start = 2000, frequency = 12); with_X(X) },
  as_is_column = function() plus(i = I(stats::runif(60))),
  classed_numbers = function() plus(k = structure(stats::runif(60), class = "my_number", units = "kg")),
  named_column = function() { X <- plain_X(); X$m <- stats::setNames(stats::runif(60), paste0("r", 1:60)); with_X(X) },
  time_as_list = function() { X <- plain_X(); X$t <- as.POSIXlt(as.POSIXct("2020-01-01", tz = "UTC") + 1:60); with_X(X) },
  classed_data_frame = function() { X <- plain_X(); class(X) <- c("my_tbl", "data.frame"); with_X(X) },
  # numbers
  negative_zero = function() plus(z = rep(c(0, -0, 1), 20)),
  adjacent_numbers = function() plus(a = 1 + (1:60) * .Machine$double.eps, b = 2^53 + 2 * (1:60)),
  powers = function() plus(p = 10^seq(-300, 300, length.out = 60), q = -10^seq(300, -300, length.out = 60)),
  all_infinite = function() plus(i = rep(c(Inf, -Inf), 30)),
  infinite_and_missing = function() plus(i = rep(c(Inf, NA, -Inf, 1, NaN, 2), 10)),
  # missing values
  checkerboard = function() { X <- as.data.frame(matrix(stats::rnorm(600), 60)); X[(row(X) + col(X)) %% 2 == 0] <- NA; with_X(X) },
  missing_is_the_signal = function() { X <- plain_X(); m <- rep(c(TRUE, FALSE), 30); X$x1[m] <- NA; with_X(X, m + stats::rnorm(60, 0, 0.1)) },
  one_value_per_column = function() { X <- as.data.frame(matrix(NA_real_, 40, 6)); for (j in 1:6) X[j, j] <- j; with_X(X, stats::rnorm(40)) },
  # the response
  integer_response = function() with_X(plain_X(), sample(-5:5, 60, TRUE)),
  negative_response = function() { X <- plain_X(); with_X(X, -exp(4 * signal_of(X))) },
  mostly_zero_response = function() with_X(plain_X(200), replace(numeric(200), 1:10, stats::rexp(10))),
  two_valued_response = function() with_X(plain_X(), rep(c(-1e-8, 1e8), 30)),
  close_response = function() with_X(plain_X(), 1 + sample(10, 60, TRUE) * .Machine$double.eps),
  largest_response = function() { X <- plain_X(); with_X(X, signal_of(X) * 1e140) },
  smallest_response = function() { X <- plain_X(); with_X(X, signal_of(X) * 4.9e-322) },
  sorted_response = function() { X <- plain_X(); o <- signal_of(X); with_X(X[order(o), ], sort(o)) },
  named_response = function() { X <- plain_X(); with_X(X, stats::setNames(signal_of(X), paste0("n", 1:60))) },
  matrix_response = function() { X <- plain_X(); with_X(X, matrix(signal_of(X))) }
), stats::setNames(rep(list(random_data), 30), sprintf("random_%02d", 1:30)))

# Real data that come with R and its recommended packages: package, data set, response. Capped at REAL_MAX_N rows
REAL_MAX_N <- 1000L
REAL <- list(
  c("datasets", "airquality", "Ozone"), c("datasets", "attenu", "accel"), c("datasets", "esoph", "ncases"), c("datasets", "infert", "age"),
  c("datasets", "ChickWeight", "weight"), c("datasets", "CO2", "uptake"), c("datasets", "longley", "Employed"), c("datasets", "npk", "yield"),
  c("datasets", "sleep", "extra"), c("datasets", "mtcars", "mpg"), c("MASS", "Cars93", "Price"), c("MASS", "survey", "Pulse"),
  c("MASS", "Pima.tr2", "bmi"), c("MASS", "hills", "time"), c("MASS", "painters", "Colour"), c("survival", "lung", "time"), c("survival", "pbc", "bili"),
  c("survival", "retinopathy", "futime"), c("rpart", "car90", "Price"), c("rpart", "cu.summary", "Mileage"), c("rpart", "stagec", "pgtime"),
  c("cluster", "plantTraits", "height"), c("nlme", "Orthodont", "distance"), c("boot", "melanoma", "thickness"),
  c("datasets", "iris", "Sepal.Length"), c("datasets", "swiss", "Fertility"), c("datasets", "quakes", "mag"), c("datasets", "warpbreaks", "breaks"), c("datasets", "ToothGrowth", "len"),
  c("datasets", "stackloss", "stack.loss"), c("datasets", "Puromycin", "rate"), c("datasets", "Loblolly", "height"), c("MASS", "Boston", "medv"), c("MASS", "crabs", "CW"),
  c("MASS", "birthwt", "bwt"), c("MASS", "mammals", "brain"), c("MASS", "cats", "Hwt"), c("MASS", "biopsy", "V1"), c("survival", "veteran", "time"), c("survival", "heart", "stop"),
  c("survival", "mgus2", "hgb"), c("rpart", "kyphosis", "Age"), c("rpart", "solder.balance", "skips"), c("cluster", "flower", "V7"), c("cluster", "votes.repub", "X1976"), c("nlme", "Milk", "protein"),
  c("lattice", "barley", "yield"), c("boot", "channing", "time"))
names(REAL) <- vapply(REAL, function(d) paste0(d[1], "::", d[2]), "")

read_real <- function(d) {
  env <- new.env()
  data <- tryCatch(getExportedValue(d[1], d[2]), error = function(e) {
    utils::data(list = d[2], package = d[1], envir = env)
    get(d[2], envir = env)
  })
  data <- as.data.frame(data)
  data <- data[!is.na(data[[d[3]]]), , drop = FALSE]
  if (nrow(data) > REAL_MAX_N) data <- data[sort(sample.int(nrow(data), REAL_MAX_N)), , drop = FALSE]
  list(X = data[setdiff(names(data), d[3])], y = as.numeric(data[[d[3]]]))
}

# Large data, which have jobs of their own (--datasets large): a case takes minutes, and its limit must be longer. A fifth of the columns in blocks of 20 that are
# correlated at about 0.9, as genes are
blocks_of <- function(n, p) {
  X <- matrix(stats::rnorm(n * p), n)
  for (b in seq_len(p %/% 100)) { j <- (b - 1) * 20 + 1:20; X[, j] <- 0.95 * X[, j[1]] + 0.3 * X[, j] }
  as.data.frame(X)
}
few_matter <- function(X) X[[1]] + X[[2]] * X[[ncol(X)]] + (X[[3]] > 0) + stats::rnorm(nrow(X), 0, 0.5)
LARGE <- list(
  thousand_by_ten_thousand = function() { X <- blocks_of(1000, 10000); with_X(X, few_matter(X)) },
  hundred_by_ten_thousand = function() { X <- blocks_of(100, 10000); with_X(X, few_matter(X)) },
  ten_thousand_missing = function() { X <- blocks_of(300, 10000); y <- few_matter(X); for (j in seq(1, 10000, 3)) X[sample(300, 60), j] <- NA; with_X(X, y) },
  thousand_by_nine_hundred = function() { X <- blocks_of(1000, 900); with_X(X, few_matter(X)) },
  fifty_thousand_rows = function() { X <- cbind(plain_X(50000), blocks_of(50000, 20)); with_X(X) },
  two_thousand_levels = function() { X <- plain_X(10000); X$h <- factor(sample(paste0("L", 1:2000), 10000, TRUE)); with_X(X) },
  real_flchain = function() { d <- getExportedValue("survival", "flchain"); with_X(d[setdiff(names(d), "futime")], as.numeric(d$futime)) } # 7,874 rows
)

# Real data of OpenML (openml.R), downloaded: only with --datasets cc18 or genes
OPENML <- lapply(c(CC18, GENES), function(id) { force(id); function() read_openml(id) })

DATASETS <- c(GENERATED, lapply(REAL, function(d) function() read_real(d)), LARGE, OPENML)
