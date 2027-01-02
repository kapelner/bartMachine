# Why var_selection_by_permute() can leave out a predictor that matters: a few strong predictors take most of the splits, the proportions sum to 1, and so the others
# fall below their own proportions under permuted responses. 600 simulated house prices, 8 predictors, one a factor with 5 levels. Two minutes on 6 threads.
#   R_LIBS=<library> scripts/dev/compute_slot.sh Rscript --vanilla calibration/inference/var_selection_strong_predictors.R
#
# 2.4.0 (2018e320), 15 data sets, share in which the Local rule selects the column:
#   with the effects of area and distance:    area 1, distance 0.80, all others 0 (neighborhood too, also as one number, and with the dummies' proportions added up)
#   without them:                             age 1, neighborhood 0.87 (1 with the dummies' proportions added up), all others 0
options(bartMachine.verbose = FALSE)
suppressPackageStartupMessages(library(bartMachine)); invisible(capture.output(set_bart_machine_num_cores(6)))
select <- function(X, y, seed){
  set.seed(seed)
  fit <- bartMachine(X, y, seed = seed, num_burn_in = 100, num_samples = 200)
  s <- var_selection_by_permute(fit, plot = FALSE)
  P <- s$permute_mat; if (ncol(P) != length(s$var_true_props_avg)) P <- t(P)
  nm <- names(s$var_true_props_avg); colnames(P) <- if (is.null(colnames(P))) colnames(fit$X) else colnames(P); P <- P[, nm]
  k <- 5
  g <- ifelse(startsWith(nm, "neighborhood"), "neighborhood", nm)
  true_g <- tapply(s$var_true_props_avg, g, sum); null_g <- t(rowsum(t(P), g))[, names(true_g)]
  list(local = s$important_vars_local_names, gmax = s$important_vars_global_max_names, gse = s$important_vars_global_se_names,
       tab = data.frame(true = s$var_true_props_avg, null_mean = colMeans(P), cut = apply(P, 2, function(v) sort(v, decreasing = TRUE)[k])),
       groups = names(true_g)[true_g > apply(null_g, 2, function(v) sort(v, decreasing = TRUE)[k])],
       gtab = data.frame(true = c(true_g), null_mean = colMeans(null_g)))
}
houses <- function(n){
  area <- pmin(pmax(round(rgamma(n, 9, scale = 13)), 35), 320)
  data.frame(area_sqm = area, bedrooms = pmin(pmax(round(area / 38 + rnorm(n, 0, .7)), 1), 7), age_years = round(runif(n, 0, 110)),
    lot_sqm = round(area * runif(n, 1, 6)), distance = round(pmin(pmax(rgamma(n, 2.5, scale = 3.2), .3), 30), 1), energy_rating = sample(7, n, TRUE),
    neighborhood = factor(sample(c("Eastgate","Harbor","Hillside","Mills","Old Town"), n, TRUE, c(.25,.15,.2,.25,.15))), days_listed = round(rgamma(n, 2, scale = 25)))
}
strong <- function(x) 1.9 * x$area_sqm * exp(-x$distance / 12) + 0.9 * x$area_sqm
rest <- function(x) 8 * x$bedrooms + 0.022 * (x$age_years - 60)^2 + 70 * (1 - exp(-x$lot_sqm / 350)) + 5 * x$energy_rating +
  c(Eastgate = 0, Harbor = 75, Hillside = 45, Mills = -25, `Old Town` = 30)[as.character(x$neighborhood)]
R <- 15
for (kind in c("with the strong predictors' effect", "without it", "with it, neighborhood as one number")){
  hit <- NULL; grp <- NULL
  for (r in 1:R){
    set.seed(100 + r); x <- houses(600); e <- rnorm(600) * (8 + 0.22 * x$area_sqm)
    y <- rest(x) + e + if (kind == "without it") 0 else strong(x)
    z <- x; if (grepl("one number", kind)) z$neighborhood <- unname(c(Eastgate = 0, Harbor = 75, Hillside = 45, Mills = -25, `Old Town` = 30)[as.character(x$neighborhood)])
    s <- select(z, y, r)
    cols <- function(v) unique(sub("^(neighborhood)_.*", "\\1", v))
    hit <- rbind(hit, names(z) %in% cols(s$local)); grp <- rbind(grp, names(z) %in% s$groups)
  }
  cat("==", kind, ": share of", R, "data sets in which the local rule selects the column (any level), and by whole factors\n")
  print(round(rbind(local = setNames(colMeans(hit), names(z)), whole_factor = colMeans(grp)), 2))
}
