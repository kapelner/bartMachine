#!/usr/bin/env Rscript
# Downloads the 47 real data sets of this study, none of which was used in calibration/hetero_noise_collapse: from PMLB and Rdatasets, an .rds each with a numeric matrix of
# predictors (factors as dummies) and the response. Chosen before any fit, by the share of the most frequent response alone: "ties" at least 10%, "none" less.
# The predictors that contain the response, or are made from it, are left out (drop). Usage, from the root: fetch.R <data directory>
to <- commandArgs(trailingOnly = TRUE)[1]; dir.create(to, showWarnings = FALSE, recursive = TRUE)
options(timeout = 300); engine <- loadNamespace("bartMachine")
for (e in as.list(parse("calibration/run_study.R"))) if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
  as.character(e[[2]]) %in% c("EXTERNAL_MAX_N", "with_retries", "download_to_temp", "clean_external", "PMLB_DATA")) eval(e, globalenv())
RDATASETS <- "https://raw.githubusercontent.com/vincentarelbundock/Rdatasets/master/csv"
pmlb <- c("1027_ESL", "1028_SWD", "1029_LEV", "1030_ERA", "201_pol", "294_satellite_image", "519_vinnie", "556_analcatdata_apnea2", "574_house_16H",  # ties
  "503_wind", "505_tecator", "522_pm10", "529_pollen", "547_no2", "560_bodyfat", "666_rmftsa_ladata", "690_visualizing_galaxy", "695_chatfield_4", "712_chscase_geyser1", "nikuradse_1", "auto_insurance_price")
rd <- list(
  c("AER/Affairs", "affairs", ""), c("AER/CreditCard", "expenditure", "card share"), c("AER/NMES1988", "visits", "nvisits ovisits novisits"), c("AER/PhDPublications", "articles", ""),
  c("AER/PSID1976", "hours", "participation wage repwage tax fincome"), c("AER/RecreationDemand", "trips", ""), c("Ecdat/Doctor", "doctor", ""), c("Ecdat/Tobacco", "stobacco", "salcohol"),
  c("sampleSelection/RandHIE", "meddol", "tookphys zper outpdol drugdol suppdol mentdol inpdol totadm inpmis mentvis mdvis notmdvis lnmeddol binexp time num linc lnum xghindx"),
  c("wooldridge/apple", "ecolbs", "id reglbs"), c("wooldridge/bwght", "cigs", "bwght lbwght bwghtlbs packs lfaminc"), c("wooldridge/charity", "gift", "respond"),
  c("wooldridge/crime1", "narr86", "nfarr86 nparr86 pcnvsq pt86sq inc86sq"), c("wooldridge/fertil2", "children", "ceb agesq urb_educ educ0"),
  c("wooldridge/fringe", "pension", "peratio annbens hrbens beratio vserat annhrssq lannhrs tenuresq expersq lannearn"), c("wooldridge/jtrain2", "re78", "unem78 lre78 lre74 lre75 agesq"),
  c("wooldridge/k401k", "prate", "totpart ltotemp"), c("MatchIt/lalonde", "re78", ""), c("wooldridge/smoke", "cigs", "lincome agesq lcigpric"),  # ties
  c("AER/CASchools", "read", "district school county math"), c("AER/CPS1985", "wage", ""), c("AER/HousePrices", "price", ""), c("AER/TeachingRatings", "eval", "prof"),
  c("wooldridge/hprice3", "price", "lprice agesq linst ldist larea lland linstsq"), c("wooldridge/wage2", "wage", "lwage"), c("wooldridge/gpa2", "colgpa", "hsizesq"))
save_one <- function(name, X, y) {
  keep <- !is.na(y); d <- clean_external(X[keep, , drop = FALSE], as.numeric(y[keep]), 950000L + sum(utf8ToInt(name)))
  x <- unname(engine$pre_process_training_data(d$X)$data); top <- max(table(d$y)) / length(d$y)
  saveRDS(list(x = x, y = d$y, ties = top >= 0.1), file.path(to, paste0(name, ".rds")))
  cat(sprintf("%-28s %5d rows %4d columns, %5d different responses, the most frequent %4.1f%% (%g)\n", name, nrow(x), ncol(x), length(unique(d$y)), 100 * top, as.numeric(names(which.max(table(d$y))))))
}
for (i in pmlb) { d <- utils::read.delim(gzfile(download_to_temp(sprintf("%s/%s/%s.tsv.gz", PMLB_DATA, i, i), ".tsv.gz"))); save_one(paste0("pmlb_", i), d[setdiff(names(d), "target")], d$target) }
for (i in rd) {
  d <- read.csv(download_to_temp(sprintf("%s/%s.csv", RDATASETS, i[1]), ".csv"), stringsAsFactors = TRUE); drop <- c("rownames", i[2], strsplit(i[3], " ")[[1]]); stopifnot(drop %in% names(d))
  save_one(paste0("rd_", basename(i[1])), d[setdiff(names(d), drop)], d[[i[2]]])
}
stopifnot(length(list.files(to, "[.]rds$")) == length(pmlb) + length(rd), length(pmlb) + length(rd) == 47)
