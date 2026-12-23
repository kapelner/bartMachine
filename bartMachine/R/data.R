#' Data concerning automobile prices.
#'
#' @description
#' The \code{automobile} data frame has 201 rows and 25 columns and
#'   concerns automobiles in the 1985 Auto Imports Database. The response
#'   variable, \code{log_price}, is the natural logarithm of the price of the automobile. There
#'   are 7 categorical predictors and 17 continuous / integer predictors which
#'   are features of the automobiles. 41 automobiles have missing data in one
#'   or more of the feature entries. The section Source lists what differs from the original.
#'
#' @docType data
#' @name automobile
#' @usage data(automobile)
#' @source
#' J. Schlimmer (1985). Automobile [Dataset]. UCI Machine Learning Repository.
#' \url{https://archive.ics.uci.edu/dataset/10/automobile}, \doi{10.24432/C5B01C}. The donor compiled it from the 1985 Ward's
#' Automotive Yearbook and two publications on insurance.
#'
#' Terms: the page of the data set says (read on 2026-12-23) \dQuote{This dataset is licensed under a Creative Commons Attribution 4.0
#' International (CC BY 4.0) license}, \url{https://creativecommons.org/licenses/by/4.0/}. That license, not the package's, applies to this
#' copy. It comes without warranties, as the license says.
#'
#' Changes made to the original: the 4 automobiles without a price were dropped, and so was the predictor \code{make}; the price was
#' replaced by its natural logarithm, \code{log_price}; the numbers of doors and of cylinders, words in the original, were made numbers; the two missing
#' numbers of doors were set to 4; and the columns were renamed.
#'
#' @keywords
#' datasets
NULL

#' benchmark_datasets
#'
#' @description
#' Three of the nine data sets on which the out-of-sample performance of bartMachine was compared with that of other software in Appendix B of
#'   Kapelner and Bleich (2016). \code{data(benchmark_datasets)} loads three data frames. The response is the last column.
#'
#' \describe{
#'   \item{\code{triazine}}{186 rows, 59 columns: the activity of triazines as inhibitors of dihydrofolate reductase.}
#'   \item{\code{wine.red}, \code{wine.white}}{1599 and 4898 rows, 12 columns: the quality of Portuguese wines and their chemistry.}
#' }
#'
#' @details
#' Before version 2.3.0 there were six more: \code{ankara}, \code{baseball}, \code{boston}, \code{compactiv}, \code{ozone} and \code{pole}. They were
#' removed because their terms conflict with the package's license or are not stated. The packages \pkg{MASS} (\code{Boston}) and \pkg{mlbench} have the data on Boston.
#'
#' @docType data
#' @name benchmark_datasets
#' @usage data(benchmark_datasets)
#' @source
#' The data sets come from other people, and the package's license does not cover them. The origins were found by comparing each data set with the
#' public copies, value by value, and the terms were read on 2026-12-23.
#'
#' \describe{
#'   \item{\code{triazine}}{R. King. Qualitative Structure Activity Relationships [Dataset]. UCI Machine Learning Repository,
#'     \url{https://archive.ics.uci.edu/dataset/85/qualitative+structure+activity+relationships}, \doi{10.24432/C5TP54}. The papers that its terms refer to:
#'     R. D. King, J. D. Hirst and M. J. E. Sternberg (1995). Comparison of artificial intelligence methods for modeling pharmaceutical QSARs. Applied Artificial Intelligence
#'     9(2), 213-233, \doi{10.1080/08839519508945474};
#'     J. D. Hirst, R. D. King and M. J. E. Sternberg (1994). Quantitative structure-activity relationships by neural networks and inductive logic programming. II. The inhibition of
#'     dihydrofolate reductase by triazines. Journal of Computer-Aided Molecular Design 8(4), 421-432, \doi{10.1007/BF00125376}.
#'     Terms: \dQuote{This dataset is licensed under a Creative Commons Attribution 4.0 International (CC BY 4.0) license},
#'     \url{https://creativecommons.org/licenses/by/4.0/}; its README adds \dQuote{All datasets can be freely distributed as long as appropriate references are given to the
#'     papers mentioned}. It comes without warranties, as the license says.
#'     Changes: two constant predictors of the fifth position were dropped, the columns named, the activity moved to the end, and the training and test parts joined.}
#'   \item{\code{wine.red}, \code{wine.white}}{P. Cortez, A. Cerdeira, F. Almeida, T. Matos and J. Reis (2009). Wine Quality [Dataset]. UCI Machine Learning Repository,
#'     \url{https://archive.ics.uci.edu/dataset/186/wine+quality}, \doi{10.24432/C56S3T}. Described in Modeling wine preferences by data mining from physicochemical properties,
#'     Decision Support Systems 47(4), 547-553, \doi{10.1016/j.dss.2009.05.016}.
#'     Terms: \dQuote{This dataset is licensed under a Creative Commons Attribution 4.0 International (CC BY 4.0) license},
#'     \url{https://creativecommons.org/licenses/by/4.0/}. It comes without warranties, as the license says.
#'     Changes: none but the format, the spelling of the column names and the rounding of \code{alcohol} in 40 rows.}
#' }
#'
#' @references
#' A. Kapelner and J. Bleich (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. Journal of Statistical Software 70(4), 1-40,
#' \doi{10.18637/jss.v070.i04}.
#'
#' @keywords
#' datasets
#'
#' @aliases triazine wine.red wine.white
NULL
