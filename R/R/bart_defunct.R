#' Functions that were removed from bartMachine
#'
#' @description
#' These functions only stop with a message that says what to use instead.
#'
#' \code{bartMachineArr()} built several models of the same data, and \code{predict_bartMachineArr()} averaged their predictions. Both were removed in 2.4.0.
#' One model with several chains (the argument \code{num_chains} of \code{\link{bartMachine}}) averages over them, and also gives intervals and convergence diagnostics:
#' \code{predict(bartMachine(X, y, num_chains = 10), new_data)} instead of \code{predict_bartMachineArr(bartMachineArr(bartMachine(X, y), R = 10), new_data)}.
#' @param ... Anything: it is not looked at.
#'
#' @return
#' None: they always stop.
#'
#' @seealso
#' \code{\link{bartMachine}}, \code{\link{predict.bartMachine}}
#'
#' @author
#' Adam Kapelner
#'
#' @name bartMachine-defunct
#' @rdname bartMachine-defunct
#' @export
bartMachineArr = function(...){
	stop("bartMachineArr() ", ARRAYS_REMOVED, call. = FALSE)
}

#' @rdname bartMachine-defunct
#' @export
predict_bartMachineArr = function(...){
	stop("predict_bartMachineArr() ", ARRAYS_REMOVED, " predict() of that model gives the average.", call. = FALSE)
}

ARRAYS_REMOVED = paste("was removed in 2.4.0: use num_chains in bartMachine() instead, for example num_chains = 10. One model with several chains averages over them,",
	"and also gives intervals and convergence diagnostics.")

##private: predict() of an array that an earlier version saved (those made before 1.4.5 have the misspelled class)
#' @export
predict.bartMachineArr = function(object, ...) predict_bartMachineArr()
#' @export
predict.bartMarchineArr = function(object, ...) predict_bartMachineArr()
