
#' Dummify Design Matrix
#'
#' @description
#' Create a data frame with factors converted to dummies.
#'
#' @details
#' The column names of the dummy variables are given by the ``FactorName_LevelName'' and are augmented to the end of the design matrix. See the example below.
#' @param data Data frame to be dummified.
#'
#' @return
#' Returns a data frame with factors converted to dummy indicator variables.
#'
#' @author
#' Adam Kapelner and Justin Bleich
#'
#' @note
#' BART handles dummification internally. This function is provided as a utility function.
#'
#' @examples
#' \dontrun{
#' #generate data
#' set.seed(11)
#' x1 = rnorm(20)
#' x2 = as.factor(ifelse(x1 > 0, "A", "B"))
#' x3 = runif(20)
#' X = data.frame(x1,x2,x3)
#' #dummify data
#' X_dummified = dummify_data(X)
#' print(X_dummified)
#' }
#' @export
dummify_data = function(data){
  assert_data_frame(data)

	as.data.frame(pre_process_training_data(data)$data)
}

##private function that handles all pre-processing (dummification, missing data, etc.)
pre_process_training_data = function(data, use_missing_data_dummies_as_covars = FALSE, factor_orders = 0L){
	data_to_model_matrix(data, use_missing_data_dummies_as_covars, factor_orders = factor_orders)
}

##private: the numeric matrix of a data frame, built in C++: the numeric columns, then the dummies of the factors (and character
##columns), then those of the missing values if asked for. With features (the columns the trees split on) it has these columns;
##ignored then names the columns of the data that are not among them. data_column is the number (0-based) of the column of the data
##behind each column of the matrix.
data_to_model_matrix = function(data, missing_dummies, features = NULL, factor_orders = 0L){
	if (any(vapply(data, function(column) length(dim(column)) == 2, NA))){ #a matrix as a column of the data frame
		data = do.call(data.frame, c(as.list(data), list(check.names = FALSE)))
	}
	columns = lapply(seq_along(data), function(j){
		column = data[[j]]
		if (is.character(column)){
			column = as.factor(column)
		}
		list(name = names(data)[j], values = unclass(column), levels = if (is.factor(column)) levels(column) else NULL)
	})
	m = bart_model_matrix_cpp(columns, nrow(data), missing_dummies, features, as.integer(factor_orders))
	dimnames(m$data) = list(if (.row_names_info(data) > 0) row.names(data) else NULL, m$names)
	m
}


pre_process_new_data = function(new_data, bart_machine){
	new_data = as.data.frame(new_data)
	#only models imported from 1.x can have been built with missing values replaced by the column's mean or modal level
	for (column in intersect(names(bart_machine$x_j_bar), names(new_data))){
		missing = is.na(new_data[[column]])
		if (any(missing)){
			new_data[missing, column] = bart_machine$x_j_bar[[column]]
		}
	}
	#a predictor that was a factor in the training data is one here, whatever its type, with every level of the training data
	#(then those not seen in training, whose dummies are ignored with a warning below): a missing value is then missing in the
	#dummy of every level, as in training. Until 2.3.0 the levels were only those of the new rows, so a missing value was
	#missing in some dummies and 0 in the others, and a row's prediction depended on which other rows came with it.
	for (predictor in intersect(names(which(vapply(bart_machine$X, is.factor, NA))), names(new_data))){
		training_levels = levels(bart_machine$X[[predictor]])
		values = as.character(new_data[[predictor]])
		new_data[[predictor]] = factor(values, levels = c(training_levels, setdiff(unique(values[!is.na(values)]), training_levels)))
	}
	features = if (bart_machine$use_missing_data) bart_machine$training_data_features_with_missing_features else bart_machine$training_data_features
	m = data_to_model_matrix(new_data, bart_machine$use_missing_data_dummies_as_covars, features)
	if (length(m$ignored) > 0){
		warning("The following features were found in records for prediction which were not found in the original training data:\n    ", paste(m$ignored, collapse = ", "), "\n  These features will be ignored during prediction.")
	}
	m$data
}
