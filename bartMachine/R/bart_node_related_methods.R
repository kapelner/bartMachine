#' Gets node predictions indices of the training data for new data.
#'
#' @description
#' This returns a binary tensor for all gibbs samples after burn-in for all trees and for all training observations.
#' @param bart_machine An object of class ``bartMachine''.
#' @param new_data Data that you wish to investigate the training sample weights. If \code{NULL}, the original training data is used.
#'
#' @return
#' Returns a binary tensor indicating whether the prediction node contained a training datum or not. For each observation in new data, the size of this tensor is number of gibbs sample after burn-in
#' times the number of trees times the number of training data observations. This the size of the full tensor is the number of observations in the new data times the three dimensional object just explained.
#'
#' @examples
#' \dontrun{
#' set.seed(11)
#' n = 50
#' X = data.frame(x1 = rnorm(n), x2 = runif(n))
#' y = X$x1 + rnorm(n)
#' bart_machine = bartMachine(X, y)
#' idx = node_prediction_training_data_indices(bart_machine)
#' }
#' @export
node_prediction_training_data_indices = function(bart_machine, new_data = NULL){
  assert_class(bart_machine, "bartMachine")
	check_model(bart_machine)
  assert_data_frame(new_data, null.ok = TRUE)

	need_training_data(bart_machine, "node_prediction_training_data_indices()")
	x_train = training_predictors(bart_machine)
	x_star = if (is.null(new_data)) x_train else prepare_prediction_data(bart_machine, new_data)
	bart_same_leaf_cpp(bart_machine$fit$forest, x_train, x_star)
}

#' Gets Training Sample Projection / Weights
#'
#' @description
#' Returns the matrix H where yhat is approximately equal to H y where yhat is the predicted values for \code{new_data}. If \code{new_data} is unspecified, yhat will be the in-sample fits.
#' If BART was the same as OLS, H would be an orthogonal projection matrix. Here it is a projection matrix, but clearly non-orthogonal. Unfortunately, I cannot get
#' this function to work correctly because of three possible reasons (1) BART does not work by averaging tree predictions: it is a sum of trees model where each tree sees the residuals
#' via backfitting (2) the prediction in each node is a bayesian posterior draw which is close to ybar of the observations contained in the node if noise is gauged to be small and
#' (3) there are transformations of the original y variable. I believe I got close and I think I'm off by a constant multiple which is a function of the number of trees. I can
#' use regression to estimate the constant multiple and correct for it. Turn \code{regression_kludge} to \code{TRUE} for this. Note that the weights do not add up to one here.
#' The intuition is because due to the backfitting there is multiple counting. But I'm not entirely sure.
#' @param bart_machine An object of class ``bartMachine''.
#' @param new_data Data that you wish to investigate the training sample projection / weights. If \code{NULL}, the original training data is used.
#' @param regression_kludge See explanation in the description. Default is \code{FALSE}.
#'
#' @return
#' Returns a matrix of proportions with number of rows equal to the number of rows of \code{new_data} and number of columns equal to the number of rows of the original training data, n.
#'
#' @examples
#' \dontrun{
#' pacman::p_load(bartMachine, tidyverse)
#' 
#' seed = 1984
#' set.seed(seed)
#' n = 100
#' x = rnorm(n, 0, 1)
#' sigma = 0.1
#' y = x + rnorm(n, 0, sigma)
#' 
#' num_trees = 200
#' num_samples = 1000
#' bart_mod = bartMachine(data.frame(x = x), y,
#' 		num_trees = num_trees,
#' 	num_samples = num_samples,
#' 	seed = seed)
#' bart_mod
#' 
#' n_star = 100
#' x_star = rnorm(n_star)
#' y_star = as.numeric(x_star + rnorm(n_star, 0, sigma))
#' yhat_star_bart = predict(bart_mod, data.frame(x = x_star))
#' 
#' Hstar = get_projection_weights(bart_mod, data.frame(x = x_star))
#' rowSums(Hstar)
#' yhat_star_projection = as.numeric(Hstar %*% y)
#' 
#' ggplot(data.frame(
#' 	yhat_star = yhat_star_bart,
#' 	yhat_star_projection = yhat_star_projection,
#' 	y_star = y_star)) +
#'   geom_point(aes(x = yhat_star_bart, y = yhat_star_projection), col = "green") +
#'   geom_abline(slope = 1, intercept = 0)
#' 
#' Hstar = get_projection_weights(bart_mod, data.frame(x = x_star), regression_kludge = TRUE)
#' rowSums(Hstar)
#' yhat_star_projection = as.numeric(Hstar %*% y)
#' 
#' ggplot(data.frame(
#' 	yhat_star = yhat_star_bart,
#' 	yhat_star_projection = yhat_star_projection,
#' 	y_star = y_star)) +
#'   geom_point(aes(x = yhat_star_bart, y = yhat_star_projection), col = "green") +
#'   geom_abline(slope = 1, intercept = 0)
#' 
#' }
#' @export
get_projection_weights = function(bart_machine, new_data = NULL, regression_kludge = FALSE){
  assert_class(bart_machine, "bartMachine")
	check_model(bart_machine)
  assert_data_frame(new_data, null.ok = TRUE)
  assert_flag(regression_kludge)

	need_training_data(bart_machine, "get_projection_weights()")
	if (regression_kludge){
		if (is.null(new_data)){
			new_data = bart_machine$X
		}
		yhats = predict(bart_machine, new_data)
	}
	x_train = training_predictors(bart_machine)
	x_star = if (is.null(new_data)) x_train else prepare_prediction_data(bart_machine, new_data)
	weights = bart_projection_weights_cpp(bart_machine$fit$forest, x_train, x_star, as.integer(bart_machine_num_cores()))
	if (regression_kludge){
		yhat_star_projection = as.numeric(weights %*% bart_machine$y)
		weights * as.numeric(coef(lm(yhats ~ yhat_star_projection))[2]) #scale it back
	} else {
		weights
	}
}

#' Gets Raw Node data
#'
#' @description
#' Returns a list object that contains all the information for all trees in a given Gibbs sample. Daughter nodes are nested
#' in the list structure recursively.
#' @param bart_machine An object of class ``bartMachine''.
#' @param g The gibbs sample number. It must be a natural number between 1 and the number of iterations after burn in. Default is 1.
#'
#' @return
#' Returns a list object that contains all the information for all trees in a given Gibbs sample.
#' A leaf's \code{y_avg}, the average of the response of the training records in it, and the posterior mean of its value
#' (\code{posterior_mean}), which is computed from it, are \code{NA} unless the model keeps these averages: models built with
#' \code{keep_leaf_y_avg = TRUE} (see \code{\link{bartMachine}}; off by default since version 2.3.0, which makes models about half the
#' size), models built by versions 2.0 to 2.2, and models imported from exports of such models (\code{\link{bart_machine_export}} keeps
#' them). Models loaded with \code{\link{bart_machine_load}} do not have them.
#' The posterior variance of a leaf's value (\code{posterior_var}) needs only the number of training records in the leaf, so it is
#' given whenever the training data are (not for imported and loaded models).
#'
#' @examples
#' \dontrun{
#' pacman::p_load(bartMachine)
#' 
#' seed = 1984
#' set.seed(seed)
#' n = 100
#' x = rnorm(n, 0, 1)
#' sigma = 0.1
#' y = x + rnorm(n, 0, sigma)
#' 
#' num_trees = 200
#' num_samples = 1000
#' bart_mod = bartMachine(data.frame(x = x), y,
#' 		num_trees = num_trees,
#' 	num_samples = num_samples,
#' 	seed = seed)
#' 
#' raw_node_data = extract_raw_node_data(bart_mod)
#' 
#' }
#' @export
extract_raw_node_data = function(bart_machine, g = 1){
  assert_class(bart_machine, "bartMachine")
	check_model(bart_machine)
  assert_int(g, lower = 1)
  
	if (g < 1 | g > bart_machine$num_iterations_after_burn_in){
		stop("g is the gibbs sample number i.e. it must be a natural number between 1 and the number of iterations after burn in")
	}
	forest = bart_machine$fit$forest
	#the number of training records in every node (an imported model has no training data)
	leaves = if (isTRUE(bart_machine$imported)) NULL else bart_find_leaves_cpp(forest, training_predictors(bart_machine), as.integer(g - 1))
	#the prior variance of a leaf value, and sigma^2 when those of sample g were drawn (both on the scale of the trees), for the
	#moments of their posterior
	s = bart_machine$engine_settings
	#a model loaded from the engine's model file has no k: the moments are then NA
	sigsq_mu = if (is.null(s$k) || is.null(s$num_trees)) NA_real_ else ((if (bart_machine$pred_type == "classification") 3 else 0.5) / (s$k * sqrt(s$num_trees)))^2
	bart_nodes_cpp(forest, as.integer(g - 1), leaves, sigsq_before_kept_sample(bart_machine, g), sigsq_mu)
}

##private: sigma^2 of the Gibbs iteration before that of kept sample g, on the scale the trees are fitted on (NA if unknown)
sigsq_before_kept_sample = function(bart_machine, g){
	if (bart_machine$pred_type == "classification"){
		return(1)
	}
	if (is.null(bart_machine$fit$sigsqs)){
		return(NA_real_)
	}
	per_chain = ceiling(bart_machine$num_iterations_after_burn_in / bart_machine_get_num_chains(bart_machine))
	iteration = bart_machine$num_burn_in + ((g - 1) %% per_chain + 1) * bart_machine_get_thin(bart_machine) - 1
	if (iteration == 0){
		return(NA_real_) #the starting trees, whose leaf values were not drawn from a posterior
	}
	bart_machine$fit$sigsqs[iteration, (g - 1) %/% per_chain + 1] / (bart_machine$fit$forest$y_max - bart_machine$fit$forest$y_min)^2
}

