## Between-chain convergence diagnostics: rank-normalised split R-hat and bulk / tail effective sample size
## (Vehtari, Gelman, Simpson, Carpenter and Buerkner, 2021). Implemented in base R, following the paper and the
## reference implementation of the posterior package, so that bartMachine needs no new dependency.

#' Convergence Diagnostics Across MCMC Chains (R-hat and Effective Sample Size)
#'
#' @description
#' Compares the MCMC (Gibbs) chains of a BART model by the rank-normalised split \eqn{\hat{R}}{R-hat} and the bulk and
#' tail effective sample sizes (ESS) of Vehtari et al. (2021) for three kinds of quantities: \eqn{\sigma^2}
#' (regression only), the number of leaves of the sum of trees at each Gibbs sweep, and the posterior draws of
#' \eqn{f(x)} at a sample of training rows. Values of \eqn{\hat{R}}{R-hat} above \code{rhat_threshold} (1.01 by default,
#' as recommended by Vehtari et al.) are flagged. It also reports the Geweke (1992) z-score of each chain for the same
#' quantities.
#'
#' @details
#' For each quantity the draws kept after burn-in are arranged as one column per chain. Then, as in Vehtari et al.
#' (2021):
#' \itemize{
#'   \item each chain is split into halves (the middle draw is dropped if a chain has an odd length), so that a trend
#'     within a chain also shows up, and with one chain the two halves are still compared;
#'   \item the draws are rank-normalised: the fractional (average) ranks \eqn{r} of all draws pooled are mapped to
#'     \eqn{\Phi^{-1}((r - 3/8) / (S + 1/4))}, where \eqn{S} is the number of draws;
#'   \item \eqn{\hat{R}}{R-hat} is the larger of the bulk \eqn{\hat{R}}{R-hat} (the classic potential scale reduction
#'     factor of the rank-normalised split chains) and the tail \eqn{\hat{R}}{R-hat} (the same for the folded draws
#'     \eqn{|\theta - \mathrm{median}(\theta)|}), so that it detects chains that differ in location or in scale;
#'   \item the bulk ESS is the ESS of the rank-normalised split chains, with autocorrelations computed by FFT and
#'     truncated by Geyer's initial monotone sequence; the tail ESS is the smaller of the ESS of the indicators of
#'     being below the 5\% and the 95\% quantiles.
#' }
#' The numbers agree with \code{posterior::rhat}, \code{posterior::ess_bulk} and \code{posterior::ess_tail} (posterior
#' 1.8.0 or later, which counts the draws at or above the 95\% quantile for the tail ESS). A
#' bulk and tail ESS of at least 100 per chain (400 for 4 chains) is the usual target (Vehtari et al., 2021).
#'
#' The quantities:
#' \describe{
#'   \item{\code{sigsq}}{The draws of \eqn{\sigma^2} (regression only).}
#'   \item{\code{num_leaves}}{The total number of leaves over the \code{num_trees} trees at each Gibbs sweep, a
#'     summary of the size of the sum of trees.}
#'   \item{\code{f(x_i)}}{The posterior draws of \eqn{f(x_i)} at \code{num_rows} training rows \eqn{i}. For
#'     regression these are on the scale of the response. For classification they are on the latent probit scale,
#'     \eqn{\Phi^{-1}(\hat{p})}{qnorm(p_hat)} (the sum of trees), where the draws are closest to normal; the
#'     probabilities are clamped to \eqn{[10^{-15}, 1 - 10^{-15}]} first. (The bulk \eqn{\hat{R}}{R-hat} and both ESS
#'     are the same on either scale since they only depend on ranks.)}
#' }
#'
#' Chain lengths: each chain runs \code{num_iterations_after_burn_in / num_chains} iterations after burn-in, rounded
#' up. When \code{num_iterations_after_burn_in} is not a multiple of the number of chains, the model keeps only the
#' first \code{num_iterations_after_burn_in} of the pooled draws, so the trees kept from the last chain are cut short.
#' \eqn{\sigma^2} and the number of leaves are available for every kept iteration of every chain, so they are compared over
#' the full, equal-length chains. For \eqn{f(x_i)}, which are computed from the kept trees, all chains are cut to the
#' length of the last chain if it has at least half the draws of the others; otherwise the last chain is left out.
#' The chains and the number of draws per chain used are part of the result.
#'
#' Thinning: with \code{thin = k} in \code{\link{bartMachine}}, every quantity is computed from the kept draws only (the
#' last of every \code{k} sweeps after burn-in), so \eqn{\sigma^2}, the number of leaves and \eqn{f(x_i)} are all
#' compared over the same draws and their \eqn{\hat{R}}{R-hat}, ESS and Geweke z-scores are comparable. (The record of
#' every sweep of \eqn{\sigma^2} is still available from \code{get_sigsqs(after_burn_in = FALSE)}.) As successive BART
#' draws are strongly autocorrelated, thinning usually lowers \eqn{\hat{R}}{R-hat} and raises the ESS for the same number of
#' kept draws, at about \code{k} times the post burn-in sampling time.
#'
#' BART chains mix slowly, so do not be surprised by \eqn{\hat{R}}{R-hat} values above 1.01 at the default chain
#' lengths: on the Friedman function (\eqn{n = 300}, noise standard deviation 1, 4 chains), the R-hat of
#' \eqn{\sigma^2} stayed between 1.06 and 1.15 even with 1000 burn-in iterations and 5000 draws per chain, and dbarts
#' gave similar values. More burn-in and more draws per chain (or more noise in the data) bring it down, as does thinning
#' (\code{thin} in \code{\link{bartMachine}}), which lets each chain run more sweeps for the same number of kept draws.
#'
#' Caveat: by default (\code{dispersed_starts = FALSE} in \code{\link{bartMachine}}) every chain starts from the same
#' state, \code{num_trees} stumps with leaves at zero (only \eqn{\sigma^2} starts from a draw from its prior). Chains
#' that start at the same place can agree with each other and still all be biased by the start, so an
#' \eqn{\hat{R}}{R-hat} near 1 is weaker evidence of convergence than it seems. In the package's study on the
#' calibration datasets (calibration/investigate_dispersed_starts/), chains started from stumps forgot their start
#' within about 25 iterations, \eqn{\hat{R}}{R-hat} flagged every regression fit at the default chain lengths with
#' either start, and \code{dispersed_starts = TRUE} did not make non-convergence more visible: it raised
#' \eqn{\hat{R}}{R-hat} in about half the fits and lowered it in the rest. Longer burn-in and longer chains are the
#' better remedy.
#' Also, \eqn{\hat{R}}{R-hat} can only compare chains: with one chain (\code{num_chains = 1}, or one core and no
#' \code{num_chains}), only the two halves of that chain are compared.
#'
#' Geweke (1992) diagnostic: unlike \eqn{\hat{R}}{R-hat}, which compares chains with each other, the Geweke test looks
#' within one chain: it compares the mean of the first \code{geweke_frac1} (10\%) of the chain's draws with the mean of
#' the last \code{geweke_frac2} (50\%), \eqn{z = (\bar{\theta}_A - \bar{\theta}_B) / \sqrt{\hat{S}_A(0) / n_A +
#' \hat{S}_B(0) / n_B}}{z = (mean_A - mean_B) / sqrt(S_A(0) / n_A + S_B(0) / n_B)}, where \eqn{\hat{S}(0)}{S(0)} is the
#' spectral density at frequency zero of a segment, estimated from an autoregressive model whose order is chosen by
#' AIC. If the chain is stationary, \eqn{z} is approximately standard normal, so a large \eqn{|z|} suggests that the
#' early draws are still drifting (too short a burn-in). It works with one chain, and it does not need the chains to
#' start from different states. The segments and the spectral density follow \code{coda::geweke.diag} and
#' \code{coda::spectrum0.ar}, and the z-scores agree with them. The z-score is computed for each chain (for
#' \eqn{f(x_i)}, each chain used); the largest \eqn{|z|} over the chains is reported and flagged above
#' \code{geweke_z_threshold}. Multiple testing: with 1.96 each stationary chain of each quantity is flagged with
#' probability about 5\% (so the largest \eqn{|z|} of 4 independent stationary chains exceeds it about 19\% of the
#' time), and with many chains and quantities (50 rows by default) some flags occur by chance; look at how many
#' quantities are flagged and by how much rather than at any one flag. With few, strongly autocorrelated draws in the
#' first segment, the AR estimate of \eqn{\hat{S}(0)}{S(0)} can be too small and \eqn{|z|} too large.
#'
#' @param bart_machine An object of class ``bartMachine''.
#' @param num_rows The number of training rows at which the posterior draws of \eqn{f(x)} are checked. The rows are
#'   evenly spaced over the training data (rows \code{round(seq(1, n, length.out = num_rows))}), so they are the
#'   same every time and the random number generator is not used. Default 50; use 0 to skip this (it is the only
#'   part that evaluates the trees).
#' @param rows Optional: the indices of the training rows to check, instead of \code{num_rows} evenly spaced rows.
#' @param rhat_threshold \eqn{\hat{R}}{R-hat} values above this are flagged. Default 1.01.
#' @param geweke_frac1 The fraction of each chain's draws at its start used by the Geweke test. Default 0.1.
#' @param geweke_frac2 The fraction of each chain's draws at its end used by the Geweke test. Default 0.5.
#'   \code{geweke_frac1 + geweke_frac2} must not exceed 1.
#' @param geweke_z_threshold Quantities whose largest Geweke \eqn{|z|} over the chains is above this are flagged.
#'   Default 1.96 (a two-sided test at the 5\% level for each chain; see the multiple testing caveat in Details).
#' @param verbose If \code{TRUE}, prints the diagnostics.
#'
#' @return
#' An object of class ``bartMachine_convergence'', a list with
#'   \item{diagnostics}{A data frame with one row per quantity (\code{quantity}, and \code{row} for \eqn{f(x_i)}),
#'     with columns \code{rhat}, \code{ess_bulk}, \code{ess_tail}, \code{flag} (\code{rhat > rhat_threshold}),
#'     \code{geweke_z_max} (the largest Geweke \eqn{|z|} over the chains) and \code{geweke_flag}
#'     (\code{geweke_z_max > geweke_z_threshold}). The values are \code{NA} when a chain has fewer than 4 draws or a
#'     quantity does not vary.}
#'   \item{max_rhat}{The largest \eqn{\hat{R}}{R-hat}.}
#'   \item{converged}{\code{TRUE} if no \eqn{\hat{R}}{R-hat} is above \code{rhat_threshold}.}
#'   \item{num_chains}{The number of chains of the model.}
#'   \item{draws_per_chain}{The number of draws per chain used for \eqn{\sigma^2} and the number of leaves (kept draws).}
#'   \item{thin}{The thinning of the model's chains (see \code{thin} in \code{\link{bartMachine}}).}
#'   \item{draws_per_chain_f}{The number of draws per chain used for \eqn{f(x_i)}.}
#'   \item{chains_f}{The chains used for \eqn{f(x_i)}.}
#'   \item{rows}{The training rows checked.}
#'   \item{geweke_z}{The Geweke z-scores, a matrix with one row per quantity (as in \code{diagnostics}) and one column
#'     per chain (\code{NA} for a chain not used for \eqn{f(x_i)}).}
#'   \item{geweke_frac, geweke_z_threshold}{\code{c(geweke_frac1, geweke_frac2)} and the Geweke threshold.}
#'   \item{rhat_threshold, dispersed_starts, pred_type, f_scale}{The threshold, whether the chains started from
#'     trees drawn from the prior, ``regression'' or ``classification'' and the scale of \eqn{f(x_i)}.}
#' It is printed by its \code{print} method.
#'
#' @references
#' Aki Vehtari, Andrew Gelman, Daniel Simpson, Bob Carpenter and Paul-Christian Buerkner (2021). Rank-normalization,
#' folding, and localization: an improved R-hat for assessing convergence of MCMC (with discussion). Bayesian
#' Analysis, 16(2), 667-718. doi:10.1214/20-BA1221
#'
#' John Geweke (1992). Evaluating the accuracy of sampling-based approaches to the calculation of posterior moments. In
#' J. M. Bernardo, J. O. Berger, A. P. Dawid and A. F. M. Smith (eds.), Bayesian Statistics 4, Oxford University Press,
#' 169-193.
#'
#' @seealso
#' \code{\link{plot_convergence_diagnostics}}, \code{\link{bartMachine}} (\code{num_chains}, \code{dispersed_starts}, \code{thin})
#'
#' @author
#' Adam Kapelner
#'
#' @examples
#' \dontrun{
#' #generate Friedman data
#' set.seed(11)
#' n  = 200
#' p = 5
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#'
#' ##build a BART model with four chains, each started from trees drawn from the prior
#' bart_machine = bartMachine(X, y, num_chains = 4, dispersed_starts = TRUE, seed = 11)
#'
#' ##R-hat and effective sample sizes
#' bart_machine_convergence_diagnostics(bart_machine)
#' }
#' @export
bart_machine_convergence_diagnostics = function(bart_machine, num_rows = 50, rows = NULL, rhat_threshold = 1.01,
		geweke_frac1 = 0.1, geweke_frac2 = 0.5, geweke_z_threshold = 1.96, verbose = TRUE){
	assert_class(bart_machine, "bartMachine")
	assert_count(num_rows)
	assert_integerish(rows, lower = 1, upper = bart_machine$n, any.missing = FALSE, min.len = 1, null.ok = TRUE)
	assert_number(rhat_threshold, lower = 1, finite = TRUE)
	assert_number(geweke_frac1, lower = 0, upper = 1)
	assert_number(geweke_frac2, lower = 0, upper = 1)
	if (geweke_frac1 <= 0 || geweke_frac2 <= 0){
		stop("geweke_frac1 and geweke_frac2 must be positive")
	}
	if (geweke_frac1 + geweke_frac2 > 1){
		stop("geweke_frac1 + geweke_frac2 must not exceed 1 (the first and last segments would overlap)")
	}
	assert_number(geweke_z_threshold, lower = 0, finite = TRUE)
	assert_flag(verbose)

	check_model(bart_machine)

	num_chains = bart_machine_get_num_chains(bart_machine)
	stats = list()
	labels = character(0)
	row_ids = integer(0)
	geweke_rows = list() #one vector of per-chain Geweke z-scores per quantity, NA for chains not used
	geweke_row = function(chains, chain_ids = seq_len(num_chains)){
		z = rep(NA_real_, num_chains)
		z[chain_ids] = geweke_z_chains(chains, geweke_frac1, geweke_frac2)
		z
	}

	f_layout = kept_draws_chain_layout(bart_machine)
	#an imported model's chains are cut as those of f(x) are
	chain_ids = if (isTRUE(bart_machine$imported)) f_layout$chains else seq_len(num_chains)

	#sigma^2 and the number of leaves: every chain's full share of the kept post burn-in iterations (with thinning, the
	#kept sweeps only, as for f(x_i) below)
	if (bart_machine$pred_type == "regression"){
		sigsq_chains = get_sigsqs_by_chain(bart_machine)
		stats[[length(stats) + 1]] = convergence_stats(sigsq_chains)
		geweke_rows[[length(geweke_rows) + 1]] = geweke_row(sigsq_chains, chain_ids)
		labels = c(labels, "sigsq")
		row_ids = c(row_ids, NA_integer_)
	}
	leaves_chains = get_num_leaves_by_chain(bart_machine)
	stats[[length(stats) + 1]] = convergence_stats(leaves_chains)
	geweke_rows[[length(geweke_rows) + 1]] = geweke_row(leaves_chains, chain_ids)
	labels = c(labels, "num_leaves")
	row_ids = c(row_ids, NA_integer_)
	draws_per_chain = nrow(leaves_chains)

	#f(x_i) at a sample of training rows: computed from the kept trees
	if (is.null(rows)){
		rows = if (num_rows == 0) integer(0) else unique(round(seq(1, bart_machine$n, length.out = min(num_rows, bart_machine$n))))
	}
	rows = as.integer(rows)
	if (length(rows) > 0){
		need_training_data(bart_machine, "The check of f(x) at training rows (use num_rows = 0 to leave it out)")
		f_draws = bart_machine_get_posterior(bart_machine, bart_machine$X[rows, , drop = FALSE], verbose = FALSE)$y_hat_posterior_samples
		if (bart_machine$pred_type == "classification"){
			f_draws = qnorm(pmin(pmax(f_draws, 1e-15), 1 - 1e-15))
		}
		for (k in seq_along(rows)){
			f_chains = kept_draws_to_chains(f_draws[k, ], f_layout)
			stats[[length(stats) + 1]] = convergence_stats(f_chains)
			geweke_rows[[length(geweke_rows) + 1]] = geweke_row(f_chains, f_layout$chains)
		}
		labels = c(labels, paste0("f(x_", rows, ")"))
		row_ids = c(row_ids, rows)
	}

	stats = do.call(rbind, stats)
	geweke_z = matrix(unlist(geweke_rows), ncol = num_chains, byrow = TRUE, dimnames = list(labels, paste0("chain_", seq_len(num_chains))))
	geweke_z_max = apply(abs(geweke_z), 1, function(z) if (all(is.na(z))) NA_real_ else max(z, na.rm = TRUE))
	diagnostics = data.frame(
		quantity = labels,
		row = row_ids,
		rhat = stats[, "rhat"],
		ess_bulk = stats[, "ess_bulk"],
		ess_tail = stats[, "ess_tail"],
		flag = !is.na(stats[, "rhat"]) & stats[, "rhat"] > rhat_threshold,
		geweke_z_max = unname(geweke_z_max),
		geweke_flag = unname(!is.na(geweke_z_max) & geweke_z_max > geweke_z_threshold),
		stringsAsFactors = FALSE
	)
	rownames(diagnostics) = NULL
	max_rhat = if (all(is.na(diagnostics$rhat))) NA_real_ else max(diagnostics$rhat, na.rm = TRUE)

	result = structure(list(
		diagnostics = diagnostics,
		max_rhat = max_rhat,
		converged = if (is.na(max_rhat)) NA else !any(diagnostics$flag),
		num_chains = num_chains,
		draws_per_chain = draws_per_chain,
		draws_per_chain_f = f_layout$length,
		chains_f = f_layout$chains,
		rows = rows,
		rhat_threshold = rhat_threshold,
		geweke_z = geweke_z,
		geweke_frac = c(geweke_frac1, geweke_frac2),
		geweke_z_threshold = geweke_z_threshold,
		dispersed_starts = isTRUE(bart_machine$dispersed_starts),
		thin = bart_machine_get_thin(bart_machine),
		pred_type = bart_machine$pred_type,
		f_scale = if (bart_machine$pred_type == "classification") "latent (probit)" else "response"
	), class = "bartMachine_convergence")
	if (verbose){
		print(result)
	}
	invisible(result)
}

#' Print Convergence Diagnostics
#'
#' @description
#' Prints the result of \code{\link{bart_machine_convergence_diagnostics}}: \eqn{\hat{R}}{R-hat}, bulk ESS and tail
#' ESS for \eqn{\sigma^2} and the number of leaves, a summary over the training rows checked, the rows whose
#' \eqn{\hat{R}}{R-hat} is above the threshold, and the largest Geweke \eqn{|z|} over the chains with the number of
#' quantities flagged.
#' @param x An object of class ``bartMachine_convergence''.
#' @param max_rows_shown The largest number of flagged rows to list. Default 10.
#' @param ... Parameters that are ignored.
#'
#' @return
#' \code{x}, invisibly.
#'
#' @seealso
#' \code{\link{bart_machine_convergence_diagnostics}}
#'
#' @export
print.bartMachine_convergence = function(x, max_rows_shown = 10, ...){
	assert_count(max_rows_shown)
	d = x$diagnostics
	thr = x$rhat_threshold
	cat("bartMachine convergence diagnostics (rank-normalised split R-hat, bulk / tail ESS; Vehtari et al. 2021)\n")
	cat(x$num_chains, ifelse(x$num_chains == 1, "chain", "chains"), "of", x$draws_per_chain, "post burn-in draws each,",
		if (isTRUE(x$thin > 1)) paste0("thinned (1 of every ", x$thin, " sweeps kept),") else NULL,
		ifelse(x$dispersed_starts, "started from trees drawn from the prior\n", "all started from stumps\n"))
	if (x$num_chains == 1){
		cat("Only one chain: R-hat compares the two halves of the chain only.\n")
	}
	has_geweke = !is.null(d$geweke_z_max) #results from before the Geweke diagnostic was added have no such column
	gthr = x$geweke_z_threshold
	fmt_row = function(name, r){
		cat(sprintf("  %-12s R-hat %7s  ESS bulk %7s  ESS tail %7s%s%s\n", name, fmt_num(r$rhat, 3), fmt_num(r$ess_bulk, 0), fmt_num(r$ess_tail, 0),
			if (has_geweke) sprintf("  Geweke max|z| %5s", fmt_num(r$geweke_z_max, 2)) else "",
			paste0(ifelse(isTRUE(r$flag), sprintf("  <-- R-hat > %s", thr), ""),
				ifelse(has_geweke && isTRUE(r$geweke_flag), sprintf("  <-- Geweke |z| > %s", gthr), ""))))
	}
	for (q in c("sigsq", "num_leaves")){
		if (q %in% d$quantity){
			fmt_row(q, d[d$quantity == q, ])
		}
	}
	f = d[!is.na(d$row), , drop = FALSE]
	if (nrow(f) > 0){
		cat(sprintf("  f(x) at %d training rows (%s scale; %d chain%s of %d draws):\n", nrow(f), x$f_scale, length(x$chains_f),
			ifelse(length(x$chains_f) == 1, "", "s"), x$draws_per_chain_f))
		if (all(is.na(f$rhat))){
			cat("    not available (too few draws per chain)\n")
		} else {
			cat(sprintf("    R-hat: median %s, max %s;  ESS bulk: min %s;  ESS tail: min %s\n",
				fmt_num(median(f$rhat, na.rm = TRUE), 3), fmt_num(max(f$rhat, na.rm = TRUE), 3),
				fmt_num(min(f$ess_bulk, na.rm = TRUE), 0), fmt_num(min(f$ess_tail, na.rm = TRUE), 0)))
			num_flagged = sum(f$flag)
			cat(sprintf("    %d of %d rows with R-hat > %s", num_flagged, nrow(f), thr))
			if (num_flagged > 0){
				flagged = f[f$flag, , drop = FALSE]
				flagged = flagged[order(-flagged$rhat), , drop = FALSE]
				shown = head(flagged, max_rows_shown)
				cat(":", paste0(shown$row, " (", fmt_num(shown$rhat, 3), ")", collapse = ", "))
				if (nrow(flagged) > max_rows_shown){
					cat(", ...")
				}
			}
			cat("\n")
			if (has_geweke && any(!is.na(f$geweke_z_max))){
				cat(sprintf("    Geweke max|z|: median %s, max %s;  %d of %d rows with |z| > %s\n",
					fmt_num(median(f$geweke_z_max, na.rm = TRUE), 2), fmt_num(max(f$geweke_z_max, na.rm = TRUE), 2),
					sum(f$geweke_flag), nrow(f), gthr))
			}
		}
	}
	if (has_geweke){
		cat(sprintf("Geweke z (within each chain, mean of the first %s vs the last %s of the draws): %d of %d quantities with max|z| > %s",
			paste0(100 * x$geweke_frac[1], "%"), paste0(100 * x$geweke_frac[2], "%"), sum(d$geweke_flag), nrow(d), gthr))
		cat(" (with many chains and quantities some flags occur by chance).\n")
	}
	if (is.na(x$max_rhat)){
		cat("R-hat not available: each chain needs at least 4 draws after burn-in.\n")
	} else if (x$converged){
		cat(sprintf("No R-hat above %s.", thr))
		if (!x$dispersed_starts && x$num_chains > 1){
			cat(" The chains all started from the same state; use dispersed_starts = TRUE for a stronger check.")
		}
		cat("\n")
	} else {
		cat(sprintf("WARNING: R-hat > %s: the chains do not agree; consider a longer burn-in (num_burn_in) or more iterations.\n", thr))
	}
	invisible(x)
}

#private function: format a number for the printed diagnostics
fmt_num = function(v, digits){
	ifelse(is.na(v), "NA", formatC(v, format = "f", digits = digits))
}

#private function: the one-line verdict in summary.bartMachine, from the cheap quantities only (sigma^2 for
#regression, the number of leaves for classification), so summary stays fast. NULL if it cannot be computed.
convergence_summary_line = function(bart_machine, rhat_threshold = 1.01){
	tryCatch({
		if (bart_machine$pred_type == "regression"){
			name = "sigsq"
			chains = get_sigsqs_by_chain(bart_machine)
		} else {
			name = "num leaves"
			chains = get_num_leaves_by_chain(bart_machine)
		}
		rhat = convergence_stats(chains)[["rhat"]]
		num_chains = ncol(chains)
		if (is.na(rhat)){
			return(paste0("split R-hat for ", name, ": NA (too few draws per chain)"))
		}
		paste0("split R-hat for ", name, ": ", formatC(rhat, format = "f", digits = 3),
			" (", num_chains, ifelse(num_chains == 1, " chain, halves only", " chains"), ")",
			ifelse(rhat > rhat_threshold, paste0("  > ", rhat_threshold, ": the chains disagree, see bart_machine_convergence_diagnostics()"), ""))
	}, error = function(e) NULL)
}

#private function: the draws of sigma^2 after burn-in as an iterations x chains matrix, aligned with the kept trees.
#fit$sigsqs has a column per chain with iterations 0 (its start), 1, ..., num_burn_in + L, where m =
#ceiling(num_iterations_after_burn_in / num_chains) is its number of kept draws, thin its thinning and L = thin * m. The
#model keeps the trees of iterations num_burn_in + thin - 1, num_burn_in + 2 thin - 1, ..., num_burn_in + L - 1 (the last of
#every thin; without thinning num_burn_in, ..., num_burn_in + m - 1). With kept_only = FALSE, all L post burn-in draws of
#each chain are returned (an L x num_chains matrix) instead of the m kept ones.
get_sigsqs_by_chain = function(bart_machine, kept_only = TRUE){
	check_model(bart_machine)
	if (is.null(bart_machine$fit$sigsqs)){ #an imported model has the kept draws only, the last chain's perhaps cut short
		return(kept_draws_to_chains(bart_machine$fit$kept_sigsqs, kept_draws_chain_layout(bart_machine)))
	}
	after_burn_in_by_chain(bart_machine, bart_machine$fit$sigsqs, kept_only)
}

#private function: the rows of a record with a row per iteration (0, 1, ...) and a column per chain that belong to the kept
#draws, or with kept_only = FALSE to all post burn-in iterations (see get_sigsqs_by_chain)
after_burn_in_by_chain = function(bart_machine, record, kept_only = TRUE){
	thin = bart_machine_get_thin(bart_machine)
	L = thin * ceiling(bart_machine$num_iterations_after_burn_in / bart_machine_get_num_chains(bart_machine))
	iterations = if (kept_only) seq(thin, L, by = thin) else seq_len(L)
	record[bart_machine$num_burn_in + iterations, , drop = FALSE] #row i is iteration i - 1
}

#private function: the whole record of sigma^2 as one vector: the first chain's iterations 0, ..., num_burn_in + L, then the
#post burn-in iterations num_burn_in, ..., num_burn_in + L - 1 of every other chain
get_sigsqs_record = function(bart_machine){
	if (is.null(bart_machine$fit$sigsqs)){
		stop("An imported model has no record of the burn-in: use after_burn_in = TRUE.", call. = FALSE)
	}
	c(bart_machine$fit$sigsqs[, 1], get_sigsqs_by_chain(bart_machine, kept_only = FALSE)[, -1])
}

#private function: the num_iterations_after_burn_in draws of sigma^2 that go with the kept trees, pooled in chain order.
#Entry g is the draw of the same Gibbs iteration of the same chain as the trees of kept sample g.
get_sigsqs_after_burn_in = function(bart_machine){
	check_model(bart_machine)
	bart_machine$fit$kept_sigsqs
}

#private function: the total number of leaves of the sum of trees per kept draw, as an iterations x chains matrix
get_num_leaves_by_chain = function(bart_machine){
	check_model(bart_machine)
	if (!is.null(bart_machine$fit$num_leaves)){
		return(after_burn_in_by_chain(bart_machine, bart_machine$fit$num_leaves))
	}
	num_nodes = rowSums(get_tree_num_nodes_and_leaves(bart_machine)) #an imported model has the kept trees only
	num_leaves = (num_nodes + bart_machine$num_trees) / 2 #a binary tree with k nodes has (k + 1) / 2 leaves
	kept_draws_to_chains(num_leaves, kept_draws_chain_layout(bart_machine))
}

#private function: which chains and how many draws per chain are used for quantities computed from the kept draws
#(pooled in chain order, the last chain cut short when num_iterations_after_burn_in is not a multiple of num_chains)
kept_draws_chain_layout = function(bart_machine){
	num_chains = bart_machine_get_num_chains(bart_machine)
	N = bart_machine$num_iterations_after_burn_in
	m = ceiling(N / num_chains)
	lengths = pmax(0, pmin(m, N - (0 : (num_chains - 1)) * m))
	chains = which(lengths > 0)
	last = max(chains)
	if (lengths[last] < m && length(chains) > 1){
		if (lengths[last] >= m / 2){
			m = lengths[last] #cut every chain to the last chain's length
		} else {
			chains = setdiff(chains, last) #leave out the short last chain
		}
	}
	#also leave out any other chain that got no draws at all (only when num_chains is close to N)
	chains = chains[lengths[chains] >= m]
	list(chains = chains, length = m, share = ceiling(N / num_chains))
}

#private function: the kept (pooled) draws of one quantity as an iterations x chains matrix following the layout
kept_draws_to_chains = function(draws, layout){
	idx = unlist(lapply(layout$chains, function(c) (c - 1) * layout$share + seq_len(layout$length)))
	matrix(draws[idx], nrow = layout$length, ncol = length(layout$chains))
}

#private function: R-hat, bulk ESS and tail ESS of an iterations x chains matrix of draws
convergence_stats = function(draws){
	draws = as.matrix(draws)
	c(rhat = rhat_rank(draws), ess_bulk = ess_bulk(draws), ess_tail = ess_tail(draws))
}

#private function: the Geweke (1992) z-score of each chain (column) of an iterations x chains matrix: the mean of the
#first frac1 of the draws minus the mean of the last frac2, divided by the standard error from the spectral densities at
#frequency zero of the two segments. The segments and the spectral density estimate (an AR model chosen by AIC) follow
#coda::geweke.diag and coda::spectrum0.ar, so the numbers agree with coda. NA when a chain has fewer than 4 draws, does
#not vary, or both segments have zero spectral density.
geweke_z_chains = function(draws, frac1 = 0.1, frac2 = 0.5){
	draws = as.matrix(draws)
	vapply(seq_len(ncol(draws)), function(j) geweke_z(draws[, j], frac1, frac2), numeric(1))
}

#private function: the Geweke z-score of one chain (see geweke_z_chains)
geweke_z = function(x, frac1 = 0.1, frac2 = 0.5){
	n = length(x)
	if (n < 4 || convergence_stats_undefined(x)){
		return(NA_real_)
	}
	#the segments as in coda::geweke.diag for a chain whose iterations are numbered 1, ..., n
	first = x[1 : ceiling(1 + frac1 * (n - 1))]
	last = x[floor(n - frac2 * (n - 1)) : n]
	var_first = spectrum0_ar(first) / length(first)
	var_last = spectrum0_ar(last) / length(last)
	if (is.na(var_first) || is.na(var_last) || var_first + var_last <= 0){
		return(NA_real_)
	}
	(mean(first) - mean(last)) / sqrt(var_first + var_last)
}

#private function: the spectral density at frequency zero of one series from an AR model whose order is chosen by AIC,
#as in coda::spectrum0.ar; zero if the series is exactly linear in time (the residuals of a linear trend do not vary)
spectrum0_ar = function(x){
	if (length(x) < 2){
		return(NA_real_)
	}
	z = seq_along(x)
	resid = lm.fit(cbind(1, z), x)$residuals
	if (sd(resid) <= 1.5e-8){ #coda's test, isTRUE(all.equal(sd(resid), 0)), with all.equal's default tolerance
		return(0)
	}
	tryCatch({
		ar_out = ar(x, aic = TRUE)
		ar_out$var.pred / (1 - sum(ar_out$ar))^2
	}, error = function(e) NA_real_)
}

#private function: TRUE if the diagnostics cannot be computed (missing or infinite values, or constant draws)
convergence_stats_undefined = function(x){
	anyNA(x) || any(is.infinite(x)) || abs(max(x) - min(x)) < .Machine$double.eps
}

#private function: split each chain (column) into halves, dropping the middle draw of a chain with an odd length
split_chains = function(x){
	x = as.matrix(x)
	niter = nrow(x)
	if (niter == 1){
		return(x)
	}
	half = niter / 2
	cbind(x[1 : floor(half), , drop = FALSE], x[ceiling(half + 1) : niter, , drop = FALSE])
}

#private function: rank-normalisation, qnorm((r - 3/8) / (S - 2 * 3/8 + 1)) of the fractional ranks r of all S draws pooled
z_scale = function(x){
	r = rank(as.vector(x), ties.method = "average")
	z = qnorm((r - 3 / 8) / (length(r) - 2 * 3 / 8 + 1))
	array(z, dim = dim(x))
}

#private function: folding about the median
fold_draws = function(x){
	abs(x - median(x))
}

#private function: the basic (non-split) potential scale reduction factor of an iterations x chains matrix
rhat_basic = function(x){
	x = as.matrix(x)
	if (convergence_stats_undefined(x)){
		return(NA_real_)
	}
	niter = nrow(x)
	chain_mean = colMeans(x)
	chain_var = apply(x, 2, var)
	var_between = niter * var(chain_mean)
	var_within = mean(chain_var)
	sqrt((var_between / var_within + niter - 1) / niter)
}

#private function: rank-normalised split R-hat, the larger of the bulk and the tail (folded) R-hat
rhat_rank = function(x){
	x = as.matrix(x)
	if (nrow(x) < 4 || convergence_stats_undefined(x)){
		return(NA_real_)
	}
	rhat_bulk = rhat_basic(z_scale(split_chains(x)))
	rhat_tail = rhat_basic(z_scale(split_chains(fold_draws(x))))
	max(rhat_bulk, rhat_tail)
}

#private function: autocovariances of one chain at all lags via the FFT (biased estimator, divided by N)
autocovariance = function(x){
	N = length(x)
	varx = var(x)
	if (varx == 0){
		return(rep(0, N))
	}
	M = nextn(N)
	yc = c(x - mean(x), rep.int(0, 2 * M - N))
	ac = Re(fft(abs(fft(yc))^2, inverse = TRUE)[1 : N])
	ac / ac[1] * varx * (N - 1) / N
}

#private function: the effective sample size of an iterations x chains matrix (already split and, for the bulk ESS,
#rank-normalised), with Geyer's initial positive and initial monotone sequences on the combined autocorrelations
ess_basic = function(x){
	x = as.matrix(x)
	nchains = ncol(x)
	niter = nrow(x)
	if (niter < 3 || convergence_stats_undefined(x)){
		return(NA_real_)
	}
	acov = apply(x, 2, autocovariance)
	acov = matrix(acov, nrow = niter)
	acov_means = rowMeans(acov)
	mean_var = acov_means[1] * niter / (niter - 1)
	var_plus = mean_var * (niter - 1) / niter
	if (nchains > 1){
		var_plus = var_plus + var(colMeans(x))
	}
	rho_hat_t = rep.int(0, niter)
	t = 0
	rho_hat_even = 1
	rho_hat_t[t + 1] = rho_hat_even
	rho_hat_odd = 1 - (mean_var - acov_means[t + 2]) / var_plus
	rho_hat_t[t + 2] = rho_hat_odd
	#initial positive sequence: sum autocorrelations in pairs while each pair's sum is positive
	while (t < niter - 5 && !is.nan(rho_hat_even + rho_hat_odd) && (rho_hat_even + rho_hat_odd > 0)){
		t = t + 2
		rho_hat_even = 1 - (mean_var - acov_means[t + 1]) / var_plus
		rho_hat_odd = 1 - (mean_var - acov_means[t + 2]) / var_plus
		if ((rho_hat_even + rho_hat_odd) >= 0){
			rho_hat_t[t + 1] = rho_hat_even
			rho_hat_t[t + 2] = rho_hat_odd
		}
	}
	max_t = t
	#use the last even autocorrelation if it is positive (Geyer's truncation)
	if (rho_hat_even > 0){
		rho_hat_t[max_t + 1] = rho_hat_even
	}
	#initial monotone sequence: the pair sums must not increase
	t = 0
	while (t <= max_t - 4){
		t = t + 2
		if (rho_hat_t[t + 1] + rho_hat_t[t + 2] > rho_hat_t[t - 1] + rho_hat_t[t]){
			rho_hat_t[t + 1] = (rho_hat_t[t - 1] + rho_hat_t[t]) / 2
			rho_hat_t[t + 2] = rho_hat_t[t + 1]
		}
	}
	ess = nchains * niter
	tau_hat = -1 + 2 * sum(rho_hat_t[1 : max_t]) + rho_hat_t[max_t + 1]
	#cap the ESS at S log10(S) to avoid unstable estimates for antithetic chains
	tau_hat = max(tau_hat, 1 / log10(ess))
	ess / tau_hat
}

#private function: bulk ESS, the ESS of the rank-normalised split chains
ess_bulk = function(x){
	x = as.matrix(x)
	if (nrow(x) < 4 || convergence_stats_undefined(x)){
		return(NA_real_)
	}
	ess_basic(z_scale(split_chains(x)))
}

#private function: tail ESS, the smaller of the ESS of the indicators of the 5% and 95% quantiles
ess_tail = function(x){
	x = as.matrix(x)
	if (nrow(x) < 4 || convergence_stats_undefined(x)){
		return(NA_real_)
	}
	ess_q = function(prob){
		#the upper tail counts the draws at or above its quantile, as posterior (>= 1.8.0) does. It differs from
		#x <= q (the ESS of an indicator is the same as of 1 minus it) only for draws equal to q, which happens when the
		#quantile falls exactly on a draw, e.g. 501 draws at 0.95
		q = quantile(x, prob)
		I = if (prob > 0.5) x >= q else x <= q
		ess_basic(split_chains(I * 1))
	}
	min(ess_q(0.05), ess_q(0.95))
}
