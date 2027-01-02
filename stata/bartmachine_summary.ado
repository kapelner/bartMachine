*! version 2.4.0-beta  22dec2026  bartMachine for Stata: the numbers of the summary of a model
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine_summary, rclass
    version 14
    syntax [varlist(max=1 numeric default=none)] [if] [in] [, *]
    * With a response, the observations are test data, for the held-out errors
    marksample touse, novarlist
    local bm_depvar `varlist'
    local bm_touse `touse'
    local bm_model `"`e(model_name)'"'
    local bm_options `"`options'"'
    local bm_clevel = c(level)
    tempname bm_m_k bm_m_confusion bm_m_tidy
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin summary_values
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar n = `bm_n'
    return scalar p = `bm_p'
    return scalar num_trees = `bm_num_trees'
    return scalar num_burn_in = `bm_num_burn_in'
    return scalar num_samples = `bm_num_samples'
    return scalar num_chains = `bm_num_chains'
    return scalar num_cores = `bm_num_cores'
    return scalar thin = `bm_thin'
    return scalar time_to_build = `bm_time_to_build'
    return scalar use_missing_data = `bm_use_missing_data'
    return scalar rhat = `bm_rhat'
    return scalar sampling_error = `bm_sampling_error'
    return scalar sig_sq_est = `bm_sig_sq_est'
    return scalar sigsq_mean = `bm_sigsq_mean'
    return scalar noise_sd_min = `bm_noise_sd_min'
    return scalar noise_sd_median = `bm_noise_sd_median'
    return scalar noise_sd_max = `bm_noise_sd_max'
    return scalar num_clusters_mean = `bm_num_clusters_mean'
    return scalar variance_prior_sd = `bm_variance_prior_sd'
    return scalar sigma = `bm_sigma'
    return scalar L1_err = `bm_L1_err'
    return scalar L2_err = `bm_L2_err'
    return scalar rmse = `bm_rmse'
    return scalar PseudoRsq = `bm_PseudoRsq'
    return scalar normality_p_val = `bm_normality_p_val'
    return scalar zero_mean_p_val = `bm_zero_mean_p_val'
    return scalar misclassification_error = `bm_misclassification_error'
    return scalar quantile = `bm_quantile'
    return scalar prior_k = `bm_prior_k'
    return scalar check_loss = `bm_check_loss'
    return scalar PseudoR1 = `bm_PseudoR1'
    return scalar share_below = `bm_share_below'
    return scalar held_out_n = `bm_held_out_n'
    return scalar held_out_rmse = `bm_held_out_rmse'
    return scalar held_out_coverage = `bm_held_out_coverage'
    return scalar held_out_misclassification_error = `bm_held_out_error'
    return scalar held_out_brier_score = `bm_held_out_brier'
    return local pred_type "`bm_pred_type'"
    if "`bm_has_k'" == "1" {
        return matrix k = `bm_m_k'
    }
    if "`bm_has_confusion'" == "1" {
        return matrix confusion = `bm_m_confusion'
    }
    if "`bm_has_tidy'" == "1" {
        matrix list `bm_m_tidy', noheader format(%9.4f)
        return matrix tidy = `bm_m_tidy'
    }
end
