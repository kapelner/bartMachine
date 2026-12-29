*! version 2.4.0-beta  22dec2026  bartMachine for Stata: the errors of predictions, as R computes them
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bart_predict_for_test_data, rclass
    version 14
    syntax varlist(min=1 numeric) [if] [in] [, *]
    * With the response alone the model in memory predicts; with more variables they are the predictions
    marksample touse
    local bm_varlist `varlist'
    local bm_model `"`e(model_name)'"'
    local bm_touse `touse'
    local bm_options `"`options'"'
    tempname bm_m_counts
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin errors
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar N = `bm_n'
    return scalar num_classes = `bm_num_classes'
    if "`bm_classification'" == "1" {
        return scalar misclassification_error = `bm_misclassification_error'
        return scalar brier_score = `bm_brier_score'
        return scalar log_loss = `bm_log_loss'
        return matrix counts = `bm_m_counts'
    }
    else {
        return scalar L1_err = `bm_L1_err'
        return scalar L2_err = `bm_L2_err'
        return scalar rmse = `bm_rmse'
        return scalar PseudoRsq = `bm_PseudoRsq'
        * of a model with option quantile(), whose other errors are missing
        return scalar check_loss = `bm_check_loss'
        return scalar PseudoR1 = `bm_PseudoR1'
        return scalar share_below = `bm_share_below'
    }
end
