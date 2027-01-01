*! version 2.4.0-beta  29dec2026  bartMachine for Stata: how far a model is that is built in the background
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bart_machine_progress, rclass
    version 14
    syntax [, *]
    local bm_options `"`options'"'
    tempname bm_m_iterations bm_m_num_iterations bm_m_convergence
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin progress
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    if `"`bm_models'"' == "" {
        return scalar num_iterations = `bm_num_iterations'
    }
    else {
        * several models that belong together
        return local models `"`bm_models'"'
        return matrix num_iterations = `bm_m_num_iterations'
    }
    return scalar num_samples_completed = `bm_num_samples_completed'
    return scalar num_samples = `bm_num_samples'
    return scalar progress = `bm_progress'
    return scalar done = `bm_done'
    return scalar stopped = `bm_stopped'
    return scalar failed = `bm_failed'
    return scalar time_elapsed_in_min = `bm_time_elapsed_in_min'
    return scalar time_remaining_estimate = `bm_time_remaining'
    if `bm_cross_validated' < . {
        return scalar cross_validated = `bm_cross_validated'
    }
    if `bm_has_convergence' {
        return matrix convergence = `bm_m_convergence'
        return scalar convergence_num_rows = `bm_conv_num_rows'
        return scalar convergence_num_chains = `bm_conv_num_chains'
        return scalar convergence_num_draws = `bm_conv_num_draws'
        return scalar convergence_every = `bm_conv_every'
        return local convergence_reason "`bm_conv_reason'"
    }
    if `bm_sampling_error' < . {
        return scalar sampling_error = `bm_sampling_error'
    }
    return matrix iterations = `bm_m_iterations'
end
