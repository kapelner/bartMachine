*! version 2.3.0-beta  22dec2026  bartMachine for Stata: the GPUs of this computer
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bart_machine_gpu_devices, rclass
    version 14
    syntax
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin gpu_devices
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    if `bm_num_gpus' == 0 {
        display as text "no GPU was found, or the GPU library is missing"
    }
    forvalues i = 1/`bm_num_gpus' {
        local name : word `i' of `bm_gpu_names'
        local vendor : word `i' of `bm_gpu_vendors'
        local precision : word `i' of `bm_gpu_precisions'
        display as result "`name'" as text " (`vendor', `precision' precision)"
    }
    return scalar num_devices = `bm_num_gpus'
    return local names `"`bm_gpu_names'"'
    return local vendors "`bm_gpu_vendors'"
    return local backends "`bm_gpu_backends'"
    return local precisions "`bm_gpu_precisions'"
    return local integrated "`bm_gpu_integrated'"
    return local memory "`bm_gpu_memory'"
end
