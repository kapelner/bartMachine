*! version 2.3.0-beta  22dec2026  bartMachine for Stata: whether predictions use a GPU
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define set_bart_machine_gpu, rclass
    version 14
    syntax [anything(name=names id="auto, off, nvidia, amd, intel or apple")]
    local bm_names `names'
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin set_gpu
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    display as text "bartmachine predicts on: " as result "`bm_gpu_status'"
    return local status "`bm_gpu_status'"
end
