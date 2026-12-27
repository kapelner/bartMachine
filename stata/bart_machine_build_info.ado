*! version 2.3.0-beta  22dec2026  bartMachine for Stata: whether the installation works, and how the engine was compiled
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bart_machine_build_info, rclass
    version 14
    syntax
    * Each check of the installation on a line, then how the engine was compiled. It installs nothing.
    return scalar ok = 0
    display as text _newline "bartmachine setup check"
    display as text "  [ok]   Stata `c(stata_version)' (14.1 or later is needed) on `c(os)', `c(machine_type)'"
    capture noisily _bartmachine_run load
    if _rc {
        display as error "  [fail] the plugin of bartmachine does not load"
        exit
    }
    display as text "  [ok]   the plugin loads, and is of the version of these commands"
    plugin call _bartmachine_plugin, begin setup
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    return local bartmachine_version "`bm_setup_version'"
    return local engine_version "`bm_setup_engine'"
    return local compiler "`bm_setup_compiler'"
    return local openmp "`bm_setup_openmp'"
    return local kernels "`bm_setup_kernels'"
    if "`bm_rc'" != "0" {
        display as error "  [fail] a tiny fit does not work. Please report it, with the output of -about-, at"
        display as error "         https://github.com/kapelner/bartMachine/issues"
        exit
    }
    display as text "  [ok]   a tiny fit works (bartmachine `bm_setup_version', engine `bm_setup_engine')"
    display as text "Everything is in place: bartmachine is ready."
    display as text "The engine: compiler " as result "`bm_setup_compiler'" as text ", OpenMP " as result "`bm_setup_openmp'" as text ", kernels " as result "`bm_setup_kernels'"
    return scalar ok = 1
end
