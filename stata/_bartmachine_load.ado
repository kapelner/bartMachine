*! version 2.3.0-beta  22dec2026  bartMachine for Stata: loads the plugin
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define _bartmachine_load
    version 14
    local wanted "2.3.0-beta"
    capture plugin call _bartmachine_plugin, version "`wanted'"
    if _rc == 199 {
        * not loaded, or unloaded by clear all or discard: running its ado file loads it. It keeps its models as long as Stata runs.
        capture _bartmachine_plugin
        capture plugin call _bartmachine_plugin, version "`wanted'"
    }
    if _rc == 498 {
        plugin call _bartmachine_plugin, version "`wanted'"
    }
    if _rc {
        display as error "the plugin of bartmachine for this computer (`c(os)', `c(machine_type)') is not installed or could not be loaded."
        display as error "It exists for Windows and Linux (64-bit x86-64) and for macOS (Apple Silicon and Intel), Stata 14.1 or later."
        display as error "Install the package again with net install; {help bartmachine##install:help bartmachine} says more."
        exit 601
    }
end
