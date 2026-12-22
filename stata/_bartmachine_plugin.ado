*! version 2.3.0-beta  22dec2026  bartMachine for Stata: the plugin
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
* bartmachine.plugin holds the engine; net install takes the one of this computer (bartmachine.pkg). The program is defined when this file is run.
program _bartmachine_plugin, plugin using("bartmachine.plugin")
