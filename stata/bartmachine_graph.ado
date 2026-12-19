*! version 2.3.0-beta  18dec2026  bartMachine for Stata: the graphs
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 16 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine_graph
    version 16
    syntax anything(name=kind id="kind of graph") [if] [in] [, *]
    * The observations: those of if and in; without them, the estimation sample if the model was fitted in this session
    marksample touse, novarlist
    if `"`if'`in'"' == "" & "`e(has_esample)'" == "1" {
        quietly replace `touse' = 0 if !e(sample)
    }
    local bm_touse `touse'
    local bm_model `"`e(model_name)'"'
    local bm_kind `kind'
    local bm_options `"`options'"'
    local bm_clevel = c(level)
    * First Python computes the figure from the model and the data in memory
    * The work is done by bartmachine_stata.py, which was installed beside this file: its folder is put on the Python
    * path (sys.path), and its function sets the local macro bm_rc and the other bm_ macros used below. (Never run in Stata.)
    local bm_rc 198
    quietly findfile bartmachine_stata.py
    local bm_pyfile `"`r(fn)'"'
    python: import sys, os, sfi
    python: sys.path.insert(0, os.path.dirname(os.path.abspath(sfi.Macro.getLocal("bm_pyfile"))))
    python: import bartmachine_stata
    python: bartmachine_stata.run("graph")
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }

    * Then the data are set aside, Python fills the empty dataset with the numbers of the figure and gives the graph
    * commands in bm_cmd1, bm_cmd2, ..., which are run here; restore (also after an error) brings the data back
    preserve
    quietly drop _all
    local bm_rc 198
    python: bartmachine_stata.run("graph_data")
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    forvalues i = 1/`bm_num_commands' {
        `bm_cmd`i''
    }
    restore
end
