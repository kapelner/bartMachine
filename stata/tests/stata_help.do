* Every help file is valid SMCL: translate renders it as text (batch mode cannot show help), and the text keeps no SMCL directive that Stata did
* not understand (an unknown or broken {...} is printed as it is).
python: import sys, sfi; sys.path.insert(0, sfi.Macro.getGlobal("BM_REPO") + "/stata/tests"); import stata_helpers as h
local files : dir "$BM_REPO/stata" files "*.sthlp"
foreach f of local files {
    local stem = subinstr("`f'", ".sthlp", "", 1)
    copy "$BM_REPO/stata/`f'" "`stem'.smcl", replace
    translate "`stem'.smcl" "`stem'.txt", translator(smcl2txt) replace
    python: h.help_text_is_clean("`stem'.txt")
}
