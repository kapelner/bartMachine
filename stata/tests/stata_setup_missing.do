* Without its plugin (an installation that went wrong, or a computer for which there is none) every command stops with r(601) and says what to do
python: import sys, sfi; sys.path.insert(0, sfi.Macro.getGlobal("BM_REPO") + "/stata/tests"); import stata_helpers as h
quietly findfile bartmachine.plugin
erase `"`r(fn)'"'
log using setup.txt, text replace name(setup)
bart_machine_build_info
local ok = r(ok)
sysuse auto, clear
capture noisily bart_machine price mpg
local rc = _rc
log close setup
assert `ok' == 0 & `rc' == 601
python: text = open("setup.txt").read(); h.check("[fail]" in text and "is not installed or could not be loaded" in text and "net install" in text, "the failure says that the plugin is missing and names net install")
