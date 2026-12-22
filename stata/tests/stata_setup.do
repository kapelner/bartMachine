* bart_machine_build_info: the plugin that net install chose for this computer loads and works
python: import sys, sfi; sys.path.insert(0, sfi.Macro.getGlobal("BM_REPO") + "/stata/tests"); import stata_helpers as h
log using setup.txt, text replace name(setup)
bart_machine_build_info
local ok = r(ok)
local version `"`r(bartmachine_version)'"'
local engine `"`r(engine_version)'"'
log close setup
assert `ok' == 1
assert `"`version'"' != "" & `"`engine'"' != ""
python: text = open("setup.txt").read(); h.check(text.count("[ok]") == 3 and "[fail]" not in text and "bartmachine is ready" in text, "every check of bart_machine_build_info passes")
