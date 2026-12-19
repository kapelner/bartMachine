* bartmachine, setup with a Python that has the package bartmachine of this tree: every check passes
python: import sys, sfi; sys.path.insert(0, sfi.Macro.getGlobal("BM_REPO") + "/stata/tests"); import stata_helpers as h
log using setup.txt, text replace name(setup)
bartmachine, setup
local ok = r(ok)
local version `"`r(bartmachine_version)'"'
local python `"`r(python)'"'
log close setup
assert `ok' == 1
assert `"`version'"' != "" & `"`python'"' != ""
python: text = open("setup.txt").read(); h.check(text.count("[ok]") == 6 and "[fail]" not in text and "bartmachine is ready" in text, "every check of bartmachine, setup passes")
