* run_in_stata: python=/usr/bin/python3
* bartmachine, setup with a Python that lacks the package bartmachine (the system Python): the check fails and names the fix for that Python
python: import sys, sfi; sys.path.insert(0, sfi.Macro.getGlobal("BM_REPO") + "/stata/tests"); import stata_helpers as h
log using setup.txt, text replace name(setup)
bartmachine, setup
local ok = r(ok)
local version `"`r(bartmachine_version)'"'
local python `"`r(python)'"'
log close setup
if `ok' == 1 {
    display "this Python has bartmachine: nothing to check here"
}
else {
    assert `"`version'"' == ""
    python: text = open("setup.txt").read(); want = '"' + sfi.Macro.getLocal("python") + '" -m pip install "bartmachine=='; h.check(want in text and "externally managed" in text and "python set exec" in text and "-m venv" in text, "the failure names the pip command for that Python, a venv and python set exec")
}
