* Loads the reference model with the installed bartmachine commands and compares its 60 predictions with predictions.csv exactly.
* Run: do check_stata.do <reference folder>   (the folder is the first argument; with stata-mp -b, the log is named after that folder)
version 14
args ref
import delimited using "`ref'/predictions.csv", clear varnames(1) asdouble
keep mean
rename mean want
tempfile want
save `want'
import delimited using "`ref'/data.csv", clear varnames(1) asdouble stringcols(3)
merge 1:1 _n using `want', nogenerate
bart_machine_load using "`ref'/model.bart"
predict double got
count if got != want
display "stata equal: " cond(r(N) == 0, "TRUE", "FALSE") " " _N
if r(N) != 0 exit 9
