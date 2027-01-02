* What only a native plugin has to show: it needs no Python, its models outlive what unloads a plugin, and it takes data of every kind
version 14
set seed 1
clear
set obs 200
generate double x = runiform()
generate byte g = mod(_n, 3)
label define gl 0 "low" 1 "mid"
label values g gl
generate str5 s = cond(mod(_n, 2), "odd", "even")
generate strL long_s = s + 3000 * "z" in 1/200
generate double y = 3 * x + g + rnormal() / 5
replace x = .a in 7
local small num_trees(10) num_burn_in(20) num_samples(40) num_chains(2) seed(3) threads(2) nolog

* labelled values, an unlabelled value of a labelled variable, strings and strLs are factors; .a is missing
capture bart_machine y x i.g s, `small'
assert _rc == 416
bart_machine y x i.g s long_s, use_missing_data `small'
assert "`e(features)'" != "" & strpos("`e(features)'", "g_low") & strpos("`e(features)'", "g_2") & strpos("`e(features)'", "s_odd")
predict yhat
assert yhat < .

* the user's data and sort order are as they were, and no variable is left behind
unab all : _all
assert "`all'" == "x g s long_s y yhat"

* clear all, discard and program drop _all unload a plugin: the models are still there
tempfile data
save "`data'"
foreach how in "clear all" "discard" "program drop _all" {
    use "`data'", clear
    quietly bart_machine y x i.g s long_s, use_missing_data `small' name(kept)
    `how'
    use "`data'", clear
    if "`e(model_name)'" == "" {
        * clear all and discard forget e(), not the model
        quietly bart_machine y x i.g s long_s, use_missing_data `small' name(other)
    }
    mata: st_global("e(model_name)", "kept")
    predict again
    assert again == yhat
}

* if and in; an empty selection; a variable that is gone; a name that is taken
use "`data'", clear
quietly bart_machine y x if g < 2 in 1/150, use_missing_data `small'
assert e(N) == 100
predict p1 in 1/10
count if p1 < .
assert r(N) == 10
capture bart_machine y x if x > 2 & x < 3, `small'
assert _rc == 2000
capture predict p1
assert _rc == 110
capture predict p, draws
assert _rc == 110
capture confirm variable p2
assert _rc
drop x
capture predict p3
assert _rc == 111

* many draws and a wide matrix
use "`data'", clear
quietly bart_machine y x i.g, use_missing_data num_trees(5) num_burn_in(10) num_samples(1200) num_chains(2) seed(3) threads(2) nolog
predict d, draws
confirm variable d1 d1200
egen double m = rowmean(d1-d1200)
predict p
assert reldif(m, p) < 1e-10
get_projection_weights
matrix W = r(weights)
assert rowsof(W) == 200 & colsof(W) == 200

* Stata's own abbreviation setting does not matter
set varabbrev on
capture bart_machine y nosuch, `small'
assert _rc == 111

bartmachine_drop _all
capture predict q
assert _rc == 301
