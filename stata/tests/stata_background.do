* The option nowait of every command that builds a model, in real Stata: bart_machine_wait posts in e() and shows what the command itself does, and the model has the same bytes
python: import sys, sfi; sys.path.insert(0, sfi.Macro.getGlobal("BM_REPO") + "/stata/tests"); import stata_helpers as h

* ---- data for every kind
sysuse auto, clear
set seed 1
generate treated = runiform() < 0.3 + 0.4 * foreign
generate time = 1 + int(4 * runiform())
generate event = runiform() < 0.7
generate cause = int(3 * runiform())
generate repairs = cond(runiform() < 0.4, 0, exp(rnormal(mpg / 20, 0.3)))
generate claims = rpoisson(exp(mpg / 20 - 1))
generate quality = cond(mpg < 18, 1, cond(mpg < 24, 2, 3))
generate subject = ceil(_n / 2)
generate visit = cond(mod(_n, 2) == 1, 1, 3)
generate again = mod(_n, 2) == 1 & mod(_n, 3) != 0
bysort subject (visit): generate age = weight[1]
tempfile whole
save "`whole'"

local small num_trees(8) num_burn_in(20) num_samples(40) num_chains(2) seed(3) threads($BM_THREADS) nolog name(one)
local cv num_trees_cvs(4 8) k_cvs(1 2) k_folds(2)
local small_cv num_burn_in(20) num_samples(40) num_chains(2) seed(3) threads($BM_THREADS) nolog name(one)
local run1 bart_machine price mpg weight i.foreign, `small'
local run2 bart_machine foreign mpg weight, classification `small'
local run3 bart_machine price mpg weight, heteroskedastic num_variance_trees(5) `small'
local run4 bart_machine quality weight length, ordinal `small'
local run5 bart_machine quality weight length, classification `small'
local run6 bart_machine quality weight length, classification multiclass_method(sequential) `small'
local run7 bart_machine_causal price treated mpg weight, `small'
local run8 bart_machine_bcf price treated mpg weight, num_effect_trees(5) `small'
local run9 bart_machine_survival time event mpg i.foreign, `small'
local run10 bart_machine_competing_risks time cause mpg i.foreign, `small'
local run11 bart_machine_recurrent visit again age, id(subject) `small'
local run12 bart_machine_hurdle repairs mpg weight, `small'
local run13 bart_machine_count claims mpg weight, family(negative_binomial) `small'
local run14 bart_machine_cv price mpg weight i.foreign, `cv' `small_cv'
local run15 bart_machine_cv price mpg weight, `cv' search(random) search_budget(3) `small_cv'
local run16 bart_machine_cv foreign mpg weight, `cv' classification `small_cv'
local run17 bart_machine_cv quality weight length, `cv' ordinal `small_cv'
local run18 bart_machine_cv quality weight length, `cv' classification `small_cv'
local run19 bart_machine_cv price mpg weight, `cv' heteroskedastic_cvs(0 1) num_variance_trees(5) `small_cv'

forvalues i = 1/19 {
    use "`whole'", clear
    log using waited.txt, text replace name(shown)
    `run`i''
    log close shown
    python: h.keep_estimates("`i'")
    bart_machine_save using waited, replace
    `run`i'' nowait
    assert "`e(cmd)'" == ""
    * the data may go
    clear
    log using built.txt, text replace name(shown)
    bart_machine_wait, name(one)
    log close shown
    python: h.same_estimates("`i'", "bart_machine_wait , name(one)")
    python: h.same_text("waited.txt", "built.txt")
    bart_machine_save using built, replace
    python: h.check(open("built.bart", "rb").read() == open("waited.bart", "rb").read(), "the model file is the same")
    bart_machine_progress, name(one)
    assert r(done) == 1 & r(progress) == 1 & r(num_samples_completed) == 40 & rowsof(r(iterations)) == 2
    if inlist(`i', 6, 7, 8, 10, 12) {
        assert colsof(r(iterations)) == 2 & colsof(r(num_iterations)) == 2 & `"`r(models)'"' != ""
    }
    else {
        assert colsof(r(iterations)) == 1 & r(num_iterations) == 40 & `"`r(models)'"' == ""
    }
    if `i' <= 4 {
        assert rowsof(r(convergence)) == cond(`i' == 1, 2, 1) & colsof(r(convergence)) == 3 & r(convergence_num_chains) == 2
        assert (r(sampling_error) < .) == (`i' != 4)
    }
    else {
        assert r(convergence_num_rows) == . & r(sampling_error) == .
    }
    assert (r(cross_validated) == 1) == (`i' >= 14)
    * what follows a model follows this one
    use "`whole'", clear
    if inlist(`i', 1, 14) {
        predict yhat
        assert yhat < .
        k_fold_cv, k_folds(2) seed(1) threads($BM_THREADS) nolog
    }
    if `i' == 7 {
        predict effect, cate
        assert effect < .
        check_causal_assumptions, noplot nolog threads($BM_THREADS)
        assert r(N) == _N
    }
    if `i' == 9 {
        predict months, rmst
        assert months < .
        check_survival_predictions, k_folds(2) seed(1) noplot nolog threads($BM_THREADS)
    }
}
bartmachine_drop _all

* ---- stopped early, and too early
use "`whole'", clear
local long num_trees(8) num_burn_in(20) num_samples(2000000) num_chains(1) seed(3) threads($BM_THREADS)
bart_machine_competing_risks time cause mpg weight, `long' name(early) nowait
local got 0
while `got' < 5 {
    sleep 50
    bart_machine_progress, name(early) noconvergence
    local got = r(num_samples_completed)
}
assert r(done) == 0 & r(progress) > 0 & r(progress) < 1 & "`r(models)'" == "event_1 event_2"
bart_machine_stop, name(early)
bart_machine_wait, name(early)
assert e(num_samples) >= 5 & e(num_samples) < 2000000 & "`e(cmd)'" == "bart_machine_competing_risks"
bart_machine_cv price mpg weight, `cv' num_samples(2000000) num_chains(1) seed(3) threads($BM_THREADS) name(early) nowait verbose
bart_machine_stop, name(early)
capture noisily bart_machine_wait, name(early)
assert _rc == 198
bart_machine_causal price treated mpg weight, num_burn_in(2000000) num_samples(10) name(early) nowait
bart_machine_stop, name(early)
capture noisily bart_machine_wait, name(early)
assert _rc == 198
* the options that make variables, and a name that nothing has
capture noisily bart_machine_causal price treated mpg weight, generate(g) nowait
assert _rc == 198
capture noisily bart_machine_cv price mpg weight, genfolds(g) nowait
assert _rc == 198
capture noisily bart_machine_wait, name(nothing)
assert _rc == 301
bartmachine_drop _all
