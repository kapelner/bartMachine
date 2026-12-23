* Messages, cross-validation, the search for hyperparameters, selection by cross-validation, tree counts, split probabilities, the scaled projection weights,
* the leaves, the model matrix and the diagnostics of multiclass models in real Stata, against bindings/reference (make_studies_reference.R,
* make_nodes_reference.R). Every comparison is exact, but that of the scaled weights (1e-10).
python: import sys, sfi; sys.path.insert(0, sfi.Macro.getGlobal("BM_REPO") + "/stata/tests"); import stata_helpers as h
set type double
set linesize 255

foreach kind in regression classification {
    import delimited using "$BM_REPO/bindings/reference/`kind'/data.csv", clear
    python: h.stata_options("`kind'", without=("num_trees",))
    local options `bm_test_options'
    local grid num_trees_cvs(5 10) k_cvs(2 3) k_folds(3)
    if "`kind'" == "regression" {
        local grid `grid' nu_q_cvs(3 0.9 10 0.75)
    }

    * bartMachineCV() over the grid, with verbose, and by each search
    log using "cv_`kind'.txt", text replace name(said)
    bart_machine_cv y x1 x2 group, `options' `grid' genfolds(fold) verbose nolog
    log close said
    python: h.lines_in_log("cv_`kind'.txt", "`kind'.cv")
    assert "`e(cmd)'" == "bart_machine" & e(num_trees) < . & e(num_settings) == rowsof(e(cv_stats))
    python: h.cv_equals("`kind'", "cv")
    drop fold
    foreach search in random halving bayesopt {
        bart_machine_cv y x1 x2 group, `options' `grid' search(`search') search_budget(6) genfolds(fold) nolog
        python: h.cv_equals("`kind'", "`search'")
        drop fold
    }

    * a fit with verbose; the counts by trees, the split probabilities, k_fold_cv() and var_selection_by_permute_cv()
    log using "fit_`kind'.txt", text replace name(said)
    bart_machine y x1 x2 group, `options' num_trees(10) verbose nolog
    log close said
    python: h.lines_in_log("fit_`kind'.txt", "`kind'.fit")
    get_var_props_over_chain, type(trees) splitprobs
    python: h.matrix_equals("r(importance)", "studies/`kind'.txt", "tree_shares", column="proportion")
    python: h.matrix_equals("r(importance)", "studies/`kind'.txt", "split_probs", column="split_prob")
    bartmachine_draws using concentrations, concentrations replace
    assert r(num_draws) == 101
    k_fold_cv, k_folds(5) generate(oof) genfolds(fold) nolog
    python: h.equal_to_values("oof1", "studies/`kind'.txt", "k_fold.y_hat")
    python: h.equal_to_values("fold", "studies/`kind'.txt", "k_fold.folds")
    if "`kind'" == "classification" {
        python: h.matrix_equals("r(errors)", "studies/`kind'.txt", "k_fold.brier_score", column="brier_score")
        python: h.matrix_equals("r(confusion)", "studies/`kind'.txt", "k_fold.confusion_matrix", by_columns=True)
    }
    else {
        python: h.matrix_equals("r(errors)", "studies/`kind'.txt", "k_fold.PseudoRsq", column="PseudoRsq")
    }
    var_selection_by_permute_cv, k_folds(3) num_replicates(2) num_permutations(39) num_trees(10) num_trees_final(10) threads(2) nolog
    assert inlist("`r(best_method)'", "local", "global_max", "global_se")
    python: h.matrix_equals("r(errors)", "studies/`kind'.txt", "selection.error_by_method", by_columns=True)
    if "`kind'" == "regression" {
        get_projection_weights in 1/9, regression_kludge
        python: h.matrix_equals("r(weights)", "studies/`kind'.txt", "scaled_weights", by_columns=True, tolerance=1e-10)
    }

    * the leaves of the first 9 observations and the training observations in the same leaf of tree 1; the model matrix
    node_prediction_training_data in 1/9, sample(2) same tree(1) generate(leaf)
    assert r(num_rows) == 9 & r(sample) == 2 & colsof(r(leaves)) == r(num_trees) & rowsof(r(same_leaf)) == 9
    assert leaf1 < . in 1/9
    assert leaf1 == . in 10/l
    python: h.same_leaf_equals("`kind'", sample=2, tree=1)
    dummify_data x1 x2 group, generate(d)
    assert "`r(features)'" == "x1 x2 group_blue group_green group_red" & "`: variable label d3'" == "group_blue"
    python: h.equal_to_values(["d1", "d2", "d3", "d4", "d5"], "nodes/`kind'.txt", "model_matrix")

    * R's warning about a level that the training data did not have
    replace group = "violet" in 1
    log using "new_`kind'.txt", text replace name(said)
    predict p_new, verbose
    log close said
    python: text = open("new_`kind'.txt").read(); h.check("    group_violet" in text and "These features will be ignored during prediction." in text, "the warning about a new level")
}

* ---- three classes: the diagnostics and bartMachineCV()
import delimited using "$BM_REPO/bindings/reference/multiclass/data.csv", clear
encode y, generate(class)
local options classification num_burn_in(50) num_samples(100) num_chains(2) seed(7) nolog
bart_machine class x1 x2 g, `options' num_trees(10)
log using convergence_multiclass.txt, text replace name(said)
bart_machine_convergence, num_rows(4)
log close said
python: h.lines_in_log("convergence_multiclass.txt", "multiclass.convergence_probit_independent")
quietly bart_machine_convergence, num_rows(4)
python: h.matrix_equals("r(diagnostics)", "studies/multiclass.txt", "convergence_probit_independent.rhat", column="rhat")
bart_machine_cv class x1 x2 g, `options' num_trees_cvs(5 10) k_cvs(1 2) k_folds(3)
python: h.matrix_equals("e(cv_stats)", "studies/multiclass.txt", "cv.oos_error", column="oos_error")
predict p1 p2 p3 in 1/9, pr
python: h.equal_to_values(["p1", "p2", "p3"], "studies/multiclass.txt", "cv.prediction", first=9)

* an integer response is said to be one
sysuse auto, clear
log using integer.txt, text replace name(said)
bart_machine price mpg, num_trees(5) num_burn_in(5) num_samples(10) seed(1) num_chains(1) nolog verbose
log close said
python: h.check("The response y is integer" in open("integer.txt").read(), "the message about an integer response")
