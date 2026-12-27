* Convergence diagnostics, the early stop of the permutation test, the linearity test, the nodes and the projection weights in real Stata,
* against bindings/reference (make_convergence_reference.R, make_nodes_reference.R). Every comparison is exact.
python: import sys, sfi; sys.path.insert(0, sfi.Macro.getGlobal("BM_REPO") + "/stata/tests"); import stata_helpers as h
set type double
set linesize 255

import delimited using "$BM_REPO/bindings/reference/regression/data.csv", clear
python: h.stata_options("regression")
bart_machine y x1 x2 group, `bm_test_options' keep_leaf_y_avg threads(2) nolog

* R's bart_machine_convergence_diagnostics() and its print()
log using convergence.txt, text replace name(conv)
bart_machine_convergence
log close conv
python: h.text_in_log("convergence.txt", "regression/convergence_fit.txt", "bartMachine convergence diagnostics")
* log close clears r()
quietly bart_machine_convergence
python: h.scalar_equals("r(max_rhat)", "regression/convergence_fit_values.txt", "max_rhat")
python: h.matrix_equals("r(diagnostics)", "regression/convergence_fit_values.txt", "rhat", column="rhat")
python: h.matrix_equals("r(diagnostics)", "regression/convergence_fit_values.txt", "geweke_z_max", column="geweke_z_max")
log using convergence_rows.txt, text replace name(conv)
bart_machine_convergence, rows(5 1 60 22 37) rhat_threshold(1.05) geweke_frac1(0.2) geweke_frac2(0.4) geweke_z_threshold(1) max_rows_shown(1) threads(1)
log close conv
python: h.text_in_log("convergence_rows.txt", "regression/convergence_rows.txt", "bartMachine convergence diagnostics")

* cov_importance_test(covariates = "x2", num_permutations = 19, stop_alpha = 0.2)
cov_importance_test x2, num_permutations(19) stop_alpha(0.2)
python: h.scalar_equals("r(p)", "nodes/regression.txt", "permutation.p_value")
python: h.matrix_equals("r(permuted)", "nodes/regression.txt", "permutation.permuted_fits")

* extract_raw_node_data(g = 1) and (g = 40), get_projection_weights() at the first 9 observations
foreach g in 1 40 {
    extract_raw_node_data, g(`g')
    assert r(with_data) == 1
    foreach column in tree node depth is_leaf left split_feature split_value missing_right leaf_value num_records y_avg posterior_mean posterior_variance {
        python: h.matrix_equals("r(nodes)", "nodes/regression.txt", "nodes_`g'.`column'", column="`column'")
    }
}
get_projection_weights in 1/9
assert r(num_rows) == 9
python: h.matrix_equals("r(weights)", "nodes/regression.txt", "projection_weights", by_columns=True)

* the loaded model: no training data
bart_machine_save using diag_model, replace
bart_machine_load using diag_model, name(loaded)
log using convergence_loaded.txt, text replace name(conv)
bart_machine_convergence
log close conv
python: h.text_in_log("convergence_loaded.txt", "regression/convergence_loaded.txt", "bartMachine convergence diagnostics")
extract_raw_node_data, g(40)
assert r(with_data) == 0

* linearity_test() of end_time of wrappers/data.csv on x1, x2, g
import delimited using "$BM_REPO/bindings/reference/wrappers/data.csv", clear
bart_machine end_time x1 x2 g, num_trees(10) num_burn_in(50) num_samples(100) num_chains(2) seed(11) nolog
linearity_test, num_permutations(19) stop_alpha(0.2) threads(2)
assert r(num_permutations) < 19
python: h.scalar_equals("r(p)", "nodes/linearity.txt", "permutation.p_value")
python: h.scalar_equals("r(fit)", "nodes/linearity.txt", "permutation.fit")
python: h.matrix_equals("r(permuted)", "nodes/linearity.txt", "permutation.permuted_fits")
