#!/usr/bin/env python3
"""Ctrl+C must stop every call from R into C++ that can take long. Every routine exported in rcpp_bart.cpp is listed here, either with the functions in
which its time goes, which must look for interrupts, or with the reason why it is always fast. A new routine must be added."""
import re
import sys
from pathlib import Path

SRC = Path(__file__).resolve().parent.parent / "R" / "src"
LOOKS = r"check_for_interrupt|parallel_blocks|run_jobs|run_builds|run_chains|build_together"

LONG = {
    "bart_independence_cpp": ["durbin_watson", "group_test", "morans_i"],
    "bart_build_cpp": ["build_model", "Predictors::Predictors"],
    "bart_background_start_cpp": ["Predictors::Predictors"],
    "bart_build_augmented_cpp": ["build_model", "Predictors::Predictors"],
    "bart_augmented_posterior_cpp": ["predict"],
    "bart_mixture_intervals_cpp": ["mixture_intervals"],
    "bart_error_intervals_cpp": ["error_mixture_intervals"],
    "bart_error_density_cpp": ["error_density"],
    "bart_normal_scores_cpp": ["normal_scores"],
    "bart_error_scores_cpp": ["error_mixture_scores"],
    "bart_count_scores_cpp": ["count_scores"],
    "bart_hurdle_scores_cpp": ["predict", "hurdle_scores"],
    "bart_held_out_cpp": ["held_out", "build_soft_model"],
    "bart_multiclass_held_out_cpp": ["build_multinomial", "build_logit", "build_sequential", "multiclass_probabilities"],
    "bart_held_out_counts_cpp": ["build_count", "predict", "count_at", "count_scores", "count_replicates"],
    "bart_held_out_hurdle_cpp": ["build_model", "predict", "hurdle_scores", "hurdle_at"],
    "bart_held_out_survival_cpp": ["build_model", "expand_survival", "predict", "curves_of_block"],
    "bart_normal_replicates_cpp": ["normal_replicates"],
    "bart_error_replicates_cpp": ["error_mixture_replicates"],
    "bart_count_replicates_cpp": ["count_replicates"],
    "bart_column_statistics_cpp": ["statistic_of_columns"],
    "bart_survival_checks_cpp": ["survival_areas", "survival_brier"],
    "bart_causal_checks_cpp": ["covariate_balance", "confounder_benchmarks"],
    "bart_error_regions_cpp": ["error_regions"],
    "bart_dissimilarity_cpp": ["dissimilarity"],
    "bart_treatment_effects_cpp": ["predict"],
    "bart_posterior_cpp": ["predict", "ForestView::validate"],
    "bart_posterior_mean_cpp": ["predict"],
    "bart_average_prediction_cpp": ["average_prediction"],
    "bart_soft_build_cpp": ["build_soft_model"],
    "bart_soft_posterior_cpp": ["predict_soft", "SoftForest::validate"],
    "bart_intervals_of_draws_cpp": ["credible_intervals", "prediction_intervals"],
    "bart_summarize_draws_cpp": ["summarize_draws"],
    "bart_unreliable_means_cpp": ["count_unreliable_means"],
    "bart_draws_mean_cpp": ["bart_draws_mean_cpp"],
    "bart_response_means_cpp": ["bart_response_means_cpp"],
    "bart_credible_intervals_cpp": ["credible_intervals", "encode_rows", "on_gpu"],
    "bart_prediction_intervals_cpp": ["prediction_intervals"],
    "bart_partial_dependence_cpp": ["partial_dependence"],
    "bart_count_splits_cpp": ["count_splits"],
    "bart_inclusion_shares_cpp": ["count_splits"],
    "bart_count_interactions_cpp": ["count_interactions"],
    "bart_tree_shapes_cpp": ["tree_shapes"],
    "bart_find_leaves_cpp": ["bart_find_leaves_cpp"],
    "bart_same_leaf_cpp": ["same_leaf_of"],
    "bart_nodes_cpp": ["describe_sample"],
    "bart_projection_weights_cpp": ["projection_weights"],
    "bart_acceptances_cpp": ["bart_acceptances_cpp"],
    "bart_interaction_summary_cpp": ["summarize_interactions"],
    "bart_model_matrix_cpp": ["model_matrix"],
    "bart_convergence_cpp": ["effective_size"],
    "bart_background_convergence_cpp": ["Watch::convergence"],
    "bart_prior_variance_cpp": ["LeastSquares::add"],
    "bart_ols_residuals_cpp": ["LeastSquares::add"],
    "bart_largest_residual_cpp": ["LeastSquares::add"],
    "bart_ols_leverages_cpp": ["LeastSquares::add", "LeastSquares::leverages"],
    "bart_replicates_cpp": ["replicates"],
    "bart_replicate_inclusion_cpp": ["replicate_inclusion"],
    "bart_replicate_interactions_cpp": ["replicate_interactions"],
    "bart_rmse_by_num_trees_cpp": ["rmse_by_num_trees"],
    "bart_permuted_inclusion_cpp": ["permuted_inclusion_proportions"],
    "bart_permuted_fit_cpp": ["permuted_fit"],
    "bart_cross_validate_cpp": ["cross_validate"],
    "bart_search_hyperparameters_cpp": ["cross_validate", "next_candidates"],
    "bart_cross_validate_selection_cpp": ["cross_validate_selection"],
    "bart_select_variables_cpp": ["select_variables"],
    "bart_reduce_cpp": ["reduce_matrix"],
    "bart_multiclass_build_cpp": ["build_multinomial", "build_logit", "build_sequential"],
    "bart_multiclass_probabilities_cpp": ["multinomial_probabilities", "multiclass_probabilities"],
    "bart_multiclass_intervals_cpp": ["credible_intervals"],
    "bart_multiclass_cross_validate_cpp": ["build_multinomial", "build_logit", "build_sequential", "multiclass_probabilities"],
    "bart_multiclass_permuted_losses_cpp": ["build_multinomial", "build_logit", "build_sequential", "multiclass_probabilities"],
    "bart_multiclass_partial_dependence_cpp": ["multiclass_probabilities"],
    "bart_ordinal_cross_validate_cpp": ["ordinal_cross_validate"],
    "bart_ordinal_search_cpp": ["ordinal_cross_validate", "next_candidates"],
    "bart_ordinal_replicate_inclusion_cpp": ["inclusion_of_builds"],
    "bart_ordinal_replicate_interactions_cpp": ["ordinal_replicate_interactions"],
    "bart_ordinal_permuted_inclusion_cpp": ["inclusion_of_builds"],
    "bart_ordinal_permuted_losses_cpp": ["ordinal_permuted_losses"],
    "bart_ordinal_cross_validate_selection_cpp": ["ordinal_cross_validate_selection", "folds_of"],
    "bart_ordinal_partial_dependence_cpp": ["predict"],
    "bart_causal_fit_cpp": ["build_model", "summarize_rows", "predict"],
    "bart_causal_effects_cpp": ["predict", "summarize_rows"],
    "bart_events_fit_cpp": ["build_model", "expand_survival"],
    "bart_event_curves_cpp": ["predict", "curves_of_block"],
    "bart_hazard_ratio_cpp": ["predict", "curves_of_block", "summarize_rows"],
    "bart_recurrent_fit_cpp": ["build_model", "expand_recurrent"],
    "bart_recurrent_predict_cpp": ["predict", "expand_recurrent", "summarize_rows", "running_sums"],
    "bart_hurdle_fit_cpp": ["build_model"],
    "bart_count_fit_cpp": ["build_count"],
    "bart_count_predict_cpp": ["predict", "summarize_rows", "count_at"],
    "bart_summarize_rows_cpp": ["summarize_rows"],
    "bart_hurdle_predict_cpp": ["predict", "hurdle_draws", "summarize_rows", "hurdle_at"],
    "bart_forest_arrays_cpp": ["read_tree_codes", "ForestView::validate"],
    "bart_compact_forest_cpp": ["read_tree_codes", "ForestView::validate", "write_tree_codes"],
    "bart_causal_bcf_cpp": ["predict", "summarize_rows"],
    "bart_bcf_causal_effects_cpp": ["predict", "summarize_rows"],
    "bart_aft_curves_cpp": ["aft_curves"],
    "bart_model_save_cpp": ["read_tree_codes", "ForestView::validate", "write_tree_codes"],
    "bart_model_load_cpp": ["read_tree_codes", "ForestView::validate", "write_tree_codes"],
}
FAST = {
    "bart_unreliable_means_warning_cpp": "writes a sentence",
    "bart_log_response_cpp": "one pass over the response",
    "bart_exp_cpp": "one pass over the ends of intervals or the response",
    "bart_errors_cpp": "one pass over the responses",
    "bart_noise_range_cpp": "a sort of at most 50 numbers",
    "bart_quantile_errors_cpp": "two passes over the responses, and one quantile of them",
    "bart_heteroskedasticity_cpp": "one least-squares fit of n rows and p + 1 columns (QR), and one of 3 columns",
    "bart_probability_calibration_cpp": "sorts the probabilities, and two passes over them",
    "bart_coverage_by_prediction_cpp": "sorts the records, and a pass over them",
    "bart_integral_transforms_cpp": "sorts the records, and a few passes over them",
    "bart_log_score_cpp": "two passes over the log densities",
    "bart_predictive_check_cpp": "two quantiles of the replicated statistics",
    "bart_some_draws_cpp": "copies some columns of a matrix",
    "bart_times_to_check_cpp": "sorts the times",
    "bart_discrete_survival_cpp": "a few passes over the predicted survival",
    "bart_outside_range_cpp": "two passes over the data",
    "bart_multiclass_errors_cpp": "one pass over the probabilities",
    "bart_ordinal_errors_cpp": "a few passes over the probabilities",
    "bart_random_folds_cpp": "one pass over the records",
    "bart_settings_cpp": "checks of a few numbers",
    "bart_linear_part_cpp": "one pass over the kept draws of the linear part",
    "bart_cutpoints_cpp": "one pass over the kept draws of the cutpoints",
    "bart_sigsq_prior_quantiles_cpp": "a quantile per point of a grid",
    "bart_fresh_id_cpp": "two random numbers",
    "bart_unpacked_trees_cpp": "forgets a few vectors, or counts them",
    "bart_kernels_cpp": "a list of three names",
    "bart_background_bcf_cpp": "copies the data; the models are fitted on a thread of their own",
    "bart_background_cv_cpp": "copies the data; the models are fitted on a thread of their own",
    "bart_background_status_cpp": "copies a few numbers",
    "bart_sampling_error_cpp": "adds up the draws of at most 50 rows",
    "bart_background_draws_cpp": "copies a few numbers per iteration",
    "bart_background_stop_cpp": "sets a flag",
    "bart_background_result_cpp": "converts a finished model, as every build does after its sampling",
    "bart_background_forget_cpp": "waits for the chains to notice that they are given up, about 0.1 seconds",
    "bart_build_info_cpp": "a list of constants",
    "bart_set_gpu_cpp": "stores the choice",
    "bart_gpu_status_cpp": "looks for the GPUs, once",
    "bart_gpu_devices_cpp": "looks for the GPUs, once",
}


def bodies(text, name):
    """The bodies of all definitions of a function"""
    for m in re.finditer(r"^[\w:<>,&*\s]*?\b" + re.escape(name) + r"\((?=[^;{]*\)[^;{}]*\{)", text, re.M):
        start = text.index("{", m.end())
        depth, at = 0, start
        while True:
            depth += {"{": 1, "}": -1}.get(text[at], 0)
            at += 1
            if depth == 0:
                break
        yield text[start:at]


def main():
    code = {p: re.sub(r"//[^\n]*", "", p.read_text()) for p in sorted(SRC.glob("*.cpp")) if p.name != "RcppExports.cpp"}
    everything = "\n".join(code.values())
    exported = set()
    for p in SRC.glob("*.cpp"):
        exported |= set(re.findall(r"\[\[Rcpp::export\]\]\s*\n[\w:<>]+ (bart_\w+_cpp)\(", p.read_text()))
    problems = [f"{name} is exported but not listed in {Path(__file__).name}: look for interrupts in its loops, or say why it is fast"
                for name in sorted(exported - set(LONG) - set(FAST))]
    problems += [f"{name} is listed but not exported" for name in sorted((set(LONG) | set(FAST)) - exported)]
    for name, functions in LONG.items():
        for function in functions:
            found = list(bodies(everything, function))
            if not found:
                problems.append(f"{name}: cannot find {function}")
            elif not any(re.search(LOOKS, body) for body in found):
                problems.append(f"{name}: {function} does not look for interrupts")
    if "Rcpp::checkUserInterrupt" not in everything or "bart::interrupt_check =" not in everything:
        problems.append("R's check for Ctrl+C is not set")
    for problem in problems:
        print(problem)
    print(f"check_interrupts: {len(LONG)} routines stop, {len(FAST)} are fast" if not problems else "check_interrupts: FAILED")
    return 1 if problems else 0


if __name__ == "__main__":
    sys.exit(main())
