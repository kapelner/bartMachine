//! Compares the declarations, which are written by hand, with the header, by compiling and running layout.c

use bartmachine_sys::*;
use std::mem::{offset_of, size_of};
use std::path::Path;
use std::process::Command;

fn size_of_field<S, F>(_: fn(&S) -> &F) -> usize {
    size_of::<F>()
}

macro_rules! fields {
    ($out:ident, $type:ident: $($name:ident)*) => {$(
        $out.push(format!("{}.{} {} {}", stringify!($type), stringify!($name), offset_of!($type, $name), size_of_field(|s: &$type| &s.$name)));
    )*};
}

#[test]
fn structs_and_functions_are_those_of_the_header() {
    let here = Path::new(env!("CARGO_MANIFEST_DIR"));
    let header = here.join("engine/c");
    if !header.join("bart.h").exists() {
        eprintln!("SKIPPED: there is no copy of the engine (a library was linked)");
        return;
    }
    let program = Path::new(env!("CARGO_TARGET_TMPDIR")).join("layout");
    // only the types matter, so the functions are left undefined
    let compiler = std::env::var("CC").unwrap_or_else(|_| "cc".into());
    let object = program.with_extension("o");
    let compiled = Command::new(&compiler)
        .args(["-std=c99", "-Werror", "-Wall", "-Wno-unused-variable", "-Wno-unused-const-variable", "-c"])
        .arg("-I")
        .arg(&header)
        .arg(here.join("tests/layout.c"))
        .arg("-o")
        .arg(&object)
        .status()
        .expect("a C compiler");
    assert!(compiled.success(), "the header has other functions than src/lib.rs");
    // the functions that layout.c names but never calls
    let header = std::fs::read_to_string(header.join("bart.h")).unwrap();
    let names: Vec<&str> = header
        .split("BART_API ")
        .skip(1)
        .filter_map(|part| part.split('(').next())
        .filter_map(|declaration| declaration.rsplit([' ', '*']).next())
        .filter(|name| name.starts_with("bart_"))
        .collect();
    assert!(names.len() >= 110, "{names:?}");
    let declarations = std::fs::read_to_string(here.join("src/lib.rs")).unwrap();
    let checked = std::fs::read_to_string(here.join("tests/layout.c")).unwrap();
    for name in &names {
        assert!(declarations.contains(&format!("pub fn {name}(")), "{name} is not declared");
        assert!(checked.contains(name), "{name} is not in layout.c");
    }
    let stubs = program.with_extension("stubs.c");
    std::fs::write(&stubs, names.iter().map(|name| format!("void {name}(void) {{}}\n")).collect::<String>()).unwrap();
    assert!(Command::new(&compiler).arg(&object).arg(&stubs).arg("-o").arg(&program).status().unwrap().success());
    let output = Command::new(&program).output().unwrap();
    let of_c = String::from_utf8(output.stdout).unwrap();

    let mut of_rust = vec![format!("bart_options {}", size_of::<bart_options>()), format!("bart_grid {}", size_of::<bart_grid>())];
    fields!(of_rust, bart_options: size classification num_trees num_burn_in num_samples alpha beta k q nu mh_prob_steps num_chains thin num_cuts
        dispersed_starts change_any_node sample_k sparse num_warm_start factor_orders use_missing_data missing_indicators s_sq_y sig_sq_est has_seed seed
        cov_prior_vec num_interaction_groups interaction_group_starts interaction_columns keep_leaf_y_avg response_transform
        quantile nonparametric_errors error_prior_nu error_prior_q error_prior_mean_scale error_prior_max_clusters error_prior_power error_prior_concentration);
    fields!(of_rust, bart_grid: num_points k q nu alpha num_trees);
    of_rust.push(format!("bart_wrapper_options {}", size_of::<bart_wrapper_options>()));
    fields!(of_rust, bart_wrapper_options: size conf_level added_weights num_added_weights binary propensity propensity_scores overlap_chisq overlap_cut
        exclude_flagged event_level num_time_points log_transform negative_binomial exposure prior_sd dispersion_prior sparse_covariates_only);
    of_rust.push(format!("bart_multiclass_options {}", size_of::<bart_multiclass_options>()));
    fields!(of_rust, bart_multiclass_options: size method class_order num_class_order reference_class gamma_variance phi_df phi_scale num_mc);
    of_rust.push(format!("bart_cv_options {}", size_of::<bart_cv_options>()));
    fields!(of_rust, bart_cv_options: size num_trees_cvs num_num_trees_cvs k_cvs num_k_cvs nu_cvs q_cvs num_nu_q_cvs alpha_cvs num_alpha_cvs num_cuts_cvs
        num_num_cuts_cvs folds num_folds search search_budget loss prob_rule cv_chain_share share_models
        sample_k_cvs num_sample_k_cvs sparse_cvs num_sparse_cvs heteroskedastic_cvs num_heteroskedastic_cvs);
    of_rust.push(format!("losses {BART_LOSS_RPS} {BART_LOSS_RMSE} {BART_LOSS_LOG_DENSITY}"));
    of_rust.push(format!(
        "cv {BART_LOSS_BRIER} {BART_LOSS_LOG} {BART_LOSS_MISCLASSIFICATION} {BART_SEARCH_GRID} {BART_SEARCH_RANDOM} {BART_SEARCH_HALVING} \
         {BART_SEARCH_BAYESOPT}"
    ));
    of_rust.push(format!("bart_extended_options {}", size_of::<bart_extended_options>()));
    fields!(of_rust, bart_extended_options: size linear_covariates num_linear_covariates random_intercepts y_upper heteroskedastic num_variance_trees ordinal_link prob_rule
        variance_prior_sd);
    of_rust.push(format!("bart_bcf_options {}", size_of::<bart_bcf_options>()));
    fields!(of_rust, bart_bcf_options: size num_effect_trees effect_alpha effect_beta effect_k propensity_scores overlap_chisq overlap_cut exclude_flagged conf_level impute);
    of_rust.push(format!("bart_check_options {}", size_of::<bart_check_options>()));
    fields!(of_rust, bart_check_options: size new_data new_y num_new_y new_exposure num_new_exposure new_y_upper num_new_y_upper new_time num_new_time new_event
        num_new_event k_folds folds_vec num_folds_vec conf_level has_seed seed num_bins statistics statistic_names num_statistics
        out_of_fold num_draws times num_times num_groups log_scale estimand model_propensity propensity num_propensity search_in
        max_depth min_size num_sign_flips coverage_level);
    of_rust.push(format!("of {BART_OF_MODEL} {BART_OF_EXTENDED} {BART_OF_MULTICLASS} {BART_OF_WRAPPER} {BART_OF_BCF}"));
    of_rust.push(format!(
        "extended {BART_KIND_LINEAR_PART} {BART_KIND_RANDOM_INTERCEPTS} {BART_KIND_ORDINAL} \
         {BART_KIND_HETEROSKEDASTIC} {BART_KIND_BCF} {BART_KIND_CENSORED} {BART_KIND_LOG_RESPONSE} {BART_KIND_QUANTILE} {BART_KIND_NONPARAMETRIC_ERRORS} {BART_TRANSFORM_NONE} {BART_TRANSFORM_LOG}"
    ));
    of_rust.push(format!(
        "tests {BART_TEST_BREUSCH_PAGAN} {BART_TEST_WHITE} {BART_TEST_BART} {BART_TEST_LJUNG_BOX} {BART_TEST_DURBIN_WATSON} {BART_TEST_BART_ORDER} \
         {BART_TEST_GROUPS} {BART_TEST_BART_GROUPS} {BART_TEST_MORANS_I} {BART_TEST_BART_COORDINATES} {BART_TEST_SHAPIRO_WILK} \
         {BART_TEST_T_TEST_MEAN_ZERO}"
    ));
    of_rust.push(format!(
        "multiclass {BART_KIND_MULTICLASS_SEQUENTIAL} {BART_KIND_MULTICLASS_PROBIT_INDEPENDENT} {BART_KIND_MULTICLASS_PROBIT} {BART_MULTICLASS_SEQUENTIAL} \
         {BART_MULTICLASS_PROBIT_INDEPENDENT} {BART_MULTICLASS_PROBIT} {BART_KIND_MULTICLASS_LOGIT} {BART_MULTICLASS_LOGIT}"
    ));
    of_rust.push(format!(
        "kinds {BART_KIND_REGRESSION} {BART_KIND_CLASSIFICATION} {BART_KIND_CAUSAL} {BART_KIND_SURVIVAL} {BART_KIND_COMPETING_RISKS} {BART_KIND_RECURRENT} \
         {BART_KIND_HURDLE} {BART_PROPENSITY_NONE} {BART_PROPENSITY_ESTIMATED} {BART_PROPENSITY_GIVEN} {BART_KIND_COUNT}"
    ));
    of_rust.push(format!("codes {BART_OK} {BART_INVALID} {BART_FAILED} {BART_INTERRUPTED} {BART_OLS} {BART_VARIANCE} {BART_OLS_DF}"));
    assert_eq!(of_c.lines().collect::<Vec<_>>(), of_rust);
}

#[test]
fn the_library_answers() {
    unsafe {
        let mut options = std::mem::zeroed::<bart_options>();
        bart_options_default(&mut options, size_of::<bart_options>());
        assert_eq!(options.size, size_of::<bart_options>());
        assert!(options.num_trees > 0 && options.sig_sq_est.is_nan() && options.cov_prior_vec.is_null());
        assert!(bart_table_new(0).is_null());
        assert!(!std::ffi::CStr::from_ptr(bart_last_error()).to_bytes().is_empty());
        assert!(!std::ffi::CStr::from_ptr(bart_version()).to_bytes().is_empty());
        bart_table_free(std::ptr::null_mut());
        bart_free(std::ptr::null_mut());
    }
}
