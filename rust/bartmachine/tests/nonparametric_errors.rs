//! Models with nonparametric errors against bindings/reference/dpm (what R gives: make_dpm_reference.R): the same files, numbers with `==`, texts line for line with
//! the build time masked

use bartmachine::*;
use std::collections::HashMap;
use std::fs;
use std::path::PathBuf;

fn reference() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../bindings/reference")
}

fn columns() -> HashMap<String, Vec<String>> {
    let text = fs::read_to_string(reference().join("wrappers/data.csv")).unwrap();
    let mut lines = text.lines().map(|line| line.split(',').map(String::from).collect::<Vec<_>>());
    let names = lines.next().unwrap();
    let rows: Vec<_> = lines.collect();
    names.into_iter().enumerate().map(|(j, name)| (name, rows.iter().map(|r| r[j].clone()).collect())).collect()
}

fn numbers(name: &str) -> Vec<f64> {
    columns()[name].iter().map(|v| v.parse().unwrap()).collect()
}

/// The first rows; x2 is missing in every seventh row, if asked for
fn table(rows: usize, missing: bool) -> Table<'static> {
    let x2: Vec<f64> = numbers("x2")[..rows].iter().enumerate().map(|(i, &v)| if missing && i % 7 == 2 { f64::NAN } else { v }).collect();
    Table::new().numbers("x1", numbers("x1")[..rows].to_vec()).unwrap().numbers("x2", x2).unwrap().factor("g", &columns()["g"][..rows]).unwrap()
}

fn small() -> Options {
    Options::new().num_trees(10).num_burn_in(50).num_samples(100).num_chains(2).seed(7).nonparametric_errors(true)
}

fn same_text(name: &str, text: &str) {
    let all = format!("\n{}", fs::read_to_string(reference().join("dpm/messages.txt")).unwrap());
    let want = all.split("\n== ").find_map(|part| part.strip_prefix(name)?.strip_prefix('\n')).unwrap();
    let mut text = text.to_string();
    if let Some(start) = text.find("built in ").map(|i| i + "built in ".len()) {
        let end = start + text[start..].find(',').unwrap(); // the time and the number of cores, which is 1 without OpenMP
        text.replace_range(start..end, "<time> secs on 2 cores");
    }
    assert_eq!(text.trim_end_matches('\n'), want.trim_end_matches('\n'), "{name}");
}

fn compare(name: &str, options: Options, parts: ExtendedOptions) {
    let text = fs::read_to_string(reference().join(format!("dpm/{name}.txt"))).unwrap();
    let want: HashMap<&str, Vec<f64>> =
        text.lines().map(|line| line.split_once(' ').unwrap()).map(|(what, v)| (what, v.split(' ').map(|v| v.parse().unwrap()).collect())).collect();
    let same = |what: &str, got: &[f64]| {
        assert_eq!(want[what].len(), got.len(), "{name} {what}");
        assert!(want[what].iter().zip(got).all(|(a, b)| a == b || (a.is_nan() && b.is_nan())), "{name} {what}");
    };
    let file = fs::read(reference().join(format!("dpm/{name}.bart"))).unwrap();
    let missing = name == "missing";
    let (all, rows, y) = (table(80, missing), table(9, missing), numbers("y"));
    let backwards: Vec<f64> = y.iter().rev().copied().collect();
    let one = options.clone().num_threads(1).bart_machine_extended(&all, &y, &parts).unwrap();
    assert!(one.to_bytes().unwrap() == file);
    let fitted = options.num_threads(2).bart_machine_extended(&all, &y, &parts).unwrap();
    let AnyModel::Extended(loaded) = from_bytes(&file).unwrap() else { panic!("not an extended model") };
    for (model, state) in [(&fitted, "fit"), (&loaded, "loaded")] {
        assert!(model.to_bytes().unwrap() == file);
        assert_eq!((model.kind(), model.has_nonparametric_errors(), model.is_heteroskedastic()), (Kind::NonparametricErrors, true, false));
        let got = model.predict(&rows, 0.95, true).unwrap();
        for what in ["mean", "lower", "upper", "draws", "prediction_lower", "prediction_upper"] {
            same(what, &got[what].values);
        }
        let got = model.predict(&rows, 0.8, false).unwrap();
        same("prediction_80_lower", &got["prediction_lower"].values);
        same("prediction_80_upper", &got["prediction_upper"].values);
        let density = model.get_error_density(None, 0.95).unwrap();
        let names: Vec<&str> = density.iter().map(|a| a.name.as_str()).collect();
        assert_eq!(names, ["grid", "density", "intervals", "density_posterior_samples", "num_clusters", "concentration"]);
        assert_eq!(density["density_posterior_samples"].values.len(), 201 * 100);
        for what in ["grid", "density", "intervals", "num_clusters", "concentration"] {
            same(&format!("density.{what}"), &density[what].values);
        }
        let density = model.get_error_density(Some(&[-1.0, -0.5, 0.0, 0.5, 1.0]), 0.8).unwrap();
        for what in ["density", "intervals", "density_posterior_samples"] {
            same(&format!("density_at.{what}"), &density[what].values);
        }
        same("sigsqs", &model.trees().unwrap().get_sigsqs().unwrap());
        if want.contains_key("beta") {
            same("beta", &model.get_linear_part().unwrap()["beta"].values);
        }
        same_text(&format!("{name}.{state}"), &model.summary().unwrap());
        let held_out = model.summary_held_out(&all, &backwards).unwrap();
        for what in ["held_out_n", "held_out_rmse", "held_out_coverage"] {
            same(&format!("errors.{what}"), &held_out.values.values[what].values);
        }
        if name == "plain" && state == "fit" {
            same_text("plain.held_out", &held_out.text);
        }
    }
    let values = fitted.summary_values().unwrap().values;
    assert!(values.get("normality_p_val").is_none());
    for what in ["sigsq_mean", "num_clusters_mean", "rmse", "rhat"] {
        same(&format!("summary.{what}"), &values[what].values);
    }
    assert!((values["zero_mean_p_val"].values[0] - want["summary.zero_mean_p_val"][0]).abs() < 1e-9); // R's own t-test
    let diagnostics = fitted.bart_machine_convergence_diagnostics(Some(&all), &ConvergenceOptions::new()).unwrap();
    same_text(&format!("{name}.convergence"), &diagnostics.text(10).unwrap());
    assert!(message(fitted.check_assumption_error_normality(&NormalityOptions::new())).contains("does not assume normal errors"));
}

#[test]
fn plain() {
    compare("plain", small(), ExtendedOptions::new());
}

#[test]
fn linear() {
    let prior = ErrorPrior::new().nu(5.0).q(0.9).mean_scale(5.0).concentration(0.7);
    compare("linear", small().error_prior(prior), ExtendedOptions::new().linear_covariates(["x2"]));
}

#[test]
fn missing() {
    compare("missing", small().use_missing_data(true).error_prior(ErrorPrior::new().max_clusters(20).power(0.0)), ExtendedOptions::new());
}

#[test]
fn mean() {
    compare("mean", small().s_sq_y(VarianceEstimate::Variance), ExtendedOptions::new());
}

fn message<T>(result: Result<T>) -> String {
    match result {
        Ok(_) => panic!("there is no error"),
        Err(e) => e.to_string(),
    }
}

#[test]
fn what_is_refused() {
    let (data, y) = (table(80, false), numbers("y"));
    let none = ExtendedOptions::new();
    let refused = |words: &str, options: Options, parts: &ExtendedOptions| {
        let said = message(options.bart_machine_extended(&data, &y, parts));
        assert!(said.contains(words), "{said}");
    };
    refused("heteroskedastic", small(), &ExtendedOptions::new().heteroskedastic(true));
    refused("random_intercepts", small(), &ExtendedOptions::new().random_intercepts("g"));
    refused("censored", small(), &ExtendedOptions::new().y_upper(y.clone()));
    refused("response_transform", small().response_transform(ResponseTransform::Log), &none);
    refused("num_warm_start", small().num_warm_start(2), &none);
    refused("above 2", small().error_prior(ErrorPrior::new().nu(2.0)), &none);
    refused("max_clusters", small().error_prior(ErrorPrior::new().max_clusters(1)), &none);
    refused("finite", small().error_prior(ErrorPrior::new().nu(f64::NAN)), &none);
    let classes: Vec<&str> = y.iter().map(|&v| if v > 1.0 { "a" } else { "b" }).collect();
    assert!(message(small().bart_machine_extended(&data, Response::classes(&classes).unwrap(), &none)).contains("numeric response"));
    let prior_only = small().nonparametric_errors(false).error_prior(ErrorPrior::new().nu(5.0));
    assert!(message(prior_only.bart_machine(&data, &y)).contains("only used with"));
    assert!(message(small().bart_machine(&data, &y)).contains("nonparametric_errors"));
    assert!(message(small().bart_machine_multiclass(&data, &columns()["g"], &MulticlassOptions::new())).contains("nonparametric_errors"));
    let load = |path: &str| match from_bytes(&fs::read(reference().join(path)).unwrap()).unwrap() {
        AnyModel::Extended(model) => model,
        _ => panic!("not an extended model"),
    };
    let (other, model) = (load("extended/heteroskedastic.bart"), load("dpm/plain.bart"));
    assert!(!other.has_nonparametric_errors());
    assert!(message(other.get_error_density(None, 0.95)).contains("not built with nonparametric_errors"));
    assert!(message(model.get_error_density(Some(&[]), 0.95)).contains("grid"));
    assert!(message(model.get_error_density(None, 1.0)).contains("conf_level"));
}
