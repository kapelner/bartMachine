//! Every figure once, in its three forms

use bartmachine::{plot, CountType, Figure, Model, Options, Selection, Table};

const N: usize = 80;

fn check(name: &str, figure: Figure) {
    let json = figure.to_json().unwrap();
    assert!(json.starts_with("{\"panels\"") && json.ends_with('}') && json.contains("\"layers\""), "{name}: {}", &json[..json.len().min(80)]);
    let pixels = figure.render(400, 300, 1.0).unwrap();
    assert_eq!(pixels.len(), 400 * 300 * 4, "{name}");
    // not one color only, and opaque
    assert!(pixels.chunks(4).any(|p| p[..3] != pixels[..3]) && pixels.chunks(4).all(|p| p[3] == 255), "{name}");
    assert_ne!(figure.render(400, 300, 2.0).unwrap(), pixels, "{name}");
    let png = figure.png(400, 300, 1.0).unwrap();
    assert_eq!(&png[..8], b"\x89PNG\r\n\x1a\n", "{name}");
    assert!(png == plot::png_of(&pixels, 400, 300).unwrap(), "{name}");
    assert!(figure.render(0, 300, 1.0).is_err(), "{name}");
    #[cfg(feature = "image")]
    {
        let image = figure.to_image(400, 300, 1.0).unwrap();
        assert_eq!((image.width(), image.height(), image.as_raw()), (400, 300, &pixels), "{name}");
    }
}

#[test]
fn every_figure() {
    let x1: Vec<f64> = (1..=N).map(|i| (i as f64 * 0.6180339887).fract()).collect();
    let x2: Vec<f64> = (1..=N).map(|i| (i as f64 * 0.7548776662).fract()).collect();
    let y: Vec<f64> = (0..N).map(|i| 5.0 * x1[i] + (i as f64 * 0.3247179572).fract() - 0.5).collect();
    let table = Table::new().numbers("x1", &x1).unwrap().numbers("x2", &x2).unwrap();
    let options = Options::new().num_trees(10).num_burn_in(40).num_samples(60).num_chains(2).seed(1).num_threads(1);
    let model = options.bart_machine(&table, &y).unwrap();

    let fitted = model.predict(&table).unwrap();
    let residuals: Vec<f64> = y.iter().zip(&fitted).map(|(y, f)| y - f).collect();
    check("qq", plot::check_assumption_error_normality(&residuals).unwrap());
    check("residuals vs fitted", plot::check_assumption_homoskedasticity(&fitted, &residuals, plot::Against::Fitted).unwrap());
    check("residuals vs response", plot::check_assumption_homoskedasticity(&y, &residuals, plot::Against::Response).unwrap());
    let (w, p) = plot::shapiro_wilk(&residuals).unwrap();
    assert!(w > 0.5 && w <= 1.0 && (0.0..=1.0).contains(&p));
    assert!(plot::shapiro_wilk(&[1.0, 2.0]).is_err());

    let plots = model.plot_convergence_diagnostics(&[]).unwrap();
    check("sigsqs", plots.sigsqs.unwrap());
    check("mh_acceptance", plots.mh_acceptance.unwrap());
    check("num_nodes", plots.num_nodes.unwrap());
    check("tree_depths", plots.tree_depths.unwrap());
    assert!(model.plot_convergence_diagnostics(&["depths"]).unwrap_err().to_string().contains("there is no plot"));
    let labels: Vec<&str> = y.iter().map(|&v| if v > y[0] { "a" } else { "b" }).collect();
    let classifier = options.bart_machine(&table, bartmachine::Response::classes(&labels).unwrap()).unwrap();
    let plots = classifier.plot_convergence_diagnostics(&[]).unwrap();
    assert!(plots.sigsqs.is_none() && plots.mh_acceptance.is_some());
    check("histogram of sigma^2", model.plot_sigsqs_histogram(0.95, false).unwrap());
    check("histogram of sigma", model.plot_sigsqs_histogram(0.95, true).unwrap());
    // the record of the sampler: 40 + 60 / 2 iterations of 2 chains
    assert_eq!((model.num_iterations(), model.num_chains(), model.num_burn_in()), (70, 2, 40));
    let record = model.sigsq_record().unwrap();
    assert_eq!((record.num_rows(), record.num_columns()), (71, 2));
    // draw j of a chain is kept in iteration num_burn_in + j (from 0, without thinning): the last iteration is run and never kept
    let kept = model.get_sigsqs().unwrap();
    assert!((0..2).all(|chain| (0..30).all(|j| kept[30 * chain + j] == record[(40 + j, chain)])));
    let accepted = model.acceptance_record().unwrap();
    assert!(accepted.as_slice().iter().all(|a| (0.0..=1.0).contains(a)) && accepted[(0, 1)] == 0.0);
    let (depths, nodes) = model.tree_shapes().unwrap();
    assert_eq!((depths.num_rows(), depths.num_columns()), (60, 10));
    assert!(depths.as_slice().iter().zip(nodes.as_slice()).all(|(&d, &n)| d >= 0 && n >= 1 && n % 2 == 1 && n >= 2 * d + 1));
    // a loaded model has no record
    let loaded = Model::from_bytes(&model.to_bytes().unwrap()).unwrap();
    assert_eq!(loaded.num_iterations(), 0);
    assert!(loaded.sigsq_record().is_err());
    for asked in [&[][..], &["sigsqs"], &["num_nodes", "mh_acceptance"]] {
        assert!(loaded.plot_convergence_diagnostics(asked).is_err(), "{asked:?}");
    }
    let plots = loaded.plot_convergence_diagnostics(&["num_nodes", "tree_depths"]).unwrap();
    assert!(plots.sigsqs.is_none() && plots.mh_acceptance.is_none());
    check("nodes of a loaded model", plots.num_nodes.unwrap());
    check("depths of a loaded model", plots.tree_depths.unwrap());

    check("y", plot::plot_y_vs_yhat(&y, &fitted, None, 0.95, true).unwrap());
    let credible = model.calc_credible_intervals(&table, 0.9).unwrap();
    check("y, credible", plot::plot_y_vs_yhat(&y, &fitted, Some((&credible, plot::Intervals::Credible)), 0.9, true).unwrap());
    let future = model.calc_prediction_intervals(&table, 0.9, None).unwrap();
    check("y, prediction", plot::plot_y_vs_yhat(&y, &fitted, Some((&future, plot::Intervals::Prediction)), 0.9, false).unwrap());
    assert!(plot::plot_y_vs_yhat(&y, &fitted[1..], None, 0.95, true).is_err());

    let inclusion = options.investigate_var_importance(&table, &y, 3, options.num_trees, CountType::Splits).unwrap();
    assert_eq!((inclusion.features.as_slice(), inclusion.shares.num_rows()), (&["x1".to_string(), "x2".to_string()][..], 3));
    assert!(inclusion.shares.row(1).sum::<f64>() > 0.999 && inclusion.mean()[0] > inclusion.mean()[1] && inclusion.sd()[0] >= 0.0);
    assert_ne!(options.investigate_var_importance(&table, &y, 3, options.num_trees, CountType::Trees).unwrap().shares, inclusion.shares);
    // the number of trees is that given, not that of the options
    let twenty = options.clone().num_trees(20).investigate_var_importance(&table, &y, 3, 20, CountType::Splits).unwrap();
    assert!(options.investigate_var_importance(&table, &y, 3, 20, CountType::Splits).unwrap() == twenty && twenty != inclusion);
    check("importance", plot::investigate_var_importance(&inclusion, 2).unwrap());
    let pairs = options.interaction_investigator(&table, &y, 3, options.num_trees).unwrap();
    assert!(pairs.mean[(0, 1)] >= 0.0 && pairs.mean[(1, 0)].is_nan() && pairs.sd[(0, 0)] >= 0.0);
    check("interactions", plot::interaction_investigator(&pairs, 3).unwrap());

    let values = [0.1, 0.5, 0.9];
    let dependence = model.pd_plot(&table, "x1", &values, 0.95, true).unwrap();
    check("partial dependence", dependence.figure.unwrap());
    assert_eq!((dependence.values, dependence.averages.num_rows()), (values.to_vec(), values.len()));
    let quiet = model.pd_plot(&table, "x1", &values, 0.95, false).unwrap();
    assert!(quiet.figure.is_none() && quiet.averages == dependence.averages);

    let rmse = options.rmse_by_num_trees(&table, &y, &[2, 10], 3, None).unwrap();
    assert_eq!((rmse.rmse.num_rows(), rmse.rmse.num_columns(), rmse.in_sample), (3, 2, true));
    assert!(rmse.rmse.as_slice().iter().all(|r| *r > 0.0));
    check("rmse in sample", plot::rmse_by_num_trees(&rmse).unwrap());
    let held_out = options.rmse_by_num_trees(&table, &y, &[2, 10], 3, Some(0.25)).unwrap();
    assert_ne!(held_out.rmse, rmse.rmse);
    check("rmse held out", plot::rmse_by_num_trees(&held_out).unwrap());
    assert!(options.rmse_by_num_trees(&table, &y, &[], 3, None).is_err());

    let test = options.cov_importance_test(&table, &y, &["x1"], 19, None).unwrap();
    check("test", plot::cov_importance_test(&test, false, N, "bartMachine test for importance of covariate(s): x1").unwrap());

    let selection = Selection { num_replicates: 2, num_permutations: 19, num_trees: 10, alpha: 0.05 };
    let selected = options.var_selection_by_permute(&table, &y, selection).unwrap();
    assert_eq!(selected.local_cutoffs.len(), 2);
    for j in 0..2 {
        assert_eq!(selected.local[j], selected.inclusion[j] > selected.local_cutoffs[j]);
        assert_eq!(selected.global_max[j], selected.inclusion[j] > selected.global_max_cutoff);
        assert_eq!(selected.global_se[j], selected.inclusion[j] > selected.global_se_cutoffs[j]);
    }
    check("selection", plot::var_selection_by_permute(&selected, 2).unwrap());
}
