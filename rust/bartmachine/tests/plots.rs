//! Every figure once, in its three forms

use bartmachine::{plot, Figure, Model, Options, Selection, Table};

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
    let model = options.fit(&table, &y).unwrap();

    let fitted = model.predict(&table).unwrap();
    let residuals: Vec<f64> = y.iter().zip(&fitted).map(|(y, f)| y - f).collect();
    check("qq", plot::residuals_qq(&residuals).unwrap());
    check("residuals vs fitted", plot::residuals_vs(&fitted, &residuals, plot::Against::Fitted).unwrap());
    check("residuals vs response", plot::residuals_vs(&y, &residuals, plot::Against::Response).unwrap());
    let (w, p) = plot::shapiro_wilk(&residuals).unwrap();
    assert!(w > 0.5 && w <= 1.0 && (0.0..=1.0).contains(&p));
    assert!(plot::shapiro_wilk(&[1.0, 2.0]).is_err());

    check("sigsqs", model.plot_sigsqs().unwrap());
    check("acceptance", model.plot_acceptance().unwrap());
    check("nodes", model.plot_tree_num_nodes().unwrap());
    check("depths", model.plot_tree_depths().unwrap());
    check("histogram of sigma^2", model.plot_sigsq_histogram(0.95, false).unwrap());
    check("histogram of sigma", model.plot_sigsq_histogram(0.95, true).unwrap());
    // the record of the sampler: 40 + 60 / 2 iterations of 2 chains
    assert_eq!((model.num_iterations(), model.num_chains(), model.num_burn_in()), (70, 2, 40));
    let record = model.sigsq_record().unwrap();
    assert_eq!((record.num_rows(), record.num_columns()), (71, 2));
    // draw j of a chain is kept in iteration num_burn_in + j (from 0, without thinning): the last iteration is run and never kept
    let kept = model.sigsqs().unwrap();
    assert!((0..2).all(|chain| (0..30).all(|j| kept[30 * chain + j] == record[(40 + j, chain)])));
    let accepted = model.acceptance_record().unwrap();
    assert!(accepted.as_slice().iter().all(|a| (0.0..=1.0).contains(a)) && accepted[(0, 1)] == 0.0);
    let (depths, nodes) = model.tree_shapes().unwrap();
    assert_eq!((depths.num_rows(), depths.num_columns()), (60, 10));
    assert!(depths.as_slice().iter().zip(nodes.as_slice()).all(|(&d, &n)| d >= 0 && n >= 1 && n % 2 == 1 && n >= 2 * d + 1));
    // a loaded model has no record
    let loaded = Model::from_bytes(&model.to_bytes().unwrap()).unwrap();
    assert_eq!(loaded.num_iterations(), 0);
    assert!(loaded.plot_sigsqs().is_err() && loaded.sigsq_record().is_err());
    check("depths of a loaded model", loaded.plot_tree_depths().unwrap());

    check("y", plot::y_vs_yhat(&y, &fitted, None, 0.95, true).unwrap());
    let credible = model.credible_intervals(&table, 0.9).unwrap();
    check("y, credible", plot::y_vs_yhat(&y, &fitted, Some((&credible, plot::Intervals::Credible)), 0.9, true).unwrap());
    let future = model.prediction_intervals(&table, 0.9).unwrap();
    check("y, prediction", plot::y_vs_yhat(&y, &fitted, Some((&future, plot::Intervals::Prediction)), 0.9, false).unwrap());
    assert!(plot::y_vs_yhat(&y, &fitted[1..], None, 0.95, true).is_err());

    let inclusion = options.replicate_inclusion(&table, &y, 3, options.num_trees, false).unwrap();
    assert_eq!((inclusion.features.as_slice(), inclusion.shares.num_rows()), (&["x1".to_string(), "x2".to_string()][..], 3));
    assert!(inclusion.shares.row(1).sum::<f64>() > 0.999 && inclusion.mean()[0] > inclusion.mean()[1] && inclusion.sd()[0] >= 0.0);
    assert_ne!(options.replicate_inclusion(&table, &y, 3, options.num_trees, true).unwrap().shares, inclusion.shares);
    // the number of trees is that given, not that of the options
    let twenty = options.clone().num_trees(20).replicate_inclusion(&table, &y, 3, 20, false).unwrap();
    assert!(options.replicate_inclusion(&table, &y, 3, 20, false).unwrap() == twenty && twenty != inclusion);
    check("importance", plot::var_importance(&inclusion, 2).unwrap());
    let pairs = options.replicate_interactions(&table, &y, 3, options.num_trees).unwrap();
    assert!(pairs.mean[(0, 1)] >= 0.0 && pairs.mean[(1, 0)].is_nan() && pairs.sd[(0, 0)] >= 0.0);
    check("interactions", plot::interactions(&pairs, 3).unwrap());

    let values = [0.1, 0.5, 0.9];
    let dependence = model.partial_dependence(&table, "x1", &values).unwrap();
    check("partial dependence", plot::partial_dependence(&values, &dependence, 0.95, "x1", false).unwrap());

    let rmse = options.rmse_by_num_trees(&table, &y, &[2, 10], 3, None).unwrap();
    assert_eq!((rmse.rmse.num_rows(), rmse.rmse.num_columns(), rmse.in_sample), (3, 2, true));
    assert!(rmse.rmse.as_slice().iter().all(|r| *r > 0.0));
    check("rmse in sample", plot::rmse_by_num_trees(&rmse).unwrap());
    let held_out = options.rmse_by_num_trees(&table, &y, &[2, 10], 3, Some(0.25)).unwrap();
    assert_ne!(held_out.rmse, rmse.rmse);
    check("rmse held out", plot::rmse_by_num_trees(&held_out).unwrap());
    assert!(options.rmse_by_num_trees(&table, &y, &[], 3, None).is_err());

    let test = options.permutation_test(&table, &y, &["x1"], 19).unwrap();
    check("test", plot::permutation_test(&test, false, N, "bartMachine test for importance of covariate(s): x1").unwrap());

    let selection = Selection { num_replicates: 2, num_permutations: 19, num_trees: 10, alpha: 0.05 };
    let selected = options.select_variables(&table, &y, selection).unwrap();
    assert_eq!(selected.local_cutoffs.len(), 2);
    for j in 0..2 {
        assert_eq!(selected.local[j], selected.inclusion[j] > selected.local_cutoffs[j]);
        assert_eq!(selected.global_max[j], selected.inclusion[j] > selected.global_max_cutoff);
        assert_eq!(selected.global_se[j], selected.inclusion[j] > selected.global_se_cutoffs[j]);
    }
    check("selection", plot::variable_selection(&selected, 2).unwrap());
}
