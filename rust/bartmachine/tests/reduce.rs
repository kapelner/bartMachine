//! The engine's reduction, which gives R's sums and means bit for bit, and the averages of the crate that use it

use bartmachine::{mean, reduce, CountType, Matrix, Options, Over, Table};

#[test]
fn reduce_of_a_matrix_with_nan() {
    // 3 x 3, column-major; the last column is all NaN
    let x = Matrix::from_columns(3, 3, vec![1.0, f64::NAN, 2.5, 0.1, 0.2, 0.3, f64::NAN, f64::NAN, f64::NAN]);
    let means = reduce(&x, Over::Columns, true, true).unwrap();
    assert_eq!(means[0], (1.0 + 2.5) / 2.0);
    assert_eq!(means[1], (0.1 + 0.2 + 0.3) / 3.0); // in index order from 0, divided once
    assert!(means[2].is_nan(), "a column of NaN alone gives NaN");
    let sums = reduce(&x, Over::Rows, false, false).unwrap();
    assert!(sums.iter().all(|s| s.is_nan()), "without skip_nan, NaN propagates");
    let sums = reduce(&x, Over::Rows, false, true).unwrap();
    assert_eq!(sums, [1.0 + 0.1, 0.2, 2.5 + 0.3]);
    assert_eq!(mean(&[0.1, 0.2, 0.3]), (0.1 + 0.2 + 0.3) / 3.0);
    assert!(mean(&[]).is_nan());
}

#[test]
fn averages_of_the_crate_are_the_reduction() {
    let x: Vec<f64> = (0..60).map(|i| f64::from(i) / 60.0).collect();
    let z: Vec<f64> = (0..60).map(|i| f64::from((i * 7) % 11) / 11.0).collect();
    let y: Vec<f64> = x.iter().zip(&z).map(|(a, b)| 3.0 * a + b).collect();
    let table = Table::new().numbers("x", &x).unwrap().numbers("z", &z).unwrap();
    let options = Options::new().num_trees(10).num_burn_in(20).num_samples(50).num_chains(1).seed(1).num_threads(1);
    let inclusion = options.investigate_var_importance(&table, &y, 3, options.num_trees, CountType::Splits).unwrap();
    assert!(inclusion.mean() == reduce(&inclusion.shares, Over::Columns, true, false).unwrap());
}

#[test]
fn errors_are_the_engine_s() {
    let (y, p) = ([1.0, 2.0, 4.0, 3.5], [1.5, 2.0, 3.0, 3.0]);
    let e = bartmachine::regression_errors(&y, &p).unwrap();
    let mut out = [0.0; 4];
    assert_eq!(unsafe { bartmachine_sys::bart_regression_errors(y.as_ptr(), p.as_ptr(), 4, out.as_mut_ptr()) }, 0);
    assert!([e.l1, e.l2, e.rmse, e.pseudo_rsq] == out);
    assert_eq!((e.l1, e.l2), (2.0, 1.5));
    let (y, prob) = ([1.0, 0.0, 1.0, 0.0, 1.0], [0.9, 0.2, 0.4, 0.7, 0.6]);
    let c = bartmachine::classification_errors(&y, &prob, 0.5).unwrap();
    let (mut counts, mut out) = ([0i32; 4], [0.0; 3]);
    assert_eq!(unsafe { bartmachine_sys::bart_classification_errors(y.as_ptr(), prob.as_ptr(), 5, 0.5, counts.as_mut_ptr(), out.as_mut_ptr()) }, 0);
    assert!(c.counts == [[counts[0], counts[1]], [counts[2], counts[3]]] && [c.misclassified, c.brier, c.log_loss] == out);
    assert_eq!(c.counts, [[2, 1], [1, 1]]); // actual first class: 2 right, 1 predicted second; actual second: 1 predicted first
    assert!(bartmachine::regression_errors(&y, &prob[..2]).is_err());
}

#[test]
fn average_prediction_is_the_engine_s() {
    use bartmachine::{predict_bart_machine_arr, Error, Response};
    let x: Vec<f64> = (0..60).map(|i| f64::from(i) / 60.0).collect();
    let z: Vec<f64> = (0..60).map(|i| f64::from((i * 7) % 11) / 11.0).collect();
    let y: Vec<f64> = x.iter().zip(&z).map(|(a, b)| 3.0 * a + b).collect();
    let table = Table::new().numbers("x", &x).unwrap().numbers("z", &z).unwrap();
    let options = Options::new().num_trees(10).num_burn_in(20).num_samples(50).num_chains(1).num_threads(1);
    let a = options.clone().seed(1).bart_machine(&table, &y).unwrap();
    let b = options.clone().seed(2).bart_machine(&table, &y).unwrap();
    assert!(predict_bart_machine_arr(&[&a, &a], &table).unwrap() == a.predict(&table).unwrap());
    let average = predict_bart_machine_arr(&[&a, &b], &table).unwrap();
    // the engine's average (bart_summaries.cpp): the predictions added in the order of the models, from 0, divided once by their number
    let (pa, pb) = (a.predict(&table).unwrap(), b.predict(&table).unwrap());
    assert!(average == pa.iter().zip(&pb).map(|(p, q)| (0.0 + p + q) / 2.0).collect::<Vec<_>>());
    // and the same from the models read back from their files
    let (a2, b2) = (bartmachine::Model::from_bytes(&a.to_bytes().unwrap()).unwrap(), bartmachine::Model::from_bytes(&b.to_bytes().unwrap()).unwrap());
    assert!(predict_bart_machine_arr(&[&a2, &b2], &table).unwrap() == average);
    // mismatched models: other columns, or a classification beside a regression
    let other = options.clone().seed(1).bart_machine(&Table::new().numbers("x", &x).unwrap(), &y).unwrap();
    assert!(matches!(predict_bart_machine_arr(&[&a, &other], &table), Err(Error::Invalid(_))));
    let labels: Vec<&str> = y.iter().map(|&v| if v > 2.0 { "high" } else { "low" }).collect();
    let classifier = options.seed(1).bart_machine(&table, Response::classes(&labels).unwrap()).unwrap();
    assert!(matches!(predict_bart_machine_arr(&[&a, &classifier], &table), Err(Error::Invalid(_))));
    assert!(matches!(predict_bart_machine_arr(&[], &table), Err(Error::Invalid(_))));
}
