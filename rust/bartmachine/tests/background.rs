//! Models that are built in the background: the functions with `_no_wait` and [`BartMachineBuild`]

use bartmachine::*;
use std::thread::sleep;
use std::time::{Duration, Instant};

/// far more samples than any test waits for
const LONG: usize = 2_000_000;

struct Data {
    a: Vec<f64>,
    b: Vec<f64>,
    y: Vec<f64>,
}

fn data() -> Data {
    let part = |i: usize, by: f64| (i as f64 * by).fract();
    let a: Vec<f64> = (1..=120).map(|i| part(i, 0.6180339887)).collect();
    let b: Vec<f64> = (1..=120).map(|i| part(i, 0.7548776662)).collect();
    let y = (0..120).map(|i| 1.0 + 5.0 * a[i] + part(i + 1, 0.5698402910)).collect();
    Data { a, b, y }
}

fn options() -> Options {
    Options::new().num_trees(10).num_burn_in(20).num_samples(40).num_chains(2).seed(3).num_threads(2)
}

fn until_samples<M>(build: &BartMachineBuild<M>) {
    let start = Instant::now();
    while build.bart_machine_progress().unwrap().num_samples_completed < 5 && start.elapsed().as_secs() < 60 {
        sleep(Duration::from_millis(10));
    }
}

#[test]
fn the_model_is_that_of_a_fit_that_waits() {
    let d = data();
    let table = || Table::new().numbers("a", &d.a).unwrap().numbers("b", &d.b).unwrap();
    for o in [options(), options().thin(2)] {
        let build = o.bart_machine_no_wait(&table(), &d.y).unwrap();
        let model = build.bart_machine_wait().unwrap();
        assert_eq!(model.to_bytes().unwrap(), o.bart_machine(&table(), &d.y).unwrap().to_bytes().unwrap());
        assert_eq!(build.bart_machine_wait().unwrap().to_bytes().unwrap(), model.to_bytes().unwrap());
        let now = build.bart_machine_progress().unwrap();
        assert!(now.done && !now.stopped && !now.failed && now.progress == 1.0 && now.num_samples_completed == 40 && now.time_remaining_estimate.is_none());
        assert!(!build.bart_machine_stop().unwrap());
    }
    let classes: Vec<&str> = d.y.iter().map(|&v| if v > 4.0 { "high" } else { "low" }).collect();
    let model = options().bart_machine_no_wait(&table(), Response::classes(&classes).unwrap()).unwrap().bart_machine_wait().unwrap();
    let waited = options().bart_machine(&table(), Response::classes(&classes).unwrap()).unwrap();
    assert_eq!((model.classes(), model.to_bytes().unwrap()), (waited.classes(), waited.to_bytes().unwrap()));
    let none = ExtendedOptions::new;
    for (o, e) in [
        (options(), none().heteroskedastic(true)),
        (options(), none().linear_covariates(["b"])),
        (options(), none().censored(d.y.iter().map(|&v| v > 5.0).collect::<Vec<_>>())),
        (options().quantile(0.8), none()),
        (options().nonparametric_errors(true), none()),
        (options().response_transform(ResponseTransform::Log), none()),
    ] {
        let model = o.bart_machine_extended_no_wait(&table(), &d.y, &e).unwrap().bart_machine_wait().unwrap();
        assert_eq!(model.to_bytes().unwrap(), o.bart_machine_extended(&table(), &d.y, &e).unwrap().to_bytes().unwrap());
    }
    let levels: Vec<&str> = d.y.iter().map(|&v| if v < 3.0 { "low" } else if v < 5.0 { "mid" } else { "high" }).collect();
    let order = ["low", "mid", "high"];
    let model = options().bart_machine_ordinal_no_wait(&table(), &levels, &order, &none()).unwrap().bart_machine_wait().unwrap();
    assert_eq!(model.to_bytes().unwrap(), options().bart_machine_ordinal(&table(), &levels, &order, &none()).unwrap().to_bytes().unwrap());
}

#[test]
fn a_stopped_model_is_that_of_a_shorter_run() {
    let d = data();
    let table = Table::new().numbers("a", &d.a).unwrap();
    for o in [options().num_chains(1), options().num_chains(1).thin(3)] {
        let build = o.clone().num_samples(LONG).bart_machine_no_wait(&table, &d.y).unwrap();
        until_samples(&build);
        let now = build.bart_machine_progress().unwrap();
        assert!(!now.done && !now.stopped && now.progress > 0.0 && now.progress < 1.0 && now.time_remaining_estimate.unwrap() > 0.0);
        assert_eq!((now.iterations.len(), now.num_samples), (1, LONG));
        assert!(build.to_string().contains("draws after the burn-in"));
        assert!(build.bart_machine_stop().unwrap());
        let model = build.bart_machine_wait().unwrap();
        assert!(model.num_samples() >= 5 && model.num_samples() < LONG);
        assert_eq!(model.to_bytes().unwrap(), o.clone().num_samples(model.num_samples()).bart_machine(&table, &d.y).unwrap().to_bytes().unwrap());
        assert!(build.bart_machine_progress().unwrap().stopped);
    }
    let e = ExtendedOptions::new().heteroskedastic(true);
    let build = options().num_chains(1).num_samples(LONG).bart_machine_extended_no_wait(&table, &d.y, &e).unwrap();
    until_samples(&build);
    build.bart_machine_stop().unwrap();
    let model = build.bart_machine_wait().unwrap();
    let shorter = options().num_chains(1).num_samples(model.num_samples()).bart_machine_extended(&table, &d.y, &e).unwrap();
    assert_eq!(model.to_bytes().unwrap(), shorter.to_bytes().unwrap());
    let build = options().num_burn_in(LONG).bart_machine_no_wait(&table, &d.y).unwrap();
    build.bart_machine_stop().unwrap();
    assert!(matches!(build.bart_machine_wait(), Err(Error::Failed(why)) if why.contains("burn-in")));
}

#[test]
fn waiting_can_be_ended_and_builds_dropped() {
    let d = data();
    let table = Table::new().numbers("a", &d.a).unwrap();
    let long = options().num_samples(LONG);
    let build = long.bart_machine_no_wait(&table, &d.y).unwrap();
    let stop = Stop::new();
    stop.request();
    assert!(matches!(stop.run(|| build.bart_machine_wait()), Err(Error::Interrupted)));
    assert!(!build.bart_machine_progress().unwrap().done);
    // another thread stops it
    let model = std::thread::scope(|s| {
        let waiting = s.spawn(|| build.bart_machine_wait());
        until_samples(&build);
        build.bart_machine_stop().unwrap();
        waiting.join().unwrap()
    });
    assert!(model.is_ok());
    let start = Instant::now();
    for _ in 0..5 {
        drop(long.bart_machine_no_wait(&table, &d.y).unwrap());
    }
    assert!(start.elapsed().as_secs() < 30);
    // wrong arguments are errors at the start
    assert!(matches!(options().num_trees(0).bart_machine_no_wait(&table, &d.y), Err(Error::Invalid(_))));
    assert!(matches!(options().quantile(0.5).bart_machine_no_wait(&table, &d.y), Err(Error::Invalid(_))));
    assert!(options().bart_machine_no_wait(&table, &d.y[..5]).is_err());
}
