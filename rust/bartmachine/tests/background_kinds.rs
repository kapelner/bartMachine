//! The functions with `_no_wait` of the models that have several forests or fits, and of cross-validations (background.rs has the others), as R's
//! test-background-models.R and test-background-cv.R

use bartmachine::*;
use std::thread::sleep;
use std::time::{Duration, Instant};

/// far more draws than any test waits for
const LONG: usize = 400_000;
const ROWS: usize = 120;

/// Irregular numbers between 0 and 1, the same everywhere
fn part(by: f64) -> Vec<f64> {
    (1..=ROWS).map(|i| (i as f64 * by).fract()).collect()
}

struct Data {
    a: Vec<f64>,
    b: Vec<f64>,
    noise: Vec<f64>,
    y: Vec<f64>,
}

fn data() -> Data {
    let (a, b, noise) = (part(0.6180339887), part(0.7548776662), part(0.5698402910));
    let y = (0..ROWS).map(|i| 5.0 * a[i] + noise[i]).collect();
    Data { a, b, noise, y }
}

impl Data {
    fn table(&self) -> Table<'_> {
        Table::new().numbers("a", &self.a).unwrap().numbers("b", &self.b).unwrap()
    }
    fn classes(&self) -> Vec<&'static str> {
        (0..ROWS).map(|i| ["a", "b", "c"][(self.a[i] * 2.0 + self.noise[i]) as usize]).collect()
    }
    fn treatment(&self) -> Vec<f64> {
        (0..ROWS).map(|i| f64::from(part(0.4142135623)[i] < 0.3 + 0.4 * self.b[i])).collect()
    }
    /// the noise of half of the rows is 30 times that of the others
    fn varying(&self) -> Vec<f64> {
        (0..ROWS).map(|i| 5.0 * self.a[i] + (self.noise[i] - 0.5) * if self.b[i] > 0.5 { 9.0 } else { 0.3 }).collect()
    }
}

fn settings(num_samples: usize, num_chains: usize) -> Options {
    Options::new().num_trees(8).num_burn_in(20).num_samples(num_samples).num_chains(num_chains).seed(3).num_threads(2)
}

/// What the tests compare of a model
#[derive(Debug, Clone)]
struct Seen {
    bytes: Vec<u8>,
    results: Results,
    num_samples: usize,
}

fn same_results(a: &Results, b: &Results) {
    assert_eq!(a.names().collect::<Vec<_>>(), b.names().collect::<Vec<_>>());
    for (a, b) in a.iter().zip(b.iter()) {
        // the bits, as NaN is not equal to itself
        let bits = |v: &NamedArray| v.values.iter().map(|x| x.to_bits()).collect::<Vec<_>>();
        assert!(a.dims == b.dims && bits(a) == bits(b), "{}", a.name);
    }
}

fn same(name: &str, a: &Seen, b: &Seen) {
    assert!(a.bytes == b.bytes, "{name}: other models");
    same_results(&a.results, &b.results);
}

trait Look {
    fn look(&self) -> Seen;
}
macro_rules! look {
    ($($model:ty)*) => {$(
        impl Look for $model {
            fn look(&self) -> Seen {
                Seen { bytes: self.to_bytes().unwrap(), results: self.fit_results().unwrap(), num_samples: self.num_samples() }
            }
        }
    )*};
}
look!(MulticlassModel WrapperModel BcfModel);

/// A build of any kind
trait Build {
    fn progress(&self, convergence: bool) -> BuildProgress;
    fn stop(&self) -> bool;
    fn wait(&self) -> Result<Seen>;
    fn print(&self) -> String;
}
impl<M: Look> Build for BartMachineBuild<M> {
    fn progress(&self, convergence: bool) -> BuildProgress {
        self.bart_machine_progress_with(convergence).unwrap()
    }
    fn stop(&self) -> bool {
        self.bart_machine_stop().unwrap()
    }
    fn wait(&self) -> Result<Seen> {
        self.bart_machine_wait().map(|m| m.look())
    }
    fn print(&self) -> String {
        self.to_string()
    }
}

type Start = Box<dyn Fn(&Options) -> Result<Box<dyn Build>>>;
type Fit = Box<dyn Fn(&Options) -> Result<Seen>>;

struct Case {
    name: &'static str,
    start: Start,
    fit: Fit,
}

/// A kind of model with its two functions, which take the same arguments
macro_rules! case {
    ($name:expr, |$o:ident, $d:ident| $method:ident / $no_wait:ident ($($argument:expr),*)) => {
        Case {
            name: $name,
            start: Box::new(|$o| { let $d = data(); Ok(Box::new($o.$no_wait(&$d.table(), $($argument),*)?)) }),
            fit: Box::new(|$o| { let $d = data(); Ok($o.$method(&$d.table(), $($argument),*)?.look()) }),
        }
    };
}

fn multiclass(method: MulticlassMethod) -> MulticlassOptions {
    MulticlassOptions::new().multiclass_method(method)
}

fn times() -> Vec<f64> {
    part(0.8191725134).iter().map(|v| 1.0 + (v * 4.0).floor()).collect()
}

fn histories() -> Vec<Vec<f64>> {
    times().iter().map(|&t| if t > 2.0 { vec![1.0, 2.0] } else { vec![] }).collect()
}

fn codes(by: f64, num: f64) -> Vec<i32> {
    part(by).iter().map(|v| (v * num) as i32).collect()
}

fn hurdle_response(d: &Data) -> Vec<f64> {
    (0..ROWS).map(|i| if d.b[i] < 0.3 { 0.0 } else { d.y[i] + 0.1 }).collect()
}

fn count_response(d: &Data) -> Vec<f64> {
    (0..ROWS).map(|i| (4.0 * d.a[i] * d.noise[i] + d.b[i]).round()).collect()
}

fn wrapper() -> WrapperOptions {
    WrapperOptions::new()
}

fn kinds() -> Vec<Case> {
    use MulticlassMethod::*;
    vec![
        case!("sequential", |o, d| bart_machine_multiclass / bart_machine_multiclass_no_wait(&d.classes(), &multiclass(Sequential))),
        case!("probit_independent", |o, d| bart_machine_multiclass / bart_machine_multiclass_no_wait(&d.classes(), &multiclass(ProbitIndependent))),
        case!("probit", |o, d| bart_machine_multiclass / bart_machine_multiclass_no_wait(&d.classes(), &multiclass(Probit))),
        case!("logit", |o, d| bart_machine_multiclass / bart_machine_multiclass_no_wait(&d.classes(), &multiclass(Logit))),
        case!("survival", |o, d| bart_machine_survival / bart_machine_survival_no_wait(&times(), &codes(0.3247179572, 2.0), &wrapper())),
        case!("competing_risks", |o, d| bart_machine_competing_risks / bart_machine_competing_risks_no_wait(&times(), &codes(0.3247179572, 3.0), &wrapper())),
        case!("recurrent", |o, d| bart_machine_recurrent / bart_machine_recurrent_no_wait(&histories(), &times(), &wrapper())),
        case!("hurdle", |o, d| bart_machine_hurdle / bart_machine_hurdle_no_wait(&hurdle_response(&d), &wrapper())),
        case!("count", |o, d| bart_machine_count / bart_machine_count_no_wait(&count_response(&d), &wrapper().family(CountFamily::NegativeBinomial))),
        case!("causal_without_scores", |o, d| bart_machine_causal / bart_machine_causal_no_wait(&d.treatment(), &d.y, &wrapper().propensity(Propensity::None))),
    ]
}

/// The kinds that estimate propensity scores first
fn causal_kinds() -> Vec<Case> {
    vec![
        case!("causal", |o, d| bart_machine_causal / bart_machine_causal_no_wait(&d.treatment(), &d.y, &wrapper())),
        case!("bcf", |o, d| bart_machine_bcf / bart_machine_bcf_no_wait(&d.treatment(), &d.y, &BcfOptions::new().num_effect_trees(5))),
    ]
}

fn named(name: &str) -> Case {
    kinds().into_iter().chain(causal_kinds()).find(|c| c.name == name).unwrap()
}

fn until(progress: impl Fn() -> BuildProgress, reached: impl Fn(&BuildProgress) -> bool) {
    let start = Instant::now();
    while !reached(&progress()) {
        assert!(start.elapsed().as_secs() < 120, "{:?}", progress());
        sleep(Duration::from_millis(10));
    }
}

fn stop_after_samples(build: &dyn Build) -> Seen {
    until(|| build.progress(false), |now| now.num_samples_completed >= 5);
    assert!(build.stop());
    build.wait().unwrap()
}

fn failure<T: std::fmt::Debug>(result: Result<T>) -> String {
    match result {
        Err(Error::Failed(why)) => why,
        other => panic!("{other:?}"),
    }
}

#[test]
fn the_model_is_that_of_a_fit_that_waits() {
    for kind in kinds().iter().chain(&causal_kinds()) {
        for num_chains in [1, 2] {
            let o = settings(31, num_chains);
            let build = (kind.start)(&o).unwrap();
            let model = build.wait().unwrap();
            same(kind.name, &model, &(kind.fit)(&o).unwrap());
            same(kind.name, &model, &build.wait().unwrap());
            let now = build.progress(true);
            assert!(now.progress == 1.0 && now.num_samples_completed == 31 && now.done && !now.stopped && !now.failed, "{}: {now:?}", kind.name);
            assert!(now.convergence.is_none() && now.sampling_error.is_none() && now.cross_validated.is_none(), "{}: {now:?}", kind.name);
        }
    }
}

#[test]
fn a_stopped_model_is_that_of_a_shorter_run() {
    for kind in kinds() {
        for num_chains in [1, 2] {
            let build = (kind.start)(&settings(LONG, num_chains)).unwrap();
            let model = stop_after_samples(&*build);
            assert!(model.num_samples >= 2 && model.num_samples < LONG);
            // a chain that had not begun is left out where the forests are updated in turn; the file has no number of chains to ask for, so both are tried
            let shorter: Vec<Seen> = (1..=num_chains).map(|chains| (kind.fit)(&settings(model.num_samples, chains)).unwrap()).collect();
            let alike = shorter.iter().find(|m| m.bytes == model.bytes).unwrap_or(&shorter[shorter.len() - 1]);
            same(kind.name, &model, alike);
            assert!(build.progress(false).stopped);
        }
    }
}

#[test]
fn a_stopped_causal_model_has_all_of_its_propensity_scores() {
    let d = data();
    // the propensity model of a Bayesian causal forest is short, that of the other model as long as its outcome model
    let model = stop_after_samples(&*(named("causal").start)(&settings(20_000, 1)).unwrap());
    let given = wrapper().propensity(Propensity::Given(model.results["propensity"].values.clone()));
    let shorter = settings(model.num_samples, 1).bart_machine_causal(&d.table(), &d.treatment(), &d.y, &given).unwrap();
    same_results(&model.results, &shorter.fit_results().unwrap());
    let model = stop_after_samples(&*(named("bcf").start)(&settings(LONG, 1)).unwrap());
    let given = BcfOptions::new().num_effect_trees(5).propensity(model.results["propensity"].values.clone());
    let shorter = settings(model.num_samples, 1).bart_machine_bcf(&d.table(), &d.treatment(), &d.y, &given).unwrap();
    same_results(&model.results, &shorter.fit_results().unwrap());
}

#[test]
fn stopped_before_there_is_a_model_is_an_error() {
    for kind in kinds() {
        let build = (kind.start)(&settings(10, 2).num_burn_in(LONG)).unwrap();
        build.stop();
        assert!(failure(build.wait()).contains("burn-in"), "{}", kind.name);
        assert!(!build.progress(false).failed);
    }
    for kind in causal_kinds() {
        let build = (kind.start)(&settings(LONG, 1).num_burn_in(LONG)).unwrap();
        build.stop();
        // the scores of a Bayesian causal forest are there soon: it can be in its burn-in already
        let part = if kind.name == "causal" { "propensity scores" } else { "The build was stopped" };
        assert!(failure(build.wait()).contains(part), "{}", kind.name);
    }
    // the scores are there, but the outcome model is in its burn-in
    let build = (named("bcf").start)(&settings(10, 1).num_burn_in(LONG)).unwrap();
    until(|| build.progress(false), |now| now.iterations[1] > 0);
    build.stop();
    assert!(failure(build.wait()).contains("burn-in"));
}

#[test]
fn the_progress_of_several_forests() {
    let models = |build: &dyn Build| build.progress(false).models.unwrap_or_default();
    let build = (named("competing_risks").start)(&settings(LONG, 2)).unwrap();
    until(|| build.progress(false), |now| now.num_samples_completed > 0);
    let now = build.progress(true);
    assert_eq!(models(&*build), ["event_1", "event_2"]);
    assert_eq!((now.iterations.len(), now.num_iterations_by_model.len()), (4, 2));
    assert_eq!(now.num_iterations, now.num_iterations_by_model.iter().sum::<usize>());
    assert!(now.progress > 0.0 && now.progress < 1.0 && now.time_remaining_estimate.unwrap() > 0.0);
    let text = build.print();
    assert!(text.contains("background") && text.contains("% of the work"), "{text}");
    let build = (named("causal").start)(&settings(LONG, 1)).unwrap();
    until(|| build.progress(false), |now| now.iterations[0] > 100);
    let now = build.progress(true);
    assert_eq!(models(&*build), ["propensity", "outcome"]);
    assert!(now.num_samples_completed == 0 && now.progress > 0.0 && now.progress < 0.5, "{now:?}");
    let short = settings(10, 2);
    assert_eq!(models(&*(named("sequential").start)(&short).unwrap()), ["a vs later", "b vs later"]);
    assert_eq!(models(&*(named("hurdle").start)(&short).unwrap()), ["zero", "positive"]);
    let one = (named("probit").start)(&short).unwrap().progress(false);
    assert_eq!((one.models, one.iterations.len(), one.num_iterations, one.num_iterations_by_model), (None, 2, 25, vec![25]));
}

#[test]
fn builds_can_be_dropped_and_mistakes_are_found_at_the_start() {
    let start = Instant::now();
    for kind in kinds().iter().chain(&causal_kinds()) {
        drop((kind.start)(&settings(LONG, 2)).unwrap());
        assert!(matches!((kind.start)(&settings(10, 1).num_trees(0)), Err(Error::Invalid(_))), "{}", kind.name);
    }
    assert!(start.elapsed().as_secs() < 60);
    let d = data();
    let mut y = vec![0.0; ROWS];
    (y[0], y[1]) = (1.0, 2.0);
    let few = settings(10, 1).bart_machine_hurdle_no_wait(&d.table(), &y, &wrapper()); // which the engine finds
    assert!(matches!(few, Err(Error::Invalid(why)) if why.contains("at least 5 positive")));
    assert!(settings(10, 1).bart_machine_survival_no_wait(&d.table(), &times(), &codes(0.3247179572, 3.0), &wrapper()).is_err());
    assert!(settings(10, 1).bart_machine_count_no_wait(&d.table(), &d.y[..5], &wrapper()).is_err());
}

#[test]
fn builds_go_to_other_threads() {
    fn sendable<T: Send + Sync>(_: &T) {}
    let d = data();
    let o = settings(20, 1);
    let build = o.bart_machine_classes_no_wait(&d.table(), &d.classes()).unwrap();
    sendable(&build);
    let there = std::thread::spawn(move || build.bart_machine_wait()).join().unwrap().unwrap();
    let (AnyModel::Multiclass(there), AnyModel::Multiclass(here)) = (there, o.bart_machine_classes(&d.table(), &d.classes()).unwrap()) else { panic!() };
    assert_eq!(there.to_bytes().unwrap(), here.to_bytes().unwrap());
    let two: Vec<&str> = d.a.iter().map(|&a| if a > 0.5 { "high" } else { "low" }).collect();
    let model = o.bart_machine_classes_no_wait(&d.table(), &two).unwrap().bart_machine_wait().unwrap();
    assert!(matches!(model, AnyModel::Plain(m) if m.classes().is_some()));
}

// ---- the convergence of the builds that show their draws

#[test]
fn the_convergence_so_far() {
    let d = data();
    let o = settings(60, 2).num_trees(10);
    let build = o.bart_machine_no_wait(&d.table(), &d.y).unwrap();
    let model = build.bart_machine_wait().unwrap();
    let now = build.bart_machine_progress().unwrap();
    let seen = now.convergence.unwrap();
    assert_eq!(seen.diagnostics.quantity, ["f(x)", "sigma^2"]);
    assert_eq!((seen.num_rows, seen.num_chains, seen.num_draws_per_chain, seen.every, seen.reason), (50, 2, 30, 1, None));
    assert_eq!(seen.diagnostics.rhat[0], model.summary_values(0.5).unwrap().values["rhat"].values[0]);
    assert!(seen.diagnostics.ess_bulk.len() == 2 && seen.diagnostics.ess_tail.len() == 2 && now.sampling_error.unwrap() > 0.0);
    let text = build.to_string();
    assert!(text.contains("Split R-hat (ESS): f(x) ") && text.contains("; 2 chains of 30 draws."), "{text}");
    assert!(text.contains("Sampling error of the mean prediction: 0.") && text.contains(" of the variance of y (2 chains)."), "{text}");
    let quiet = build.bart_machine_progress_with(false).unwrap();
    assert!(quiet.convergence.is_none() && quiet.sampling_error.is_none());
    let build = o.clone().num_burn_in(LONG).bart_machine_no_wait(&d.table(), &d.y).unwrap();
    let now = build.bart_machine_progress().unwrap();
    assert_eq!(now.convergence.unwrap().reason.unwrap(), "too few draws after the burn-in");
    assert!(now.sampling_error.is_none());
    assert!(build.to_string().contains("Split R-hat: not known (too few draws after the burn-in)."));
    let build = o.bart_machine_ordinal_no_wait(&d.table(), &d.classes(), &["a", "b", "c"], &ExtendedOptions::new()).unwrap();
    build.bart_machine_wait().unwrap();
    let now = build.bart_machine_progress().unwrap();
    assert_eq!(now.convergence.unwrap().diagnostics.quantity, ["f(x)"]);
    assert!(now.sampling_error.is_none() && !build.to_string().contains("Sampling error"));
}

// ---- cross-validations

fn cv() -> CvOptions {
    CvOptions::new().num_trees_cvs([4, 8]).k_cvs([1.0, 2.0]).folds(Folds::KFolds(2))
}

fn cv_settings() -> Options {
    settings(30, 1)
}

trait Bytes {
    fn bytes(&self) -> Vec<u8>;
}
macro_rules! bytes {
    ($($model:ty)*) => {$(
        impl Bytes for $model {
            fn bytes(&self) -> Vec<u8> {
                self.to_bytes().unwrap()
            }
        }
    )*};
}
bytes!(Model ExtendedModel MulticlassModel);
impl Bytes for AnyModel {
    fn bytes(&self) -> Vec<u8> {
        match self {
            AnyModel::Plain(m) => m.bytes(),
            AnyModel::Extended(m) => m.bytes(),
            AnyModel::Multiclass(m) => m.bytes(),
            _ => panic!(),
        }
    }
}

fn same_cv<M: Bytes>(name: &str, build: BartMachineBuild<CvFit<M>>, waited: CvFit<M>) -> CvFit<M> {
    let fit = build.bart_machine_wait().unwrap();
    same_results(&fit.cv_stats, &waited.cv_stats);
    assert_eq!(fit.cv_trials.is_some(), waited.cv_trials.is_some());
    if let (Some(a), Some(b)) = (&fit.cv_trials, &waited.cv_trials) {
        same_results(a, b);
    }
    assert!(!fit.folds.is_empty() && fit.folds == waited.folds);
    assert!(fit.model.bytes() == waited.model.bytes(), "{name}: other models");
    let now = build.bart_machine_progress().unwrap();
    assert!(now.progress == 1.0 && now.cross_validated == Some(1.0) && now.num_samples_completed == 30 && now.convergence.is_none(), "{name}: {now:?}");
    fit
}

#[test]
fn a_cross_validation_gives_what_one_that_waits_gives() {
    let d = data();
    let (table, o) = (d.table(), cv_settings());
    for (name, c) in [
        ("grid", cv()),
        ("more settings", cv().share_models(false).num_cuts_cvs([0, 5]).sparse_cvs([true, false])),
        ("random", cv().search(Search::Random).search_budget(3).alpha_cvs([0.5, 0.95])),
        ("halving", cv().search(Search::Halving).search_budget(3)),
        ("bayesopt", cv().search(Search::Bayesopt).search_budget(4)),
        ("short folds", cv().cv_chain_share(0.5)),
        ("log density", cv().loss_function(Loss::LogDensity)),
    ] {
        same_cv(name, o.bart_machine_cv_no_wait(&table, &d.y, &c).unwrap(), o.bart_machine_cv(&table, &d.y, &c).unwrap());
    }
    let two: Vec<&str> = d.a.iter().map(|&a| if a > 0.5 { "high" } else { "low" }).collect();
    for c in [cv(), cv().loss_function(Loss::Misclassification)] {
        let of = || Response::classes(&two).unwrap();
        let waited = o.bart_machine_cv(&table, of(), &c).unwrap();
        let classes = waited.model.classes().map(|c| c.map(String::from));
        let fit = same_cv("classes", o.bart_machine_cv_no_wait(&table, of(), &c).unwrap(), waited);
        assert_eq!(fit.model.classes().map(|c| c.map(String::from)), classes);
    }
    same_cv("two labels", o.bart_machine_classes_cv_no_wait(&table, &two, &cv()).unwrap(), o.bart_machine_classes_cv(&table, &two, &cv()).unwrap());
    // the engine chooses between two kinds of models
    let either = cv().heteroskedastic_cvs([false, true]).num_variance_trees(5);
    let varying = d.varying();
    let mut kinds = Vec::new();
    for y in [&varying, &d.y] {
        let fit = same_cv("either", o.bart_machine_regression_cv_no_wait(&table, y, &either).unwrap(), o.bart_machine_regression_cv(&table, y, &either).unwrap());
        kinds.push(matches!(fit.model, AnyModel::Extended(_)));
    }
    assert!(kinds[0], "the response with varying noise has a heteroskedastic model");
    let noise = cv().heteroskedastic(true).variance_prior_sd(0.4);
    same_cv("heteroskedastic", o.bart_machine_extended_cv_no_wait(&table, &varying, &noise).unwrap(), o.bart_machine_extended_cv(&table, &varying, &noise).unwrap());
    let log = o.clone().response_transform(ResponseTransform::Log);
    let positive: Vec<f64> = varying.iter().map(|v| (v / 5.0).exp()).collect();
    for c in [cv(), either] {
        same_cv("log", log.bart_machine_extended_cv_no_wait(&table, &positive, &c).unwrap(), log.bart_machine_extended_cv(&table, &positive, &c).unwrap());
    }
    let (labels, order, none) = (d.classes(), ["a", "b", "c"], ExtendedOptions::new());
    for c in [cv(), cv().search(Search::Random).search_budget(3)] {
        let waited = o.bart_machine_ordinal_cv(&table, &labels, &order, &none, &c).unwrap();
        same_cv("ordinal", o.bart_machine_ordinal_cv_no_wait(&table, &labels, &order, &none, &c).unwrap(), waited);
    }
    for (m, c) in [(MulticlassOptions::new(), cv()), (multiclass(MulticlassMethod::Sequential), cv().loss_function(Loss::Log))] {
        let waited = o.bart_machine_multiclass_cv(&table, &labels, &m, &c).unwrap();
        same_cv("multiclass", o.bart_machine_multiclass_cv_no_wait(&table, &labels, &m, &c).unwrap(), waited);
    }
    same_cv("three labels", o.bart_machine_classes_cv_no_wait(&table, &labels, &cv()).unwrap(), o.bart_machine_classes_cv(&table, &labels, &cv()).unwrap());
}

fn stop_cv<M>(build: &BartMachineBuild<CvFit<M>>) -> CvFit<M> {
    until(|| build.bart_machine_progress_with(false).unwrap(), |now| now.num_samples_completed >= 5);
    assert!(build.bart_machine_stop().unwrap());
    build.bart_machine_wait().unwrap()
}

#[test]
fn a_stopped_cross_validation() {
    let d = data();
    let table = d.table();
    let long = cv_settings().num_samples(LONG);
    let stopped = |now: BuildProgress| assert!(now.cross_validated.unwrap() < 1.0 && now.num_samples_completed == 0, "{now:?}");
    let build = long.bart_machine_cv_no_wait(&table, &d.y, &cv()).unwrap();
    stopped(build.bart_machine_progress().unwrap());
    build.bart_machine_stop().unwrap();
    assert!(failure(build.bart_machine_wait()).contains("during the cross-validation"));
    // before it has chosen between the two kinds
    let build = long.bart_machine_regression_cv_no_wait(&table, &d.y, &cv().heteroskedastic_cvs([false, true])).unwrap();
    build.bart_machine_stop().unwrap();
    assert!(failure(build.bart_machine_wait()).contains("during the cross-validation"));
    // few and short chains in the folds, so that the last model is the long one
    let short = cv().cv_chain_share(0.0001);
    let chosen = |stats: &Results, num_samples: usize| {
        let best = |name: &str| stats[name].values[0];
        cv_settings().num_samples(num_samples).num_trees(best("num_trees") as usize).k(best("k")).nu(best("nu")).q(best("q")).alpha(best("alpha"))
    };
    let fit = stop_cv(&long.bart_machine_cv_no_wait(&table, &d.y, &short).unwrap());
    let draws = fit.model.num_samples();
    assert!((5..LONG).contains(&draws) && fit.cv_stats["k"].values.len() == 12);
    assert!(fit.model.bytes() == chosen(&fit.cv_stats, draws).bart_machine(&table, &d.y).unwrap().bytes());
    let varying = d.varying();
    let fit = stop_cv(&long.bart_machine_extended_cv_no_wait(&table, &varying, &short.heteroskedastic(true).num_variance_trees(5)).unwrap());
    let draws = fit.model.num_samples();
    assert!((5..LONG).contains(&draws) && fit.cv_stats["k"].values.len() == 4);
    let noise = ExtendedOptions::new().heteroskedastic(true).num_variance_trees(5);
    assert!(fit.model.bytes() == chosen(&fit.cv_stats, draws).bart_machine_extended(&table, &varying, &noise).unwrap().bytes());
}

#[test]
fn cross_validations_can_be_dropped_and_mistakes_are_found_at_the_start() {
    let d = data();
    let table = d.table();
    let o = cv_settings().num_samples(LONG);
    drop(o.bart_machine_cv_no_wait(&table, &d.y, &cv()).unwrap());
    drop(o.bart_machine_ordinal_cv_no_wait(&table, &d.classes(), &["a", "b", "c"], &ExtendedOptions::new(), &cv()).unwrap());
    drop(o.bart_machine_multiclass_cv_no_wait(&table, &d.classes(), &MulticlassOptions::new(), &cv()).unwrap());
    assert!(matches!(o.bart_machine_cv_no_wait(&table, &d.y, &cv().k_cvs([-1.0])), Err(Error::Invalid(_))));
    assert!(matches!(o.bart_machine_cv_no_wait(&table, &d.y, &cv().heteroskedastic(true)), Err(Error::Invalid(_))));
    assert!(matches!(o.bart_machine_extended_cv_no_wait(&table, &d.y, &cv().heteroskedastic_cvs([false, true])), Err(Error::Invalid(_))));
    let random = o.bart_machine_multiclass_cv_no_wait(&table, &d.classes(), &MulticlassOptions::new(), &cv().search(Search::Random));
    assert!(matches!(random, Err(Error::Invalid(why)) if why.contains("grid only")));
}
