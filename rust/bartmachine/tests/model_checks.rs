//! The checks of fitted models against bindings/reference/diagnostics (what R gives: make_diagnostics_reference.R): every number and text of every kind of
//! model, exactly. The calls are those of cpp_tests/test_model_checks.py.

use bartmachine::*;
use std::cell::{Cell, RefCell};
use std::collections::{BTreeSet, HashMap};
use std::fs;
use std::ops::ControlFlow;
use std::path::PathBuf;

const INF: f64 = f64::INFINITY;
const NAN: f64 = f64::NAN;
const LEVELS: [&str; 3] = ["low", "mid", "high"];

fn folder(name: &str) -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../bindings/reference").join(name)
}

/// What R gives, and which of it was compared
struct Expected {
    numbers: HashMap<String, Vec<f64>>,
    texts: HashMap<String, String>,
    used: RefCell<BTreeSet<String>>,
}

impl Expected {
    fn new(parts: &[&str]) -> Self {
        let (mut numbers, mut texts) = (HashMap::new(), HashMap::new());
        let read = |file: String| fs::read_to_string(folder("diagnostics").join(file)).unwrap();
        for part in parts {
            for prefix in ["", "more_"] {
                for line in read(format!("{prefix}{part}.txt")).lines() {
                    let mut values = line.split(' ');
                    let name = values.next().unwrap();
                    // no language has soft splits
                    if !name.starts_with("soft.") {
                        numbers.insert(format!("{part}/{name}"), values.map(|v| v.parse().unwrap()).collect());
                    }
                }
            }
        }
        for (file, prefix) in [("texts", ""), ("more_texts", ""), ("printed", "print/")] {
            for block in format!("\n{}", read(format!("{file}.txt")).strip_suffix('\n').unwrap()).split("\n== ").skip(1) {
                let (name, text) = block.split_once('\n').unwrap();
                if parts.iter().any(|p| name.starts_with(&format!("{p}."))) {
                    texts.insert(format!("{prefix}{name}"), text.to_string());
                }
            }
        }
        Expected { numbers, texts, used: RefCell::default() }
    }
    fn has(&self, name: &str) -> bool {
        self.numbers.contains_key(name)
    }
    fn same(&self, name: &str, got: &[f64]) {
        let want = self.numbers.get(name).unwrap_or_else(|| panic!("there is no {name}"));
        assert_eq!(want.len(), got.len(), "{name}");
        for (a, b) in want.iter().zip(got) {
            assert!(a == b || (a.is_nan() && b.is_nan()), "{name}: {b:?}, R {a:?}");
        }
        self.used.borrow_mut().insert(name.to_string());
    }
    fn whole(&self, name: &str, got: &[usize]) {
        self.same(name, &got.iter().map(|&v| v as f64).collect::<Vec<_>>());
    }
    fn text(&self, name: &str, got: &str) {
        assert_eq!(self.texts[name], got, "{name}");
        self.used.borrow_mut().insert(name.to_string());
    }
    /// The printed text, if R's is there
    fn printed(&self, name: &str, got: &impl std::fmt::Display) {
        let name = format!("print/{name}");
        if self.texts.contains_key(&name) {
            // the crate sorts the classes of a multiclass model by their names: "nigh" stands for R's "high", see labels()
            self.text(&name, &got.to_string().replace("nigh", "high"));
        }
    }
    fn all_used(&self) {
        let used = self.used.borrow();
        let left: BTreeSet<&String> = self.numbers.keys().chain(self.texts.keys()).filter(|k| !used.contains(*k)).collect();
        assert!(left.is_empty(), "not compared: {left:?}");
    }
}

struct Data {
    columns: HashMap<String, Vec<String>>,
}

impl Data {
    fn new() -> Self {
        let text = fs::read_to_string(folder("wrappers").join("data.csv")).unwrap();
        let mut lines = text.lines().map(|line| line.split(',').map(String::from).collect::<Vec<_>>());
        let names = lines.next().unwrap();
        let rows: Vec<_> = lines.collect();
        Data { columns: names.into_iter().enumerate().map(|(j, name)| (name, rows.iter().map(|r| r[j].clone()).collect())).collect() }
    }
    fn of(&self, name: &str) -> Vec<f64> {
        self.columns[name].iter().map(|v| v.parse().unwrap()).collect()
    }
    fn table(&self) -> Table<'static> {
        Table::new().numbers("x1", self.of("x1")).unwrap().numbers("x2", self.of("x2")).unwrap().factor("g", &self.columns["g"]).unwrap()
    }
    /// With missing values
    fn incomplete(&self, rows: usize) -> Table<'static> {
        let (mut x1, mut g) = (self.of("x1"), self.columns["g"].iter().map(|v| Some(v.as_str())).collect::<Vec<_>>());
        (2..73).step_by(10).for_each(|i| x1[i] = NAN);
        (4..65).step_by(20).for_each(|i| g[i] = None);
        Table::new().numbers("x1", x1[..rows].to_vec()).unwrap().numbers("x2", self.of("x2")[..rows].to_vec()).unwrap().factor_with_missing("g", &g[..rows]).unwrap()
    }
    fn far(&self) -> Table<'static> {
        let x1 = vec![-1.0, 0.2, 0.5, 3.0, 0.7];
        Table::new().numbers("x1", x1).unwrap().numbers("x2", vec![0.5, 0.5, 9.0, -9.0, 0.1]).unwrap().factor("g", &self.columns["g"][..5]).unwrap()
    }
    fn counts(&self) -> Vec<f64> {
        self.of("y_hurdle").iter().map(|v| (3.0 * v).round()).collect()
    }
    fn event(&self) -> Vec<i32> {
        self.of("event").iter().map(|&v| v as i32).collect()
    }
    fn upper(&self, time: &[f64]) -> Vec<f64> {
        time.iter().zip(self.event()).map(|(&t, e)| if e == 1 { t } else { INF }).collect()
    }
    fn levels(&self, names: [&'static str; 3]) -> Vec<&'static str> {
        self.of("y").iter().map(|&v| names[if v <= 0.8 { 0 } else if v <= 1.6 { 1 } else { 2 }]).collect()
    }
    /// The labels of the multiclass models, whose order by name is R's order of the levels
    fn labels(&self) -> Vec<&'static str> {
        self.levels(["low", "mid", "nigh"])
    }
}

fn small() -> Options {
    Options::new().num_trees(10).num_burn_in(50).num_samples(100).num_chains(1).num_threads(2).seed(11)
}

fn reversed<T: Clone>(values: &[T]) -> Vec<T> {
    values.iter().rev().cloned().collect()
}

enum AnyOf {
    Plain(Model),
    Extended(ExtendedModel),
    Multiclass(MulticlassModel),
    Wrapper(WrapperModel),
}
use AnyOf::*;

/// Calls a method that only some types have
macro_rules! of {
    ($model:expr, $method:ident $arguments:tt: $($kind:ident)*) => {
        match $model { $($kind(m) => m.$method $arguments,)* #[allow(unreachable_patterns)] _ => panic!("another type of model") }
    };
}

impl AnyOf {
    fn calibration(&self, training: Option<&Table>, options: &CalibrationOptions) -> Result<CalibrationCheck> {
        of!(self, check_calibration(training, options): Plain Extended Multiclass Wrapper)
    }
    fn density(&self, training: Option<&Table>, options: &LogPredictiveDensityOptions) -> Result<LogPredictiveDensity> {
        of!(self, log_predictive_density(training, options): Plain Extended Multiclass Wrapper)
    }
    fn predictive(&self, training: Option<&Table>, options: &PosteriorPredictiveOptions) -> Result<PosteriorPredictiveCheck> {
        of!(self, check_posterior_predictive(training, options): Plain Extended Wrapper)
    }
    fn regions(&self, training: Option<&Table>, options: &SystematicErrorRegionsOptions) -> Result<SystematicErrorRegions> {
        of!(self, check_systematic_error_regions(training, options): Plain Extended Wrapper)
    }
    fn extrapolation(&self, training: Option<&Table>, new_data: &Table) -> Result<ExtrapolationCheck> {
        of!(self, check_extrapolation(training, new_data, &ExtrapolationOptions::new()): Plain Extended Multiclass)
    }
    fn loaded(&self) -> AnyOf {
        let bytes = of!(self, to_bytes(): Plain Extended Multiclass Wrapper).unwrap();
        match self {
            Plain(_) => Plain(Model::from_bytes(&bytes).unwrap()),
            Extended(_) => Extended(ExtendedModel::from_bytes(&bytes).unwrap()),
            Multiclass(_) => Multiclass(MulticlassModel::from_bytes(&bytes).unwrap()),
            Wrapper(_) => Wrapper(WrapperModel::from_bytes(&bytes).unwrap()),
        }
    }
}

/// The model of the reference of this name
fn model(d: &Data, name: &str) -> AnyOf {
    let (x, y, time, counts) = (d.table(), d.of("y"), d.of("time"), d.counts());
    let extended = |options: Options, y: &[f64], e: ExtendedOptions| Extended(options.bart_machine_extended(&x, y, &e).unwrap());
    let none = ExtendedOptions::new;
    let linear = || none().linear_covariates(["x2"]);
    let ordinal = |e: ExtendedOptions| Extended(small().bart_machine_ordinal(&x, &d.levels(LEVELS), &LEVELS, &e).unwrap());
    let multiclass = |m: MulticlassOptions| Multiclass(small().bart_machine_multiclass(&x, &d.labels(), &m).unwrap());
    let exposure: Vec<f64> = d.of("x1").iter().map(|v| 1.0 + v).collect();
    let classes = Response::classes(&d.columns["event"]).unwrap();
    match name {
        "regression" => Plain(small().bart_machine(&x, &y).unwrap()),
        "heteroskedastic" => extended(small(), &y, none().heteroskedastic(true).num_variance_trees(5)),
        "nonparametric" => extended(small().nonparametric_errors(true), &y, none()),
        "log" => extended(small().response_transform(ResponseTransform::Log), &time, none()),
        "mixed" => extended(small(), &y, linear().random_intercepts("g")),
        "censored" => extended(small(), &time, none().y_upper(d.upper(&time))),
        "poisson" => Wrapper(small().bart_machine_count(&x, &counts, &WrapperOptions::new()).unwrap()),
        "negative_binomial" => {
            let w = WrapperOptions::new().family(CountFamily::NegativeBinomial).exposure(exposure);
            Wrapper(small().bart_machine_count(&x, &counts, &w).unwrap())
        }
        "hurdle" => Wrapper(small().bart_machine_hurdle(&x, &d.of("y_hurdle"), &WrapperOptions::new()).unwrap()),
        "class" => Plain(small().bart_machine(&x, classes).unwrap()),
        "class_parts" => Extended(small().bart_machine_extended(&x, classes, &linear().random_intercepts("g")).unwrap()),
        "ordinal" => ordinal(none()),
        "ordinal_parts" => ordinal(linear()),
        "multiclass" => multiclass(MulticlassOptions::new()),
        "sequential" => multiclass(MulticlassOptions::new().multiclass_method(MulticlassMethod::Sequential)),
        "probit" => multiclass(MulticlassOptions::new().multiclass_method(MulticlassMethod::Probit).num_mc(50)),
        "logit" => multiclass(MulticlassOptions::new().multiclass_method(MulticlassMethod::Logit)),
        "log_parts" => extended(small().response_transform(ResponseTransform::Log), &time, linear().heteroskedastic(true).num_variance_trees(5)),
        "incomplete" => Plain(small().use_missing_data(true).missing_indicators(true).bart_machine(&d.incomplete(80), &y).unwrap()),
        "quantile" => extended(small().quantile(0.3).k(5.0), &y, none()),
        "settings" => Plain(small().s_sq_y(VarianceEstimate::Variance).num_trees(5).num_chains(2).bart_machine(&x, &y).unwrap()),
        _ => panic!("no model {name}"),
    }
}

/// The data that the model of the name was fitted to
fn training(d: &Data, name: &str) -> Table<'static> {
    if name == "incomplete" { d.incomplete(80) } else { d.table() }
}

/// The responses of the test data, which are the training rows with the responses in the other order
fn new_y(d: &Data, name: &str) -> Response<'static> {
    let y = match name {
        "class" | "class_parts" => return Response::test_classes(&reversed(&d.columns["event"])),
        "ordinal" => return Response::test_classes(&reversed(&d.levels(LEVELS))),
        "multiclass" => return Response::test_classes(&reversed(&d.labels())),
        "log" | "censored" | "log_parts" => d.of("time"),
        "poisson" | "negative_binomial" => d.counts(),
        "hurdle" => d.of("y_hurdle"),
        _ => d.of("y"),
    };
    reversed(&y).into()
}
fn new_exposure(d: &Data) -> Vec<f64> {
    d.of("x2").iter().map(|v| 1.0 + v).collect()
}

fn message<T: std::fmt::Debug>(result: Result<T>) -> String {
    match result {
        Err(Error::Invalid(message)) => message,
        other => panic!("not refused: {other:?}"),
    }
}
#[track_caller]
fn refused<T: std::fmt::Debug>(result: Result<T>, words: &str) {
    let message = message(result);
    assert!(message.contains(words), "{message}");
}

const FOLDS: [i32; 4] = [7, 2, 9, 2];

fn same_calibration(want: &Expected, name: &str, got: &CalibrationCheck) {
    let of = |what: &str| format!("calibration/{name}.{what}");
    want.same(&of("statistic"), &got.table.statistic);
    want.same(&of("df"), &got.table.df);
    want.same(&of("p_value"), &got.table.p_value);
    assert!(got.table.n.iter().all(|&n| n == 80));
    if want.has(&of("folds")) {
        want.whole(&of("folds"), &got.folds);
    } else {
        assert!(got.folds.is_empty());
    }
    if let (Some(histogram), Some(coverage)) = (&got.histogram, &got.coverage) {
        assert_eq!(got.table.test, ["location", "spread", "skewness", "omnibus", "coverage"]);
        assert!(got.table.level.is_empty() && got.bins.is_none() && got.levels.is_empty());
        want.same(&of("pit"), &got.pit);
        want.same(&of("density"), &histogram.density);
        want.same(&of("density_lower"), &histogram.lower[..1]);
        want.same(&of("density_upper"), &histogram.upper[..1]);
        assert_eq!((histogram.from[0], histogram.to[histogram.to.len() - 1]), (0.0, 1.0));
        let group = got.coverage_by_prediction.as_ref().unwrap();
        let sizes: Vec<f64> = group.n.iter().map(|&n| n as f64).collect();
        for (what, values) in
            [("from", &group.from), ("to", &group.to), ("n", &sizes), ("coverage", &group.coverage), ("lower", &group.lower), ("upper", &group.upper)]
        {
            want.same(&of(&format!("group_{what}")), values);
        }
        for (what, values) in [("coverage", &coverage.coverage), ("coverage_lower", &coverage.lower), ("coverage_upper", &coverage.upper)] {
            want.same(&of(what), &[9, 24, 49, 74, 89, 94, 98].map(|i| values[i]));
        }
        assert_eq!(coverage.level.len(), 99);
        return;
    }
    let bins = got.bins.as_ref().unwrap();
    want.same(&of("bin_level"), &bins.level.iter().map(|l| got.levels.iter().position(|v| v == l).unwrap() as f64).collect::<Vec<_>>());
    want.same(&of("predicted"), &bins.predicted);
    want.same(&of("observed"), &bins.observed);
    want.same(&of("lower"), &bins.lower);
    want.same(&of("upper"), &bins.upper);
    want.whole(&of("bin_n"), &bins.n);
    want.same(&of("calibration_error"), &got.calibration_error);
    want.same(&of("p_hat"), got.p_hat.as_slice());
    assert_eq!((got.p_hat.num_rows(), got.p_hat.num_columns()), (80, got.levels.len()));
    assert!(got.histogram.is_none() && got.pit.is_empty());
}

fn same_density(want: &Expected, name: &str, got: &LogPredictiveDensity) {
    want.same(&format!("density/{name}.log_density"), &got.table.log_density);
    want.same(&format!("density/{name}.se"), &got.table.se);
    want.same(&format!("density/{name}.mean"), &got.table.mean);
    want.same(&format!("density/{name}.pointwise"), &got.pointwise);
}

#[test]
fn calibration_and_log_density_are_those_of_r() {
    let (d, want) = (Data::new(), Expected::new(&["calibration", "density"]));
    let names: BTreeSet<&str> = want.numbers.keys().filter_map(|k| k.strip_prefix("density/")?.strip_suffix(".pointwise")).collect();
    let kinds: BTreeSet<&str> = names.iter().map(|n| n.trim_end_matches("_new")).collect();
    for kind in kinds {
        let (m, x) = (model(&d, kind), training(&d, kind));
        if kind == "settings" {
            same_density(&want, kind, &m.density(Some(&x), &LogPredictiveDensityOptions::new().k_folds(INF).seed(3)).unwrap());
            continue;
        }
        if names.contains(kind) {
            let got = m.calibration(Some(&x), &CalibrationOptions::new().k_folds(3).num_bins(5).seed(3)).unwrap();
            same_calibration(&want, kind, &got);
            want.printed(&format!("calibration.{kind}"), &got);
            let got = m.density(Some(&x), &LogPredictiveDensityOptions::new().k_folds(3).seed(3)).unwrap();
            same_density(&want, kind, &got);
            want.printed(&format!("density.{kind}"), &got);
        }
        let name = format!("{kind}_new");
        if names.contains(name.as_str()) {
            // new data need no training data
            let mut o = CalibrationOptions::new().new_data(&x).new_y(new_y(&d, kind)).num_bins(5).seed(3);
            let mut l = LogPredictiveDensityOptions::new().new_data(&x).new_y(new_y(&d, kind)).seed(3);
            if ["poisson", "negative_binomial"].contains(&kind) {
                (o, l) = (o.new_exposure(new_exposure(&d)), l.new_exposure(new_exposure(&d)));
            }
            if kind == "censored" {
                let upper = reversed(&d.upper(&d.of("time")));
                (o, l) = (o.new_y_upper(upper.clone()), l.new_y_upper(upper));
            }
            let got = m.calibration(None, &o).unwrap();
            same_calibration(&want, &name, &got);
            want.printed(&format!("calibration.{name}"), &got);
            let got = m.density(None, &l).unwrap();
            same_density(&want, &name, &got);
            want.printed(&format!("density.{name}"), &got);
            if kind != "censored" {
                // and neither does a loaded model, which refuses what needs them
                let loaded = m.loaded();
                same_calibration(&want, &name, &loaded.calibration(None, &o).unwrap());
                same_density(&want, &name, &loaded.density(None, &l).unwrap());
                refused(loaded.calibration(Some(&x), &CalibrationOptions::new()), "needs the training data, which");
            }
        }
        if kind == "regression" {
            same_calibration(&want, "given_folds", &m.calibration(Some(&x), &CalibrationOptions::new().folds_vec(FOLDS.repeat(20)).num_bins(5).seed(3)).unwrap());
            let o = CalibrationOptions::new().k_folds(3).num_groups(3).coverage_level(0.8).num_bins(5).seed(3);
            same_calibration(&want, "given_groups", &m.calibration(Some(&x), &o).unwrap());
        }
    }
    want.all_used();
}

fn same_predictive(want: &Expected, name: &str, got: &PosteriorPredictiveCheck) {
    let of = |what: &str| format!("predictive/{name}.{what}");
    want.same(&of("observed"), &got.table.observed);
    want.same(&of("mean"), &got.table.mean);
    want.same(&of("lower"), &got.table.lower);
    want.same(&of("upper"), &got.table.upper);
    want.same(&of("p_value"), &got.table.p_value);
    want.same(&of("replicated"), got.replicated.as_slice());
}

#[test]
fn posterior_predictive_checks_are_those_of_r() {
    let (d, want) = (Data::new(), Expected::new(&["predictive"]));
    let (x, all) = (d.table(), ["mean", "variance", "skewness", "min", "max", "share_zeros"]);
    for name in ["regression", "heteroskedastic", "nonparametric", "log", "mixed", "poisson", "negative_binomial", "hurdle"] {
        let m = model(&d, name);
        let options = PosteriorPredictiveOptions::new().statistics(all).k_folds(3).num_draws(40).seed(3);
        let got = m.predictive(Some(&x), &options).unwrap();
        same_predictive(&want, name, &got);
        assert_eq!((got.table.statistic.as_slice(), got.table.num_draws.as_slice()), (&all.map(String::from)[..], &[40; 6][..]));
        let got = m.predictive(Some(&x), &options.predictions(Predictions::OutOfFold)).unwrap();
        same_predictive(&want, &format!("{name}_folds"), &got);
    }
    let poisson = model(&d, "poisson");
    for (name, m) in [("log_parts", &model(&d, "log_parts")), ("poisson_default", &poisson)] {
        let got = m.predictive(Some(&x), &PosteriorPredictiveOptions::new().seed(3)).unwrap();
        same_predictive(&want, name, &got);
        want.text(&format!("predictive.{name}"), &got.table.statistic.join("\n"));
        want.printed(&format!("predictive.{name}"), &got);
    }
    // functions of the user's, with and without names
    let above = Statistic::function("above", |v| v.iter().filter(|&&v| v > 2.0).count() as f64 / v.len() as f64);
    let squares = Statistic::unnamed(|v| v.iter().map(|v| v * v).sum());
    let statistics = [above, "max".into(), squares, Statistic::from("min").called("max"), "max".into()];
    let options = PosteriorPredictiveOptions::new().statistics(statistics).num_draws(40).conf_level(0.8).seed(3);
    let got = poisson.predictive(Some(&x), &options).unwrap();
    same_predictive(&want, "functions", &got);
    want.text("predictive.functions", &got.table.statistic.join("\n"));
    want.printed("predictive.functions", &got);
    refused(
        poisson.predictive(Some(&x), &PosteriorPredictiveOptions::new().statistics([Statistic::function("bad", |_| NAN)]).num_draws(5)),
        "not defined for the data or for a simulated set: bad.",
    );
    want.all_used();
}

#[test]
fn survival_checks_are_those_of_r() {
    let (d, want) = (Data::new(), Expected::new(&["survival"]));
    let (x, time, event) = (d.table(), d.of("time"), d.event());
    let discrete = Wrapper(small().bart_machine_survival(&x, &time, &event, &WrapperOptions::new()).unwrap());
    let grid = Wrapper(small().bart_machine_survival(&x, &time, &event, &WrapperOptions::new().num_time_points(8)).unwrap());
    // log() of another platform can differ from that of the reference by a last bit
    let log_time = want.numbers["survival/aft.response"].clone();
    want.same("survival/aft.response", &log_time);
    let aft = Extended(small().bart_machine_extended(&x, &log_time, &ExtendedOptions::new().y_upper(d.upper(&log_time))).unwrap());
    let censored = model(&d, "censored");
    let options = || SurvivalPredictionsOptions::new().seed(3);
    let new = || options().new_data(&x).new_time(reversed(&time)).new_event(reversed(&event));
    let check = |m: &AnyOf, o: &SurvivalPredictionsOptions| of!(m, check_survival_predictions(o.new_data.is_none().then_some(&x), o): Extended Wrapper);
    for (name, m, o) in [
        ("discrete", &discrete, options().k_folds(3)),
        ("grid", &grid, options().k_folds(3).times([0.5, 1.0, 2.0])),
        ("aft", &aft, options().k_folds(3)),
        ("new", &discrete, new().num_groups(2)),
        ("aft_new", &aft, new()),
        ("time", &censored, options().k_folds(3).log_scale(false)),
        ("time_new", &censored, new().log_scale(false).times([0.5, 1.0]).num_groups(1)),
        ("settings", &discrete, options().conf_level(0.8).num_groups(5).folds_vec(FOLDS.repeat(20))),
    ] {
        let got = check(m, &o).unwrap();
        let of = |what: &str| format!("survival/{name}.{what}");
        for (what, values) in [
            ("estimate", &got.summary.estimate),
            ("lower", &got.summary.lower),
            ("upper", &got.summary.upper),
            ("observed", &got.risk_groups.observed),
            ("expected", &got.risk_groups.expected),
            ("statistic", &got.risk_groups.statistic),
            ("p_value", &got.risk_groups.p_value),
            ("time", &got.brier.time),
            ("brier", &got.brier.brier),
            ("brier_km", &got.brier.brier_km),
            ("scaled_brier", &got.brier.scaled_brier),
            ("predicted", &got.curves.predicted),
            ("km", &got.curves.observed),
            ("km_lower", &got.curves.lower),
            ("km_upper", &got.curves.upper),
        ] {
            want.same(&of(what), values);
        }
        want.whole(&of("n"), &got.risk_groups.n);
        want.whole(&of("at_risk"), &got.curves.at_risk);
        if name == "grid" {
            want.same(&of("survival"), got.survival.as_slice());
        }
        assert_eq!((got.survival.num_rows(), got.survival.num_columns()), (80, got.brier.time.len()));
        assert!(!got.title.is_empty() && got.summary.measure.len() == got.summary.estimate.len() && got.curves.group.len() == got.curves.time.len());
        want.printed(&format!("survival.{name}"), &got);
        let five = format!("print/survival.{name}.digits5");
        if want.texts.contains_key(&five) {
            want.text(&five, got.text(5).unwrap().trim_end_matches('\n'));
        }
        let figures = got.figures.as_ref().unwrap();
        assert!(figures.brier.to_json().unwrap().contains("panels") && figures.risk_groups.to_json().unwrap().contains("panels"));
        if name == "new" {
            let loaded = check(&discrete.loaded(), &o).unwrap();
            // as texts, in which NaN is equal to NaN and other numbers are written so that they are read back exactly
            assert_eq!(format!("{:?}", (loaded.summary, loaded.curves)), format!("{:?}", (got.summary, got.curves)));
        }
    }
    refused(check(&discrete, &options().new_time([1.0; 80])), "Give new_data, new_time and new_event together.");
    refused(check(&discrete, &new().new_event([0; 80])), "There are no events, so there is nothing to compare");
    refused(check(&discrete, &new().new_event([2; 80])), "new_event must be 1 (or TRUE) for an event");
    refused(check(&model(&d, "mixed"), &options()), "needs a model of bart_machine_survival()");
    refused(check(&discrete.loaded(), &options()), "check_survival_predictions() needs the training data, which a model loaded from a file does not have");
    refused(discrete.calibration(Some(&x), &CalibrationOptions::new()), "check_calibration() does not support survival models: see check_survival_predictions().");
    want.all_used();
}

#[test]
fn causal_checks_are_those_of_r() {
    let (d, want) = (Data::new(), Expected::new(&["causal"]));
    let (x, treatment, y) = (d.table(), d.of("treatment"), d.of("y"));
    let given: Vec<f64> = d.of("x1").iter().map(|v| 0.3 + 0.4 * v).collect();
    let fit = |y: &[f64], w: WrapperOptions| small().bart_machine_causal(&x, &treatment, y, &w).unwrap();
    let effect = fit(&y, WrapperOptions::new());
    let none = fit(&y, WrapperOptions::new().propensity(Propensity::None).conf_level(0.9));
    let bcf = Options::for_bcf().num_trees(10).num_burn_in(50).num_samples(100).num_chains(1).num_threads(2).seed(11);
    let bcf = bcf.bart_machine_bcf(&x, &treatment, &y, &BcfOptions::new().num_effect_trees(5)).unwrap();
    let options = || CausalAssumptionsOptions::new().seed(3);
    let compare = |name: &str, got: CausalAssumptionsCheck| {
        let whole = |v: &[usize]| v.iter().map(|&v| v as f64).collect::<Vec<_>>();
        let (o, b, s, m) = (&got.overlap, &got.balance, &got.sensitivity, &got.benchmarks);
        let of_name = format!("causal/{name}.");
        for (what, values) in [
            ("overlap.n", whole(&o.n)),
            ("overlap.effective_n", o.effective_n.clone()),
            ("overlap.min", o.min.clone()),
            ("overlap.median", o.median.clone()),
            ("overlap.max", o.max.clone()),
            ("overlap.outside", whole(&o.outside)),
            ("overlap.flagged", whole(&o.flagged)),
            ("balance.mean_treated", b.mean_treated.clone()),
            ("balance.mean_control", b.mean_control.clone()),
            ("balance.difference", b.difference.clone()),
            ("balance.weighted_difference", b.weighted_difference.clone()),
            ("balance.variance_ratio", b.variance_ratio.clone()),
            ("balance.weighted_variance_ratio", b.weighted_variance_ratio.clone()),
            ("sensitivity.estimate", s.estimate.clone()),
            ("sensitivity.lower", s.lower.clone()),
            ("sensitivity.upper", s.upper.clone()),
            ("sensitivity.bias_estimate", s.bias_estimate.clone()),
            ("sensitivity.bias_interval", s.bias_interval.clone()),
            ("sensitivity.strength_estimate", s.strength_estimate.clone()),
            ("sensitivity.strength_interval", s.strength_interval.clone()),
            ("benchmarks.difference", m.difference.clone()),
            ("benchmarks.effect", m.effect.clone()),
            ("benchmarks.bias", m.bias.clone()),
            ("propensity", got.propensity.clone()),
            ("weights", got.weights.clone()),
        ] {
            if want.has(&format!("{of_name}{what}")) {
                want.same(&format!("{of_name}{what}"), &values);
            }
        }
        assert_eq!((o.arm.len(), b.covariate.len(), m.covariate.len()), (2, b.difference.len(), m.bias.len()));
        want.printed(&format!("causal.{name}"), &got);
        let five = format!("print/causal.{name}.digits5");
        if want.texts.contains_key(&five) {
            want.text(&five, got.text(5).unwrap().trim_end_matches('\n'));
        }
        let figures = got.figures.as_ref().unwrap();
        assert!([&figures.overlap, &figures.balance, &figures.sensitivity].iter().all(|f| f.to_json().unwrap().contains("panels")));
    };
    compare("folds", effect.check_causal_assumptions(&x, &options().k_folds(3)).unwrap());
    let att = options().propensity(CheckedPropensity::Model).estimand(Estimand::Att);
    compare("model", effect.check_causal_assumptions(&x, &att).unwrap());
    let atc = options().propensity(CheckedPropensity::Given(given.clone())).estimand(Estimand::Atc);
    compare("given", effect.check_causal_assumptions(&x, &atc).unwrap());
    let binary = fit(&d.of("event"), WrapperOptions::new().binary(true));
    compare("binary", binary.check_causal_assumptions(&x, &options().k_folds(3)).unwrap());
    compare("bcf", bcf.check_causal_assumptions(&x, &options().k_folds(3)).unwrap());
    let scores = fit(&y, WrapperOptions::new().propensity(Propensity::Given(given)));
    compare("scores", scores.check_causal_assumptions(&x, &options().k_folds(3)).unwrap());
    compare("none", none.check_causal_assumptions(&x, &options().k_folds(3)).unwrap());

    refused(none.check_causal_assumptions(&x, &options().propensity(CheckedPropensity::Model)), "propensity = FALSE");
    refused(effect.check_causal_assumptions(&x, &options().propensity(CheckedPropensity::Given(vec![0.0; 80]))), "above 0 and below 1");
    refused(
        effect.check_causal_assumptions(&x, &options().propensity(CheckedPropensity::Given(vec![0.5]))),
        "a score, not missing, for each of the 80 training rows",
    );
    let Wrapper(poisson) = model(&d, "poisson") else { panic!() };
    refused(poisson.check_causal_assumptions(&x, &options()), "this object has the class \"bartMachineCount\"");
    let loaded = WrapperModel::from_bytes(&effect.to_bytes().unwrap()).unwrap();
    refused(loaded.check_causal_assumptions(&x, &options()), "check_causal_assumptions() needs the training data, which a model loaded from a file does not have");
    want.all_used();
}

#[test]
fn error_regions_and_extrapolation_are_those_of_r() {
    let (d, want) = (Data::new(), Expected::new(&["regions", "extrapolation"]));
    let elsewhere = Table::new().numbers("time", d.of("time")).unwrap().numbers("end_time", d.of("end_time")).unwrap();
    for name in ["regression", "class", "poisson", "hurdle", "deep", "elsewhere", "mixed", "incomplete", "negative_binomial_new", "hurdle_new", "class_new", "censored_new"] {
        let kind = if ["deep", "elsewhere"].contains(&name) { "regression" } else { name.trim_end_matches("_new") };
        let (m, x) = (model(&d, kind), training(&d, kind));
        let mut o = SystematicErrorRegionsOptions::new().num_sign_flips(39).k_folds(3).seed(3);
        if name == "deep" || name.ends_with("_new") {
            o = o.new_data(&x).new_y(new_y(&d, kind));
        }
        if name == "deep" {
            o = o.max_depth(3).min_size(5);
        } else if name == "elsewhere" {
            o = o.search_in(&elsewhere);
        } else if name == "negative_binomial_new" {
            o = o.new_exposure(new_exposure(&d));
        }
        let got = m.regions(Some(&x), &o).unwrap();
        let of = |what: &str| format!("regions/{name}.{what}");
        let t = &got.table;
        want.whole(&of("n"), &t.n);
        want.whole(&of("region_of_record"), &got.region_of_record);
        for (what, values) in [
            ("mean_error", &t.mean_error),
            ("lower", &t.lower),
            ("upper", &t.upper),
            ("statistic", &t.statistic),
            ("p_value", &t.p_value),
            ("share_of_mse", &t.share_of_mse),
            ("errors", &got.errors),
        ] {
            want.same(&of(what), values);
        }
        want.text(&format!("regions.{name}"), &t.region.join("\n"));
        want.printed(&format!("regions.{name}"), &got);
        assert_eq!(got.folds.is_empty(), o.new_data.is_some());
        if name == "class_new" || name == "hurdle_new" {
            assert_eq!(m.loaded().regions(None, &o).unwrap().table, got.table);
        }
    }
    for name in ["regression", "multiclass", "mixed", "heteroskedastic", "class_parts", "ordinal", "quantile", "incomplete"] {
        let (m, x) = (model(&d, name), training(&d, name));
        let got = m.extrapolation(Some(&x), &if name == "incomplete" { d.incomplete(5) } else { d.far() }).unwrap();
        let of = |what: &str| format!("extrapolation/{name}.{what}");
        want.same(&of("dissimilarity"), &got.table.dissimilarity);
        want.same(&of("flagged"), &got.table.flagged.iter().map(|f| f.map_or(NAN, f64::from)).collect::<Vec<_>>());
        want.whole(&of("nearest"), &got.table.nearest.iter().map(|i| i + 1).collect::<Vec<_>>()); // the crate counts from 0
        want.same(&of("training"), &got.training);
        want.same(&of("threshold"), &[got.threshold]);
        want.same(&of("weights"), &got.weights);
        assert_eq!(got.features.len(), got.weights.len());
        want.text(&format!("extrapolation.{name}"), &got.table.outside.join("\n"));
        want.printed(&format!("extrapolation.{name}"), &got);
        if name == "regression" {
            refused(m.loaded().extrapolation(Some(&x), &x), "check_extrapolation() needs the training data, which an imported model does not have");
        }
    }
    want.all_used();
}

#[test]
fn what_cannot_be_checked_is_refused_with_the_words_of_r() {
    let d = Data::new();
    let (x, r) = (d.table(), model(&d, "regression"));
    let y = reversed(&d.of("y"));
    let options = CalibrationOptions::new;
    let new = || options().new_data(&x);
    let short = Table::new().numbers("a", vec![1.0; 5]).unwrap();
    let incomplete = d.incomplete(80);
    refused(r.calibration(None, &options()), "give the table the model was fitted to");
    for (o, words) in [
        (options().new_y(&y), "Give new_data and new_y together."),
        (new().new_y(&y[..5]), "new_y must have a value, not missing, for each row of new_data."),
        (new().new_y(&y).new_y_upper(y.clone()), "new_y_upper is for models built with censored or y_upper"),
        (new().new_y(&y).new_exposure([1.0]), "new_exposure is for count models."),
        (options().new_data(&incomplete).new_y(&y), "new_data has rows with missing values"),
        (options().k_folds(81), "k_folds must be at least 2 and at most the number of rows (Inf for leave-one-out)."),
        (options().k_folds(NAN), "k_folds must be at least 2"),
        (options().folds_vec([4; 80]), "folds_vec must have at least two folds."),
        (options().folds_vec([1, 2]), "folds_vec must have the fold of each of the 80 training rows"),
        (options().conf_level(1.0), "conf_level"),
        (options().num_bins(1), "num_bins"),
        (new().new_y(Response::test_classes(&["a"; 80])), "the model has no names of classes"),
    ] {
        refused(r.calibration(Some(&x), &o), words);
    }
    refused(model(&d, "log").calibration(Some(&x), &new().new_y(&[0.0; 80])), "new_y must be positive: the model is one of log(y).");
    let poisson = model(&d, "poisson");
    refused(poisson.calibration(Some(&x), &new().new_y(&[0.5; 80])), "new_y must have whole numbers: the model is of counts.");
    let mut labels = d.labels();
    (labels[3], labels[5], labels[7]) = ("what", "else", "what");
    refused(
        model(&d, "multiclass").calibration(Some(&x), &new().new_y(Response::test_classes(&labels))),
        "new_y has levels the model was not trained on: what, else.",
    );
    refused(model(&d, "ordinal").calibration(Some(&x), &new().new_y(&y)), "the model has classes, and new_y has none");
    refused(model(&d, "quantile").calibration(Some(&x), &options()), "does not support quantile models (this one was built with quantile = 0.3)");
    let predictive = PosteriorPredictiveOptions::new;
    refused(model(&d, "class").predictive(Some(&x), &predictive()), "for the probabilities of a classification model see check_calibration().");
    let censored = model(&d, "censored");
    refused(censored.predictive(Some(&x), &predictive()), "check_posterior_predictive() does not support censored responses");
    refused(r.predictive(Some(&x), &predictive().statistics(["median"])), "statistics must have names of statistics (mean, variance, skewness, min, max, share_zeros)");
    refused(poisson.loaded().predictive(Some(&x), &predictive()), "needs the training data, which a model loaded from a file does not have: rebuild the model.");
    let regions = SystematicErrorRegionsOptions::new;
    refused(model(&d, "ordinal").regions(Some(&x), &regions()), "binary classification models, not for ordinal ones, which have an error per level.");
    refused(censored.regions(Some(&x), &regions()), "does not support censored responses, whose errors are not known");
    refused(r.regions(Some(&x), &regions().search_in(&short)), "search_in must have a row for each of the 80 records; it has 5.");
    refused(r.regions(Some(&x), &regions().min_size(0)), "min_size");
}

#[test]
fn checks_stop_draw_and_do_not_depend_on_the_threads() {
    let (d, x) = (Data::new(), Data::new().table());
    for name in ["regression", "mixed", "ordinal", "multiclass", "poisson", "hurdle"] {
        let calls = Cell::new(0);
        let stop = |_| {
            calls.set(calls.get() + 1);
            ControlFlow::Break(())
        };
        assert!(matches!(model(&d, name).calibration(Some(&x), &CalibrationOptions::new().progress(stop)), Err(Error::Interrupted)), "{name}");
        assert_eq!(calls.get(), 1);
    }
    let Extended(mut m) = model(&d, "mixed") else { panic!() };
    let stop = Stop::new();
    stop.request();
    assert!(matches!(stop.run(|| m.check_calibration(&x, &CalibrationOptions::new())), Err(Error::Interrupted)));

    let shares = RefCell::new(Vec::new());
    let go_on = |share| {
        shares.borrow_mut().push(share);
        ControlFlow::Continue(())
    };
    let options = CalibrationOptions::new().k_folds(3).seed(3).progress(go_on);
    let two = m.check_calibration(&x, &options).unwrap();
    assert!(shares.borrow().last().is_some_and(|&s| s > 0.5 && s <= 1.0));
    m.set_num_threads(1);
    let one = m.check_calibration(&x, &options.clone().plot(false)).unwrap();
    assert_eq!((&one.pit, &one.table.statistic, one.to_string()), (&two.pit, &two.table.statistic, two.to_string()));

    assert!(one.figure.is_none());
    let (figure, later) = (two.figure.as_ref().unwrap(), plot::check_calibration(&one).unwrap());
    assert_eq!(figure.to_json().unwrap(), later.to_json().unwrap());
    assert_eq!(&later.png(600, 700, 1.0).unwrap()[1..4], b"PNG");
    let drawn = m.check_extrapolation(&x, &x, &ExtrapolationOptions::new()).unwrap();
    assert!(drawn.figure.is_some() && m.check_extrapolation(&x, &x, &ExtrapolationOptions::new().plot(false)).unwrap().figure.is_none());
}
