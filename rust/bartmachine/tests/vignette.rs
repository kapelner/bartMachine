//! The vignette, `rust/docs/vignette.md` (the counterpart of R's vignette): its code, run, and its numbers, compared with R's.
//!
//! Every block of Rust in the vignette is here, word for word, in the order of the vignette (a test checks that), and each is followed by
//! `end_block(...)`. What a block prints (`println!` is redefined below to collect it) must be the output shown under it in the vignette, and every
//! number that it prints must equal, as text, the next of the numbers that the same block of R's vignette printed
//! (`bindings/vignette/r_outputs.txt`, which has a block per code block of `R/vignettes/bartMachine.Rnw`, under "##### line N").
//!
//! The vignette builds a few hundred models, so this test is ignored by default:
//!
//! ```sh
//! cargo test --release --test vignette -- --ignored --nocapture
//! ```
//!
//! With `VIGNETTE_OUTPUTS=<file>` it writes the outputs it found there, for updating the vignette after a change.
#![allow(clippy::needless_range_loop)]

use std::cell::RefCell;
use std::path::{Path, PathBuf};

thread_local! {
    static PRINTED: RefCell<String> = const { RefCell::new(String::new()) };
    static OUTPUTS: RefCell<Vec<(String, Vec<usize>)>> = const { RefCell::new(Vec::new()) };
}

// what the blocks print goes to PRINTED
macro_rules! println {
    ($($arg:tt)*) => {{
        let line = format!($($arg)*);
        std::io::Write::write_all(&mut std::io::stdout(), format!("{line}\n").as_bytes()).unwrap();
        PRINTED.with(|p| { p.borrow_mut().push_str(&line); p.borrow_mut().push('\n'); });
    }};
}

/// The end of a block of the vignette, whose output is compared with that of the blocks of R's vignette at these lines
fn end_block(r_lines: &[usize]) {
    let printed = PRINTED.with(|p| std::mem::take(&mut *p.borrow_mut()));
    OUTPUTS.with(|o| o.borrow_mut().push((printed, r_lines.to_vec())));
}

fn repository() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../..").canonicalize().unwrap()
}

/// The numbers of a text, without the indices of R's vectors and matrices ([1], [1,]) and the digits in names (X1, M_bore)
fn number_tokens(text: &str) -> Vec<String> {
    let mut cleaned = String::new();
    let mut rest = text;
    // [1], [12,], [,2]
    while let Some(start) = rest.find('[') {
        cleaned.push_str(&rest[..start]);
        let after = &rest[start + 1..];
        match after.find(']') {
            Some(end) if after[..end].chars().all(|c| c.is_ascii_digit() || c == ',') => {
                cleaned.push(' ');
                rest = &after[end + 1..];
            }
            _ => {
                cleaned.push('[');
                rest = after;
            }
        }
    }
    cleaned.push_str(rest);
    let chars: Vec<char> = cleaned.chars().collect();
    let word = |c: char| c.is_alphanumeric() || c == '_' || c == '.' || c == '-';
    let mut tokens = Vec::new();
    let mut i = 0;
    while i < chars.len() {
        let starts = chars[i].is_ascii_digit() || (chars[i] == '-' && i + 1 < chars.len() && chars[i + 1].is_ascii_digit());
        if starts && (i == 0 || !word(chars[i - 1])) {
            let mut j = i + 1;
            while j < chars.len() && (chars[j].is_ascii_digit() || chars[j] == '.' || chars[j] == 'e' || chars[j] == 'E'
                || ((chars[j] == '-' || chars[j] == '+') && (chars[j - 1] == 'e' || chars[j - 1] == 'E')))
            {
                j += 1;
            }
            if j >= chars.len() || !(word(chars[j]) || chars[j] == ']') {
                tokens.push(chars[i..j].iter().collect::<String>().trim_end_matches('.').to_string());
            }
            i = j;
        } else {
            i += 1;
        }
    }
    tokens
}

/// The text with the time of a summary's "built in X secs" (or mins) replaced, as it differs from run to run
fn mask_build_time(text: &str) -> String {
    let mut out = String::new();
    let mut rest = text;
    while let Some(i) = rest.find("built in ") {
        out.push_str(&rest[..i + 9]);
        rest = &rest[i + 9..];
        let end = rest.find(|c: char| !(c.is_ascii_digit() || c == '.')).unwrap_or(rest.len());
        if end > 0 && (rest[end..].starts_with(" secs") || rest[end..].starts_with(" mins")) {
            out.push_str("TIME");
            rest = &rest[end..];
        }
    }
    out.push_str(rest);
    out
}

/// The numbers that R's vignette printed in the block of code at this line of bartMachine.Rnw
fn r_tokens(r_outputs: &str, line: usize) -> Vec<String> {
    // a line may have a header without code too (the file lists the blocks again): the block is the header followed by code and outputs
    let header = format!("##### line {line} (");
    for (start, _) in r_outputs.match_indices(&header) {
        let block = &r_outputs[start..];
        let next = block[1..].find("\n##### line ").map_or(block.len(), |e| e + 1);
        if let Some(now) = block[..next].find("\n----- now\n") {
            return number_tokens(&mask_build_time(&block[now + "\n----- now\n".len()..next]));
        }
    }
    panic!("r_outputs.txt has no block at line {line}")
}

/// The blocks of a language in a Markdown file, each with the output block (```text) that follows it, if any
fn blocks_of(markdown: &str, language: &str) -> Vec<(String, Option<String>)> {
    let mut out: Vec<(String, Option<String>)> = Vec::new();
    let mut lines = markdown.lines().peekable();
    let mut last_was_code = false;
    while let Some(line) = lines.next() {
        let fence = line.trim_end();
        if fence == format!("```{language}") || fence == "```text" {
            let mut body = String::new();
            for l in lines.by_ref() {
                if l.trim_end() == "```" {
                    break;
                }
                body.push_str(l);
                body.push('\n');
            }
            if fence == "```text" {
                if last_was_code {
                    out.last_mut().unwrap().1 = Some(body);
                }
                last_was_code = false;
            } else {
                out.push((body, None));
                last_was_code = true;
            }
        } else if !line.trim().is_empty() {
            last_was_code = false;
        }
    }
    out
}

/// Checks that the blocks of Rust of the vignette are in this file, in their order and word for word (but for the indentation)
fn same_code(vignette: &[(String, Option<String>)]) {
    let source = std::fs::read_to_string(Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/vignette.rs")).unwrap();
    let here: Vec<&str> = source.lines().map(str::trim).collect();
    let mut from = 0;
    for (i, (code, _)) in vignette.iter().enumerate() {
        let wanted: Vec<&str> = code.lines().map(str::trim).collect();
        let found = (from..here.len().saturating_sub(wanted.len() - 1)).find(|&k| here[k..k + wanted.len()] == wanted[..]);
        let k = found.unwrap_or_else(|| panic!("block {} of the vignette is not in tests/vignette.rs (after line {from}):\n{code}", i + 1));
        from = k + wanted.len();
    }
}

/// After the run: the outputs against those of the vignette and R's numbers
fn compare(vignette: &[(String, Option<String>)]) {
    let r_outputs = std::fs::read_to_string(repository().join("bindings/vignette/r_outputs.txt")).unwrap();
    let outputs = OUTPUTS.with(|o| o.borrow().clone());
    assert_eq!(outputs.len(), vignette.len(), "the test has {} blocks and the vignette {}", outputs.len(), vignette.len());
    if let Ok(file) = std::env::var("VIGNETTE_OUTPUTS") {
        let all: Vec<String> = outputs.iter().enumerate().map(|(i, (o, _))| format!("----- block {}\n{o}", i + 1)).collect();
        std::fs::write(file, all.join("")).unwrap();
    }
    let mut problems = Vec::new();
    for (i, ((printed, lines), (_, shown))) in outputs.iter().zip(vignette).enumerate() {
        if mask_build_time(printed) != mask_build_time(shown.as_deref().unwrap_or("")) {
            problems.push(format!("block {}: the vignette shows\n{}\nand the code printed\n{printed}", i + 1, shown.as_deref().unwrap_or("(nothing)")));
        }
        if lines.is_empty() {
            continue;
        }
        let r: Vec<String> = lines.iter().flat_map(|&l| r_tokens(&r_outputs, l)).collect();
        let mut position = 0;
        for t in number_tokens(&mask_build_time(printed)) {
            match r[position..].iter().position(|x| *x == t) {
                Some(k) => position += k + 1,
                None => {
                    problems.push(format!("block {} (R's lines {lines:?}): {t} is not among R's numbers {:?}", i + 1, &r[position..]));
                    break;
                }
            }
        }
    }
    assert!(problems.is_empty(), "{}", problems.join("\n\n"));
}

#[test]
fn tokens_of_r_and_rust() {
    assert_eq!(number_tokens("[1]  9.48 -0.5 X1 M_bore [2,] 1e-05 (4 chains)"), ["9.48", "-0.5", "1e-05", "4"]);
}

#[test]
#[ignore = "builds a few hundred models: cargo test --release --test vignette -- --ignored"]
fn vignette() -> Result<(), Box<dyn std::error::Error>> {
    let markdown = std::fs::read_to_string(repository().join("rust/docs/vignette.md"))?;
    let blocks = blocks_of(&markdown, "rust");
    same_code(&blocks);
    // the figures go to the target directory: the engine writes PNG files without compression, and `docs/vignette_tool.py figures` puts
    // compressed copies beside the vignette
    let figures = Path::new(env!("CARGO_TARGET_TMPDIR")).join("vignette");
    std::fs::create_dir_all(&figures)?;
    std::env::set_current_dir(&figures)?;

    // BLOCKS
    use bartmachine::{bart_machine_load, plot, CountType, Folds, Grid, GridPoint, Interval, Model, Options, Response, Selection, Table};
    use std::path::Path;
    end_block(&[]);

    let num_threads: usize = std::env::var("OMP_NUM_THREADS").ok().and_then(|n| n.parse().ok()).unwrap_or(4);
    let options = Options::new().num_threads(num_threads);
    end_block(&[]);

    #[derive(Clone)]
    enum Column {
        Numbers(Vec<f64>),
        Factor(Vec<Option<String>>),
    }
    #[derive(Clone)]
    struct Frame {
        names: Vec<String>,
        columns: Vec<Column>,
    }
    fn read_csv(path: &Path) -> Frame {
        let text = std::fs::read_to_string(path).unwrap();
        let mut lines = text.lines().map(|l| l.split(',').map(|f| f.trim_matches('"').to_string()).collect::<Vec<_>>());
        let names = lines.next().unwrap();
        let rows: Vec<Vec<String>> = lines.collect();
        let columns = (0..names.len())
            .map(|j| {
                let texts: Vec<&str> = rows.iter().map(|r| r[j].as_str()).collect();
                if texts.iter().all(|t| t.is_empty() || t.parse::<f64>().is_ok()) {
                    Column::Numbers(texts.iter().map(|t| t.parse().unwrap_or(f64::NAN)).collect())
                } else {
                    Column::Factor(texts.iter().map(|t| (!t.is_empty()).then(|| t.to_string())).collect())
                }
            })
            .collect();
        Frame { names, columns }
    }
    impl Frame {
        fn numbers(&self, name: &str) -> Vec<f64> {
            match &self.columns[self.names.iter().position(|n| n == name).unwrap()] {
                Column::Numbers(v) => v.clone(),
                Column::Factor(_) => panic!("{name} is a factor"),
            }
        }
        fn labels(&self, name: &str) -> Vec<String> {
            match &self.columns[self.names.iter().position(|n| n == name).unwrap()] {
                Column::Factor(v) => v.iter().map(|l| l.clone().unwrap()).collect(),
                Column::Numbers(_) => panic!("{name} is numeric"),
            }
        }
        fn num_rows(&self) -> usize {
            match &self.columns[0] {
                Column::Numbers(v) => v.len(),
                Column::Factor(v) => v.len(),
            }
        }
        fn is_missing(&self, i: usize) -> bool {
            self.columns.iter().any(|c| match c {
                Column::Numbers(v) => v[i].is_nan(),
                Column::Factor(v) => v[i].is_none(),
            })
        }
        fn rows(&self, rows: &[usize]) -> Frame {
            let columns = self
                .columns
                .iter()
                .map(|c| match c {
                    Column::Numbers(v) => Column::Numbers(rows.iter().map(|&i| v[i]).collect()),
                    Column::Factor(v) => Column::Factor(rows.iter().map(|&i| v[i].clone()).collect()),
                })
                .collect();
            Frame { names: self.names.clone(), columns }
        }
        fn without(&self, dropped: &[&str]) -> Frame {
            let keep: Vec<usize> = (0..self.names.len()).filter(|&j| !dropped.contains(&self.names[j].as_str())).collect();
            Frame { names: keep.iter().map(|&j| self.names[j].clone()).collect(), columns: keep.iter().map(|&j| self.columns[j].clone()).collect() }
        }
        fn table(&self) -> bartmachine::Result<Table<'static>> {
            let mut table = Table::new();
            for (name, column) in self.names.iter().zip(&self.columns) {
                table = match column {
                    Column::Numbers(v) => table.numbers(name, v.clone())?,
                    Column::Factor(v) => table.factor_with_missing(name, v)?,
                };
            }
            Ok(table)
        }
    }
    let data = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../bindings/vignette/data");
    end_block(&[]);

    let automobile = read_csv(&data.join("automobile.csv"));
    let complete: Vec<usize> = (0..automobile.num_rows()).filter(|&i| !automobile.is_missing(i)).collect();
    let x = automobile.rows(&complete).without(&["log_price"]).table()?;
    let y = automobile.rows(&complete).numbers("log_price");
    println!("{} rows, {} columns", x.num_rows(), x.num_columns());
    end_block(&[]);

    let bart_machine = options.clone().seed(1).num_threads(4).bart_machine(&x, &y)?;
    end_block(&[]);

    fn round(x: f64, digits: usize) -> f64 {
        format!("{x:.digits$}").parse().unwrap()
    }
    fn r7(x: f64) -> f64 {
        format!("{x:.6e}").parse().unwrap()
    }
    end_block(&[]);

    println!("{}", bart_machine.summary()?);
    end_block(&[634]);

    fn k_fold_cv(options: &Options, x: &Table, y: &[f64], k_folds: usize) -> bartmachine::Result<String> {
        let y_hat = options.k_fold_cv(x, y, &Grid::new(), &Folds::KFolds(k_folds))?;
        let e = bartmachine::regression_errors(y, y_hat.column(0))?; // as R's k_fold_cv computes them
        Ok(format!("L1_err {}\nL2_err {}\nrmse {}\nPseudoRsq {}", r7(e.l1), r7(e.l2), r7(e.rmse), r7(e.pseudo_rsq)))
    }
    end_block(&[]);

    println!("{}", k_fold_cv(&options.clone().seed(1).num_chains(1), &x, &y, 10)?);
    end_block(&[686]);

    struct Cv {
        model: Model,
        best: GridPoint,
        grid: Vec<GridPoint>,
        oos_error: Vec<f64>,
    }
    fn fit_cv(options: &Options, x: &Table, y: &[f64], alpha_cvs: &[f64]) -> bartmachine::Result<Cv> {
        let mut grid = Vec::new();
        for &alpha in alpha_cvs {
            for k in [2.0, 3.0, 5.0] {
                for (nu, q) in [(3.0, 0.9), (3.0, 0.99), (10.0, 0.75)] {
                    for num_trees in [50, 200] {
                        grid.push(GridPoint { k: Some(k), nu: Some(nu), q: Some(q), alpha: Some(alpha), num_trees: Some(num_trees) });
                    }
                }
            }
        }
        let cv = options.clone().num_chains(1).k_fold_cv(x, y, &Grid::from_points(grid.clone()), &Folds::KFolds(5))?;
        let oos_error: Vec<f64> = (0..grid.len()).map(|g| bartmachine::regression_errors(y, cv.column(g)).map(|e| e.rmse)).collect::<bartmachine::Result<_>>()?;
        let best = grid[(0..grid.len()).fold(0, |b, g| if oos_error[g] < oos_error[b] { g } else { b })];
        let o = options.clone().num_threads(4).k(best.k.unwrap()).nu(best.nu.unwrap()).q(best.q.unwrap());
        let model = o.alpha(best.alpha.unwrap()).num_trees(best.num_trees.unwrap()).bart_machine(x, y)?;
        Ok(Cv { model, best, grid, oos_error })
    }
    end_block(&[]);

    let bart_machine_cv = fit_cv(&options.clone().seed(1), &x, &y, &[0.95])?;
    let best = bart_machine_cv.best;
    let (k, nu, q, m) = (best.k.unwrap(), best.nu.unwrap(), best.q.unwrap(), best.num_trees.unwrap());
    println!("bartMachine CV win: k: {k} nu, q: {nu}, {q} m: {m}");
    end_block(&[772]);

    let cv_options = options.clone().seed(1).k(k).nu(nu).q(q).num_trees(m);
    println!("{}", k_fold_cv(&cv_options.clone().num_chains(1), &x, &y, 10)?);
    end_block(&[796]);

    // as R prints a vector: with the same decimals for all, as many as one of them needs for 7 significant digits
    fn r_vector(values: &[f64]) -> String {
        let decimals = |v: f64| {
            let d = (6 - v.abs().log10().floor() as i32).max(0) as usize;
            if d == 0 { 0 } else { format!("{v:.d$}").split('.').nth(1).unwrap().trim_end_matches('0').len() }
        };
        let d = values.iter().map(|&v| decimals(v)).max().unwrap_or(0);
        values.iter().map(|v| format!("{v:.d$}")).collect::<Vec<_>>().join(" ")
    }
    end_block(&[]);

    let with_alpha = fit_cv(&options.clone().seed(1), &x, &y, &[0.5, 0.95])?;
    let lowest = |alpha: f64| {
        let errors = with_alpha.grid.iter().zip(&with_alpha.oos_error).filter(|(p, _)| p.alpha == Some(alpha)).map(|(_, e)| *e);
        errors.fold(f64::INFINITY, f64::min)
    };
    println!("      0.5      0.95\n{}", r_vector(&[lowest(0.5), lowest(0.95)]));
    end_block(&[811]);

    let first_seven = automobile.rows(&complete[..7]).without(&["log_price"]).table()?;
    println!("{}", r_vector(&bart_machine_cv.model.predict(&first_seven)?));
    end_block(&[882]);

    // numbers as R prints a column of a data frame: with the same decimals for all, as many as one of them needs for 7 significant digits, or all as
    // powers of ten if that takes more than 10 decimals
    fn test_column(values: &[f64]) -> Vec<String> {
        let decimals = |v: f64| {
            let d = if v == 0.0 || v.is_nan() { 0 } else { (6 - v.abs().log10().floor() as i32).max(0) as usize };
            if d == 0 { 0 } else { format!("{v:.d$}").split('.').nth(1).unwrap().trim_end_matches('0').len() }
        };
        let d = values.iter().map(|&v| decimals(v)).max().unwrap_or(0);
        let power = |v: f64| {
            let text = format!("{v:.6e}");
            let (mantissa, exponent) = text.split_once('e').unwrap();
            let exponent: i32 = exponent.parse().unwrap();
            format!("{mantissa}e{}{:02}", if exponent < 0 { '-' } else { '+' }, exponent.abs())
        };
        values.iter().map(|&v| if v.is_nan() { "NA".to_string() } else if d > 10 { power(v) } else { format!("{v:.d$}") }).collect()
    }
    // the tests of a check, their numbers as R prints them
    fn tests_table(checks: &bartmachine::AssumptionChecks) -> String {
        let column = |value: fn(&bartmachine::AssumptionTest) -> f64| test_column(&checks.tests.iter().map(value).collect::<Vec<_>>());
        let (statistic, df, p_value) = (column(|t| t.statistic), column(|t| t.df.unwrap_or(f64::NAN)), column(|t| t.p_value));
        let mut lines = vec![format!("{:>16} {:>13} {:>3} {:>12} {:>4}", "test", "statistic", "df", "p_value", "n")];
        for (i, t) in checks.tests.iter().enumerate() {
            lines.push(format!("{:>16} {:>13} {:>3} {:>12} {:>4}", t.test, statistic[i], df[i], p_value[i], t.n));
        }
        lines.join("\n")
    }
    end_block(&[]);

    let normality = bart_machine_cv.model.check_assumption_error_normality(&bartmachine::NormalityOptions::new())?;
    println!("{}", tests_table(&normality));
    std::fs::write("residuals_qq.png", normality.figure.as_ref().unwrap().png(800, 600, 1.0)?)?;
    end_block(&[913]);

    let variance = bart_machine_cv.model.check_assumption_homoskedasticity(&x, &bartmachine::HomoskedasticityOptions::new().seed(1))?;
    println!("{}", tests_table(&variance));
    std::fs::write("residuals.png", variance.figure.as_ref().unwrap().png(800, 600, 1.0)?)?;
    end_block(&[973]);

    let by_body_style = bartmachine::IndependenceOptions::new().groups(automobile.rows(&complete).labels("body_style")).seed(1);
    println!("{}", tests_table(&bart_machine_cv.model.check_assumption_independence(&by_body_style)?));
    end_block(&[1111]);

    let schools = read_csv(&data.join("independence_groups.csv"));
    let student_options = options.clone().num_chains(1).seed(7);
    let students = student_options.bart_machine(&schools.without(&["school", "score"]).table()?, &schools.numbers("score"))?;
    let by_school = bartmachine::IndependenceOptions::new().groups(schools.labels("school")).seed(7);
    println!("{}", tests_table(&students.check_assumption_independence(&by_school)?));
    end_block(&[1125]);

    let (held_out, held_in): (Vec<usize>, Vec<usize>) = (0..schools.num_rows()).partition(|i| i % 5 == 4);
    let (training, new_students) = (schools.rows(&held_in), schools.rows(&held_out));
    let (training_scores, new_scores) = (training.numbers("score"), new_students.numbers("score"));
    let plain_s = student_options.bart_machine(&training.without(&["school", "score"]).table()?, &training_scores)?;
    let per_school = bartmachine::ExtendedOptions::new().random_intercepts("school");
    let intercept_s = student_options.bart_machine_extended(&training.without(&["score"]).table()?, &training_scores, &per_school)?;
    let plain_mean = plain_s.predict(&new_students.without(&["school", "score"]).table()?)?;
    let intercept_prediction = intercept_s.predict(&new_students.without(&["score"]).table()?, 0.95, false)?;
    println!(
        "out-of-sample RMSE: plain {:.3}, random intercepts {:.3}",
        bartmachine::regression_errors(&new_scores, &plain_mean)?.rmse,
        bartmachine::regression_errors(&new_scores, &intercept_prediction["mean"].values)?.rmse
    );
    end_block(&[1147]);

    let readings = read_csv(&data.join("independence_order.csv"));
    let seed_eight = options.clone().num_chains(1).seed(8);
    let day_model = seed_eight.bart_machine(&readings.without(&["ozone"]).table()?, &readings.numbers("ozone"))?;
    let day_numbers: Vec<f64> = (1..=readings.num_rows()).map(|day| day as f64).collect();
    let by_day = bartmachine::IndependenceOptions::new().order(day_numbers).seed(8);
    println!("{}", tests_table(&day_model.check_assumption_independence(&by_day)?));
    end_block(&[1168]);

    let land_plots = read_csv(&data.join("independence_coordinates.csv"));
    let land = seed_eight.bart_machine(&land_plots.without(&["east", "north", "yield"]).table()?, &land_plots.numbers("yield"))?;
    let place = bartmachine::Matrix::from_columns(land_plots.num_rows(), 2, [land_plots.numbers("east"), land_plots.numbers("north")].concat());
    let by_place = bartmachine::IndependenceOptions::new().coordinates(place).seed(8);
    println!("{}", tests_table(&land.check_assumption_independence(&by_place)?));
    end_block(&[1183]);

    let model = &bart_machine_cv.model;
    let plots = model.plot_convergence_diagnostics(&[])?;
    std::fs::write("sigsqs.png", plots.sigsqs.unwrap().png(800, 600, 1.0)?)?;
    std::fs::write("acceptance.png", plots.mh_acceptance.unwrap().png(800, 600, 1.0)?)?;
    std::fs::write("tree_num_nodes.png", plots.num_nodes.unwrap().png(800, 600, 1.0)?)?;
    std::fs::write("tree_depths.png", plots.tree_depths.unwrap().png(800, 600, 1.0)?)?;
    end_block(&[]);

    let friedman = read_csv(&data.join("friedman_chains.csv"));
    let (x_fr, y_fr) = (friedman.without(&["y"]).table()?, friedman.numbers("y"));
    let bart_machine_fr = options.clone().num_chains(4).dispersed_starts(true).seed(1).bart_machine(&x_fr, &y_fr)?;
    let c = bart_machine_fr.convergence()?;
    println!("sigsq  R-hat {:.3}  ESS bulk {:.0}  ESS tail {:.0}", c.rhat, c.ess_bulk, c.ess_tail);
    end_block(&[1313]);

    let diagnostics_fr = bart_machine_fr.bart_machine_convergence_diagnostics(Some(&x_fr), &bartmachine::ConvergenceOptions::new())?;
    print!("{diagnostics_fr}");
    end_block(&[1313]);

    std::fs::write("sigsqs_friedman.png", bart_machine_fr.plot_convergence_diagnostics(&["sigsqs"])?.sigsqs.unwrap().png(800, 600, 1.0)?)?;
    end_block(&[]);

    let bart_machine_thin = options.clone().num_chains(4).dispersed_starts(true).thin(20).seed(1).bart_machine(&x_fr, &y_fr)?;
    let c = bart_machine_thin.convergence()?;
    println!("sigsq  rhat {:.2}  ess_bulk {:.2}  ess_tail {:.2}", c.rhat, c.ess_bulk, c.ess_tail);
    end_block(&[1427]);

    let diagnostics_thin = bart_machine_thin.bart_machine_convergence_diagnostics(Some(&x_fr), &bartmachine::ConvergenceOptions::new())?;
    let thin_values = |name: &str| diagnostics_thin.results().get(name).map(|a| a.values.clone()).ok_or("no such diagnostic");
    let (rhat, ess_bulk, ess_tail) = (thin_values("rhat")?, thin_values("ess_bulk")?, thin_values("ess_tail")?);
    println!("  rhat ess_bulk ess_tail");
    for i in 0..2 {
        println!("{} {:.2} {:.2} {:.2}", i + 1, rhat[i], ess_bulk[i], ess_tail[i]);
    }
    end_block(&[1427]);

    // as R's format() prints a column: rounded to `digits` decimals or, with `significant`, to so many significant digits, and every value with the
    // decimals that the value needing most of them needs
    fn column(values: &[f64], digits: usize, significant: bool) -> Vec<String> {
        let rounded: Vec<f64> = values
            .iter()
            .map(|&v| if significant { format!("{v:.*e}", digits - 1).parse().unwrap() } else { round(v, digits) })
            .collect();
        let decimals = rounded.iter().map(|v| format!("{v}").split('.').nth(1).map_or(0, str::len)).max().unwrap_or(0);
        values.iter().zip(&rounded).map(|(v, r)| if significant { format!("{v:.decimals$}") } else { format!("{r:.decimals$}") }).collect()
    }
    // a matrix of intervals as R prints it, a column at a time
    fn ends(intervals: &[Interval], digits: usize) -> String {
        let lower = column(&intervals.iter().map(|i| i.lower).collect::<Vec<_>>(), digits, false);
        let upper = column(&intervals.iter().map(|i| i.upper).collect::<Vec<_>>(), digits, false);
        lower.iter().zip(&upper).map(|(l, u)| format!("{l} {u}")).collect::<Vec<_>>().join("\n")
    }
    end_block(&[]);

    let row_100 = automobile.rows(&complete[99..100]).without(&["log_price"]).table()?;
    println!("{}", ends(&bart_machine_cv.model.calc_credible_intervals(&row_100, 0.95)?, 2));
    end_block(&[1622]);

    println!("{}", ends(&bart_machine_cv.model.calc_prediction_intervals(&row_100, 0.95, None)?, 2));
    end_block(&[1630]);

    let test = read_csv(&data.join("friedman_intervals_test.csv"));
    let (x_test, f_test, y_test) = (test.without(&["y", "f"]).table()?, test.numbers("f"), test.numbers("y"));
    let ci = bart_machine_fr.calc_credible_intervals(&x_test, 0.95)?;
    let covered = |intervals: &[Interval], v: &[f64]| intervals.iter().zip(v).filter(|(i, &v)| i.lower <= v && v <= i.upper).count() as f64 / 10000.0;
    println!("{}", covered(&ci, &f_test));
    end_block(&[1668]);

    let pred = bart_machine_fr.calc_prediction_intervals(&x_test, 0.95, None)?;
    println!("{}", covered(&pred, &y_test));
    end_block(&[1675]);

    let y_hat_test = bart_machine_fr.predict(&x_test)?;
    let credible = plot::plot_y_vs_yhat(&f_test[..500], &y_hat_test[..500], Some((&ci[..500], plot::Intervals::Credible)), 0.95, false)?;
    std::fs::write("y_vs_yhat_credible.png", credible.png(800, 600, 1.0)?)?;
    let prediction = plot::plot_y_vs_yhat(&y_test[..500], &y_hat_test[..500], Some((&pred[..500], plot::Intervals::Prediction)), 0.95, false)?;
    std::fs::write("y_vs_yhat_prediction.png", prediction.png(800, 600, 1.0)?)?;
    end_block(&[]);

    let checking = bartmachine::CalibrationOptions::new().seed(1);
    println!("{}", bart_machine_cv.model.check_calibration(&x, &checking)?);
    end_block(&[1771]);

    let count_data = read_csv(&data.join("counts.csv"));
    let (x_count, y_count) = (count_data.without(&["y"]).table()?, count_data.numbers("y"));
    let count_options = options.clone().seed(1).num_threads(4);
    let poisson = count_options.bart_machine_count(&x_count, &y_count, &bartmachine::WrapperOptions::new())?;
    let overdispersed = bartmachine::WrapperOptions::new().family(bartmachine::CountFamily::NegativeBinomial);
    let negative_binomial = count_options.bart_machine_count(&x_count, &y_count, &overdispersed)?;
    let calibration = poisson.check_calibration(&x_count, &checking)?;
    println!("{calibration}");
    std::fs::write("calibration_poisson.png", calibration.figure.as_ref().unwrap().png(800, 600, 1.0)?)?;
    let calibration = negative_binomial.check_calibration(&x_count, &checking)?;
    std::fs::write("calibration_negative_binomial.png", calibration.figure.as_ref().unwrap().png(800, 600, 1.0)?)?;
    end_block(&[1792]);

    println!("{}", poisson.check_posterior_predictive(&x_count, &bartmachine::PosteriorPredictiveOptions::new().seed(1))?);
    end_block(&[1850]);

    let comparing = bartmachine::LogPredictiveDensityOptions::new().seed(1);
    let densities = [poisson.log_predictive_density(&x_count, &comparing)?.table, negative_binomial.log_predictive_density(&x_count, &comparing)?.table];
    let log_density = test_column(&densities.each_ref().map(|d| d.log_density[0]));
    let se = test_column(&densities.each_ref().map(|d| d.se[0]));
    let mean = test_column(&densities.each_ref().map(|d| d.mean[0]));
    println!("{:>17} {:>11} {:>8} {:>9} {:>3}", "", "log_density", "se", "mean", "n");
    for (i, name) in ["poisson", "negative_binomial"].iter().enumerate() {
        println!("{name:>17} {:>11} {:>8} {:>9} {:>3}", log_density[i], se[i], mean[i], densities[i].n[0]);
    }
    end_block(&[1870]);

    let region_data = read_csv(&data.join("error_regions.csv"));
    let x_region = region_data.without(&["x2", "x3", "y"]).table()?; // x1 alone
    let without_x2_x3 = options.clone().seed(1).num_threads(4).bart_machine(&x_region, &region_data.numbers("y"))?;
    let search_in = region_data.without(&["y"]).table()?;
    let searching = bartmachine::SystematicErrorRegionsOptions::new().search_in(&search_in).seed(1);
    let regions = without_x2_x3.check_systematic_error_regions(&x_region, &searching)?.table;
    let (mean_error, p_value) = (test_column(&regions.mean_error), test_column(&regions.p_value));
    println!("{:>27} {:>3} {:>10} {:>7}", "region", "n", "mean_error", "p_value");
    for (i, region) in regions.region.iter().enumerate() {
        println!("{region:>27} {:>3} {:>10} {:>7}", regions.n[i], mean_error[i], p_value[i]);
    }
    end_block(&[1892]);

    let mut new_cars = automobile.rows(&complete[..3]).without(&["log_price"]);
    for (name, values) in [("horsepower", [100.0, 200.0, 600.0]), ("width", [66.0, 66.0, 90.0])] {
        let j = new_cars.names.iter().position(|n| n == name).unwrap();
        new_cars.columns[j] = Column::Numbers(values.to_vec());
    }
    println!("{}", bart_machine_cv.model.check_extrapolation(&x, &new_cars.table()?, &bartmachine::ExtrapolationOptions::new())?);
    end_block(&[1923]);

    let replicate_options = cv_options.clone().num_chains(4).num_trees(20);
    let inclusion = replicate_options.investigate_var_importance(&x, &y, 20, 20, CountType::Splits)?;
    std::fs::write("var_importance.png", plot::investigate_var_importance(&inclusion, inclusion.features.len())?.png(1200, 600, 1.0)?)?;
    end_block(&[]);

    let by_trees = replicate_options.investigate_var_importance(&x, &y, 5, 20, CountType::Trees)?;
    let mean = by_trees.mean();
    let mut top: Vec<usize> = (0..mean.len()).collect();
    top.sort_by(|&a, &b| mean[b].total_cmp(&mean[a]));
    let names: Vec<&str> = top[..5].iter().map(|&j| by_trees.features[j].as_str()).collect();
    let shares: Vec<String> = top[..5].iter().map(|&j| round(mean[j], 3).to_string()).collect();
    println!("{}\n{}", names.join(" "), shares.join(" "));
    end_block(&[1985]);

    let test_options = cv_options.clone().num_chains(4);
    let cov_test = |columns: &[&str]| test_options.cov_importance_test(&x, &y, columns, 100, None);
    let width = cov_test(&["width"])?;
    let body_style = cov_test(&["body_style"])?;
    let top_10 =
        cov_test(&["width", "curb_weight", "city_mpg", "length", "horsepower", "body_style", "engine_size", "highway_mpg", "peak_rpm", "wheel_base"])?;
    let omnibus = cov_test(&[])?;
    for test in [&width, &body_style, &top_10, &omnibus] {
        println!("p_val =  {}", r7(test.p_value));
    }
    end_block(&[2095]);

    let n = x.num_rows();
    let titled = [
        (&width, "width", "bartMachine test for importance of covariate(s): width"),
        (&body_style, "body_style", "bartMachine test for importance of covariate(s): body_style"),
        (&top_10, "top_10", "bartMachine test for importance of 10 covariates"),
        (&omnibus, "omnibus", "bartMachine omnibus test for covariate importance"),
    ];
    for (test, name, title) in titled {
        std::fs::write(format!("cov_test_{name}.png"), plot::cov_importance_test(test, false, n, title)?.png(800, 600, 1.0)?)?;
    }
    end_block(&[]);

    let linearity = options.clone().seed(1).num_chains(4).linearity_test(&x, &y, 100, None)?;
    println!("p_val =  {}", r7(linearity.p_value));
    end_block(&[2171]);

    fn quantile(values: &[f64], p: f64) -> f64 {
        let mut v: Vec<f64> = values.iter().copied().filter(|v| !v.is_nan()).collect();
        v.sort_by(f64::total_cmp);
        let h = (v.len() - 1) as f64 * p;
        let below = h.floor() as usize;
        v[below] + (h - h.floor()) * (v[(below + 1).min(v.len() - 1)] - v[below])
    }
    fn pd_plot(model: &Model, x: &Table, values_of: &[f64], feature: &str) -> bartmachine::Result<Vec<u8>> {
        let levels = [0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95];
        let values: Vec<f64> = levels.iter().map(|&p| quantile(values_of, p)).collect();
        model.pd_plot(x, feature, &values, 0.95, true)?.figure.unwrap().png(800, 600, 1.0)
    }
    end_block(&[]);

    let complete_x = automobile.rows(&complete);
    std::fs::write("pd_horsepower.png", pd_plot(&bart_machine_cv.model, &x, &complete_x.numbers("horsepower"), "horsepower")?)?;
    std::fs::write("pd_stroke.png", pd_plot(&bart_machine_cv.model, &x, &complete_x.numbers("stroke"), "stroke")?)?;
    end_block(&[]);

    let drawing = options.clone().num_trees(3).num_samples(4).num_chains(1).seed(10).print_tree_illustrations(true);
    drawing.bart_machine(&x, &y)?;
    let pictures: Vec<String> = (1..=4).map(|g| format!("BART_sample_{g:05}.png")).collect();
    println!("{} {:?}", pictures.join(" "), pictures.iter().all(|name| Path::new(name).exists()));
    std::fs::rename(&pictures[0], "tree_illustrations.png")?;
    for name in &pictures[1..] {
        std::fs::remove_file(name)?;
    }
    end_block(&[]);

    let x_all = automobile.without(&["log_price"]).table()?;
    let y_all = automobile.numbers("log_price");
    let bart_machine_missing = options.clone().use_missing_data(true).missing_indicators(true).seed(1).num_threads(4).bart_machine(&x_all, &y_all)?;
    println!("{}", bart_machine_missing.summary()?);
    end_block(&[2351]);

    let before = bart_machine.feature_names();
    let new: Vec<String> = bart_machine_missing.feature_names().into_iter().filter(|f| !before.contains(f)).collect();
    println!("{}", new.join(" "));
    end_block(&[]);

    let bart_machine = options.clone().use_missing_data(true).seed(1).num_chains(4).bart_machine(&x_all, &y_all)?;
    let mut x_star = automobile.rows(&[19]).without(&["log_price"]);
    println!("{}", ends(&bart_machine.calc_credible_intervals(&x_star.table()?, 0.95)?, 2));
    end_block(&[2416]);

    for (name, column) in x_star.names.iter().zip(x_star.columns.iter_mut()) {
        if name == "curb_weight" || name == "symboling" {
            *column = Column::Numbers(vec![f64::NAN]);
        }
    }
    println!("{}", ends(&bart_machine.calc_credible_intervals(&x_star.table()?, 0.95)?, 2));
    end_block(&[2424]);

    let selection = Selection { num_replicates: 10, num_permutations: 100, num_trees: 20, alpha: 0.05 };
    let vs = options.clone().use_missing_data(true).seed(1).num_chains(1).var_selection_by_permute(&x_all, &y_all, selection)?;
    let by_inclusion = |rule: &[bool]| {
        let mut chosen: Vec<usize> = (0..rule.len()).filter(|&j| rule[j]).collect();
        chosen.sort_by(|&a, &b| vs.inclusion[b].total_cmp(&vs.inclusion[a]));
        chosen.iter().map(|&j| vs.features[j].clone()).collect::<Vec<_>>().join(" ")
    };
    println!("local: {}", by_inclusion(&vs.local));
    println!("global max: {}", by_inclusion(&vs.global_max));
    println!("global SE: {}", by_inclusion(&vs.global_se));
    std::fs::write("var_selection.png", plot::var_selection_by_permute(&vs, vs.features.len())?.png(1200, 900, 1.0)?)?;
    end_block(&[]);

    // the RMSE of predictions for a response, as R's bart_predict_for_test_data() computes it
    fn rmse(prediction: &[f64], y: &[f64]) -> f64 {
        bartmachine::regression_errors(y, prediction).map_or(f64::NAN, |e| e.rmse)
    }
    end_block(&[]);

    let prior: Vec<f64> = (0..100).map(|j| if j < 5 { 10.0 } else { 1.0 }).collect();
    let train = read_csv(&data.join("friedman_informed_train.csv"));
    let test = read_csv(&data.join("friedman_informed_test.csv"));
    let (x, y) = (train.without(&["y"]).table()?, train.numbers("y"));
    let (x_test, y_test) = (test.without(&["y"]).table()?, test.numbers("y"));
    let bart_machine = options.clone().sparse(false).seed(1).num_chains(4).bart_machine(&x, &y)?;
    let bart_machine_informed = options.clone().cov_prior_vec(prior).sparse(false).seed(1).num_chains(4).bart_machine(&x, &y)?;
    println!("{}", r7(rmse(&bart_machine.predict(&x_test)?, &y_test)));
    println!("{}", r7(rmse(&bart_machine_informed.predict(&x_test)?, &y_test)));
    end_block(&[2610, 2619]);

    let bart_machine_sparse = options.clone().sparse(true).seed(1).num_chains(4).bart_machine(&x, &y)?;
    println!("{}", r7(rmse(&bart_machine_sparse.predict(&x_test)?, &y_test)));
    end_block(&[2637]);

    let train = read_csv(&data.join("friedman_interactions_train.csv"));
    let (x, y) = (train.without(&["y"]).table()?, train.numbers("y"));
    let bart_machine = options.clone().seed(1).num_chains(4).bart_machine(&x, &y)?;
    let interactions = options.clone().seed(1).num_chains(4).num_trees(20).interaction_investigator(&x, &y, 25, 20)?;
    std::fs::write("interactions.png", plot::interaction_investigator(&interactions, 10)?.png(1200, 600, 1.0)?)?;
    end_block(&[]);

    let test = read_csv(&data.join("friedman_interactions_test.csv"));
    let (x_test, y_test) = (test.without(&["y"]).table()?, test.numbers("y"));
    let groups = [&["X1", "X2"][..], &["X3"], &["X4"], &["X5"]];
    let bart_machine_constrained = options.clone().interaction_constraints(groups).seed(1).num_chains(4).bart_machine(&x, &y)?;
    println!("{}", r7(rmse(&bart_machine.predict(&x_test)?, &y_test)));
    println!("{}", r7(rmse(&bart_machine_constrained.predict(&x_test)?, &y_test)));
    end_block(&[2759, 2770]);

    let heavy_train = read_csv(&data.join("heavy_tailed_train.csv"));
    let heavy_test = read_csv(&data.join("heavy_tailed_test.csv"));
    let (x_heavy, y_heavy) = (heavy_train.without(&["y"]).table()?, heavy_train.numbers("y"));
    let (x_heavy_test, y_heavy_test) = (heavy_test.without(&["y"]).table()?, heavy_test.numbers("y"));
    let bart_machine_default = options.clone().seed(2).num_chains(4).bart_machine(&x_heavy, &y_heavy)?;
    let bart_machine_grid = options.clone().num_cuts(100).seed(2).num_chains(4).bart_machine(&x_heavy, &y_heavy)?;
    println!("{}", r7(rmse(&bart_machine_default.predict(&x_heavy_test)?, &y_heavy_test)));
    println!("{}", r7(rmse(&bart_machine_grid.predict(&x_heavy_test)?, &y_heavy_test)));
    end_block(&[2796, 2812]);

    let replicates = options.clone().seed(1).num_chains(4).replicates(&x, &y, 9)?;
    let arr: Vec<&Model> = std::iter::once(&bart_machine).chain(&replicates).collect();
    let y_hat_arr = bartmachine::predict_bart_machine_arr(&arr, &x_test)?;
    println!("{}", r7(rmse(&y_hat_arr, &y_test)));
    end_block(&[3164]);

    let bart_machine = options.clone().seed(1).num_chains(4).bart_machine(&x, &y)?;
    let demo = std::env::temp_dir().join("bart_demo.bart");
    bart_machine.bart_machine_save(&demo)?;
    let first_four = train.rows(&[0, 1, 2, 3]).without(&["y"]).table()?;
    println!("{}", r7(std::fs::metadata(&demo)?.len() as f64 / 1e6));
    println!("{}", Model::try_from(bart_machine_load(&demo)?)?.predict(&first_four)? == bart_machine.predict(&first_four)?);
    end_block(&[3279]);

    let bart_machine = Model::try_from(bart_machine_load(&demo)?)?;
    let first_four = train.rows(&[0, 1, 2, 3]).without(&["y"]).table()?;
    println!("{}", r_vector(&bart_machine.predict(&first_four)?));
    end_block(&[3202]);

    let bm4 = options.clone().num_chains(4).seed(1).num_threads(4).bart_machine(&x, &y)?;
    let bm1 = options.clone().num_chains(4).seed(1).num_threads(1).bart_machine(&x, &y)?;
    println!("{}", bm4.predict(&x)? == bm1.predict(&x)?);
    end_block(&[]);

    fn pima_te(data: &Path) -> Frame {
        let file = data.join("downloaded/Pima.te.csv");
        let url = "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv";
        if !file.exists() {
            std::fs::create_dir_all(file.parent().unwrap()).unwrap();
            let fetched = std::process::Command::new("curl").args(["-sSfL", "-o"]).arg(&file).arg(url).status().unwrap();
            assert!(fetched.success(), "could not download {url}");
        }
        let expected = "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032";
        let output = std::process::Command::new("sha256sum").arg(&file).output().unwrap();
        let found = String::from_utf8(output.stdout).unwrap().split_whitespace().next().unwrap_or("").to_string();
        assert!(found == expected, "{} (from {url}) has the SHA-256 {found}, not {expected}: these are not the data of R's vignette", file.display());
        read_csv(&file).without(&["rownames"])
    }
    end_block(&[]);

    let pima = pima_te(&data);
    let x = pima.without(&["type"]).table()?;
    let labels = pima.labels("type");
    println!("{} rows, {} with diabetes", labels.len(), labels.iter().filter(|l| *l == "Yes").count());
    end_block(&[]);

    let y = Response::target_class(&labels, "No")?;
    let is_no: Vec<f64> = labels.iter().map(|l| f64::from(l == "No")).collect();
    // the Brier score as R computes it: 1 for the first class, "No", whose probability the model predicts
    let brier = |p: &[f64]| bartmachine::classification_errors(&is_no, p, 0.5).map_or(f64::NAN, |e| e.brier);
    let mut grid = Vec::new();
    for k in [2.0] {
        for num_trees in [50, 200] {
            grid.push(GridPoint { k: Some(k), num_trees: Some(num_trees), ..GridPoint::default() });
        }
    }
    let cv = options.clone().seed(1).num_chains(4).k_fold_cv(&x, y.clone(), &Grid::from_points(grid.clone()), &Folds::KFolds(5))?;
    let oos_error: Vec<f64> = (0..grid.len()).map(|g| brier(cv.column(g))).collect();
    let best = grid[(0..grid.len()).fold(0, |b, g| if oos_error[g] < oos_error[b] { g } else { b })];
    let (k, m) = (best.k.unwrap(), best.num_trees.unwrap());
    let model = options.clone().k(k).num_trees(m).seed(1).num_threads(4).bart_machine(&x, y.clone())?;
    println!("bartMachine CV win: k: {k} m: {m}");
    end_block(&[3415]);

    println!("{}", model.summary()?);
    end_block(&[3426]);

    let mut order: Vec<usize> = (0..grid.len()).collect();
    order.sort_by(|&a, &b| oos_error[a].total_cmp(&oos_error[b]));
    for g in order {
        println!("{} {} {:.4}", grid[g].k.unwrap(), grid[g].num_trees.unwrap(), oos_error[g]);
    }
    end_block(&[3453]);

    let default_model = options.clone().seed(1).num_threads(4).bart_machine(&x, y.clone())?;
    println!("{}", default_model.summary_with(default_model.classes(), 0.7)?);
    end_block(&[3493]);

    // the counts of the engine (as R's k_fold_cv), "No" being the first class, whose probability the model predicts
    fn confusion_matrix(p: &[f64], labels: &[String], rule: f64) -> String {
        let is_no: Vec<f64> = labels.iter().map(|l| f64::from(l == "No")).collect();
        let c = bartmachine::classification_errors(&is_no, p, rule).unwrap().counts;
        let m = c.map(|row| row.map(f64::from));
        format!(
            "           predicted No predicted Yes model errors\n\
             actual No  {:13.3}  {:13.3}  {:13.3}\n\
             actual Yes {:13.3}  {:13.3}  {:13.3}\n\
             use errors {:13.3}  {:13.3}  {:13.3}",
            m[0][0], m[0][1], m[0][1] / (m[0][0] + m[0][1]),
            m[1][0], m[1][1], m[1][0] / (m[1][0] + m[1][1]),
            m[1][0] / (m[0][0] + m[1][0]), m[0][1] / (m[0][1] + m[1][1]), (m[0][1] + m[1][0]) / (m[0][0] + m[0][1] + m[1][0] + m[1][1]),
        )
    }
    end_block(&[]);

    let oos = options.clone().seed(1).num_chains(4).k_fold_cv(&x, y.clone(), &Grid::new(), &Folds::KFolds(10))?;
    let oos = oos.column(0);
    let errors = bartmachine::classification_errors(&is_no, oos, 0.5)?; // as R's k_fold_cv computes them
    println!("{}\n", confusion_matrix(oos, &labels, 0.5));
    println!("brier_score {}\nlog_loss {}", r7(errors.brier), r7(errors.log_loss));
    end_block(&[3523, 3533]);

    let first_two = pima.rows(&[0, 1]).without(&["type"]).table()?;
    let p: Vec<String> = model.predict(&first_two)?.iter().map(|p| format!("{p:.3}")).collect();
    println!("{}", p.join(" "));
    end_block(&[3554]);

    println!("{:?}", model.predict_class(&first_two, 0.5)?);
    end_block(&[]);

    let age = options.clone().k(k).num_trees(m).seed(1).num_chains(4).cov_importance_test(&x, y.clone(), &["age"], 100, None)?;
    println!("p_val =  {}", r7(age.p_value));
    let figure = plot::cov_importance_test(&age, true, labels.len(), "bartMachine test for importance of covariate(s): age")?;
    std::fs::write("cov_test_age.png", figure.png(800, 600, 1.0)?)?;
    end_block(&[3583]);

    std::fs::write("pd_glu.png", pd_plot(&model, &x, &pima.numbers("glu"), "glu")?)?;
    end_block(&[]);

    println!("{}", ends(&model.calc_credible_intervals(&first_two, 0.95)?, 3));
    end_block(&[3631]);

    let calibration = model.check_calibration(&x, &checking)?;
    println!("{calibration}");
    std::fs::write("calibration_pima.png", calibration.figure.as_ref().unwrap().png(800, 600, 1.0)?)?;
    end_block(&[3650]);

    fn table_text(row_names: &[String], columns: &[(&str, Vec<String>)]) -> String {
        let mut text = format!("{:>9}", "");
        for (name, _) in columns {
            text += &format!(" {name:>9}");
        }
        for (i, row) in row_names.iter().enumerate() {
            text += &format!("\n{row:>9}");
            for (_, values) in columns {
                text += &format!(" {:>9}", values[i]);
            }
        }
        text
    }
    end_block(&[]);

    let causal_data = read_csv(&data.join("causal.csv"));
    let x = causal_data.without(&["z", "y"]).table()?;
    let wrapper = bartmachine::WrapperOptions::new();
    let causal = options.clone().seed(1).num_chains(4).bart_machine_causal(&x, &causal_data.numbers("z"), &causal_data.numbers("y"), &wrapper)?;
    let summary = causal.summary_values()?;
    let estimates = summary["estimates"].to_matrix();
    let n = summary["num_units"].values[0];
    let treated = summary["num_treated"].values[0];
    println!("n = {n} ({treated} treated), propensity score as covariate: estimated");
    println!("overlap rule \"sd\" flags {} units", summary["num_flagged"].values[0]);
    let names = ["ATE", "ATT", "ATC"].map(String::from);
    let counts = vec![format!("{n}"), format!("{treated}"), format!("{}", n - treated)];
    println!(
        "{}",
        table_text(&names, &[
            ("estimate", column(estimates.column(0), 4, true)),
            ("sd", column(estimates.column(1), 4, true)),
            ("lower_95", column(estimates.column(2), 4, true)),
            ("upper_95", column(estimates.column(3), 4, true)),
            ("n", counts.clone()),
        ])
    );
    end_block(&[3881]);

    println!(
        "{}",
        table_text(&names, &[
            ("estimate", column(estimates.column(0), 7, true)),
            ("std.error", column(estimates.column(1), 7, true)),
            ("conf.low", column(estimates.column(2), 7, true)),
            ("conf.high", column(estimates.column(3), 7, true)),
            ("n", counts),
        ])
    );
    end_block(&[3914]);

    let assumptions = causal.check_causal_assumptions(&x, &bartmachine::CausalAssumptionsOptions::new().seed(1))?;
    let balance = &assumptions.balance;
    let (difference, weighted) = (test_column(&balance.difference), test_column(&balance.weighted_difference));
    println!("{:>9} {:>12} {:>19}", "covariate", "difference", "weighted_difference");
    for (i, covariate) in balance.covariate.iter().enumerate() {
        println!("{covariate:>9} {:>12} {:>19}", difference[i], weighted[i]);
    }
    let ate = &assumptions.sensitivity; // its first row
    println!("\nestimate    lower strength_estimate strength_interval");
    println!("{} {} {:>17} {:>17}\n", r7(ate.estimate[0]), r7(ate.lower[0]), r7(ate.strength_estimate[0]), r7(ate.strength_interval[0]));
    let benchmarks = &assumptions.benchmarks;
    let (difference, effect, bias) = (test_column(&benchmarks.difference), test_column(&benchmarks.effect), test_column(&benchmarks.bias));
    println!("{:>9} {:>11} {:>9} {:>11}", "covariate", "difference", "effect", "bias");
    for (i, covariate) in benchmarks.covariate.iter().enumerate() {
        println!("{covariate:>9} {:>11} {:>9} {:>11}", difference[i], effect[i], bias[i]);
    }
    std::fs::write("causal_sensitivity.png", assumptions.figures.as_ref().unwrap().sensitivity.png(800, 600, 1.0)?)?;
    end_block(&[3955, 3964, 3972]);

    fn lung(data: &Path) -> Frame {
        let file = data.join("downloaded/lung.csv");
        let url = "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv";
        if !file.exists() {
            std::fs::create_dir_all(file.parent().unwrap()).unwrap();
            let fetched = std::process::Command::new("curl").args(["-sSfL", "-o"]).arg(&file).arg(url).status().unwrap();
            assert!(fetched.success(), "could not download {url}");
        }
        let expected = "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6";
        let output = std::process::Command::new("sha256sum").arg(&file).output().unwrap();
        let found = String::from_utf8(output.stdout).unwrap().split_whitespace().next().unwrap_or("").to_string();
        assert!(found == expected, "{} (from {url}) has the SHA-256 {found}, not {expected}: these are not the data of R's vignette", file.display());
        let all = read_csv(&file).without(&["rownames"]);
        let used = all.without(&["inst", "ph.karno", "pat.karno", "meal.cal", "wt.loss"]);
        let complete: Vec<usize> = (0..used.num_rows()).filter(|&i| !used.is_missing(i)).collect();
        used.rows(&complete)
    }
    end_block(&[]);

    let lung_data = lung(&data);
    let x = lung_data.without(&["time", "status"]).table()?;
    let event: Vec<i32> = lung_data.numbers("status").iter().map(|&s| i32::from(s == 2.0)).collect();
    let surv = options.clone().seed(1).num_threads(4).bart_machine_survival(&x, &lung_data.numbers("time"), &event, &wrapper.clone().num_time_points(20))?;
    let new = Table::new().numbers("age", vec![62.0, 62.0])?.numbers("sex", vec![1.0, 2.0])?.numbers("ph.ecog", vec![1.0, 1.0])?;
    let curves = surv.predict_survival(&new, Some(365.0), 0.95)?;
    let times = &curves["times"].values;
    let k = times.len();
    let survival = &curves["survival_mean"].values; // a column per new row
    println!("{}", times[..6].iter().map(|t| format!("{t}")).collect::<Vec<_>>().join(" "));
    for i in 0..2 {
        println!("[{},] {}", i + 1, column(&survival[i * k..i * k + 6], 3, false).join(" "));
    }
    end_block(&[4081]);

    let median = |name: &str| curves[name].values.iter().map(|v| format!("{v}")).collect::<Vec<_>>();
    println!(
        "{}",
        table_text(&["1".into(), "2".into()], &[
            ("estimate", median("median_estimate")),
            ("lower", median("median_lower")),
            ("upper", median("median_upper"))
        ])
    );
    end_block(&[4096]);

    println!(
        "{}",
        table_text(&["1".into(), "2".into()], &[
            ("estimate", column(&curves["rmst_mean"].values, 1, false)),
            ("sd", column(&curves["rmst_sd"].values, 1, false)),
            ("lower", column(&curves["rmst_lower"].values, 1, false)),
            ("upper", column(&curves["rmst_upper"].values, 1, false))
        ])
    );
    end_block(&[4104]);

    let with_sex = |sex: f64| -> bartmachine::Result<Table<'static>> {
        let n = lung_data.num_rows();
        Table::new().numbers("age", lung_data.numbers("age"))?.numbers("sex", vec![sex; n])?.numbers("ph.ecog", lung_data.numbers("ph.ecog"))
    };
    let hr = surv.bart_machine_hazard_ratio(&with_sex(2.0)?, &with_sex(1.0)?, 1, 0.95)?;
    let last = |name: &str| r7(*hr[name].values.last().unwrap());
    println!("{} average {} {} {} {}", k + 1, last("mean"), last("median"), last("lower"), last("upper"));
    end_block(&[4123]);

    println!("{}", surv.check_survival_predictions(&x, &bartmachine::SurvivalPredictionsOptions::new().seed(1))?);
    end_block(&[4136]);

    let risks_data = read_csv(&data.join("competing_risks.csv"));
    let x = risks_data.without(&["time", "cause"]).table()?;
    let cause: Vec<i32> = risks_data.numbers("cause").iter().map(|&c| c as i32).collect();
    let risks = options.clone().seed(1).num_chains(4).bart_machine_competing_risks(&x, &risks_data.numbers("time"), &cause, &wrapper.clone().num_time_points(15))?;
    let new = Table::new().numbers("x1", vec![0.9, 0.1])?.numbers("x2", vec![0.1, 0.9])?;
    let pred = risks.predict_survival(&new, None, 0.95)?;
    let (times, k) = (&pred["times"].values, pred["times"].values.len());
    let incidence = &pred["incidence_mean"].values; // a column per new row, cause after cause
    for c in 0..2 {
        println!(", , event_{}\n", c + 1);
        println!("{}", column(&[times[4], times[9], times[14]], 7, true).join(" "));
        for i in 0..2 {
            let at = |t: usize| incidence[t + k * (c * 2 + i)];
            println!("[{},] {}", i + 1, column(&[at(4), at(9), at(14)], 3, false).join(" "));
        }
        println!("");
    }
    end_block(&[4175]);

    let subjects = read_csv(&data.join("recurrent.csv"));
    let events = read_csv(&data.join("recurrent_events.csv"));
    let n = subjects.num_rows();
    let mut event_times = vec![Vec::new(); n];
    for (s, t) in events.numbers("subject").iter().zip(events.numbers("time")) {
        event_times[*s as usize - 1].push(t);
    }
    let x = subjects.without(&["end_time"]).table()?;
    let end_time = subjects.numbers("end_time");
    let recurrent = options.clone().seed(1).num_chains(4).bart_machine_recurrent(&x, &event_times, &end_time, &wrapper)?;
    let expected = recurrent.predict_recurrent(&x, &event_times, &end_time, 0.95)?;
    let first = |name: &str| column(&expected[name].values[..3], 3, false);
    let observed: Vec<String> = event_times[..3].iter().map(|h| h.len().to_string()).collect();
    println!(
        "{}",
        table_text(&["1".into(), "2".into(), "3".into()], &[
            ("x", column(&subjects.numbers("x")[..3], 3, false)),
            ("end_time", end_time[..3].iter().map(|t| t.to_string()).collect()),
            ("observed", observed),
            ("estimate", first("expected_mean")),
            ("sd", first("expected_sd")),
            ("lower", first("expected_lower")),
            ("upper", first("expected_upper"))
        ])
    );
    end_block(&[4212]);

    let hurdle_data = read_csv(&data.join("hurdle.csv"));
    let x = hurdle_data.without(&["y"]).table()?;
    let hurdle = options.clone().seed(1).num_chains(4).bart_machine_hurdle(&x, &hurdle_data.numbers("y"), &wrapper)?;
    let p = hurdle.predict_hurdle(&Table::new().numbers("x1", vec![0.1, 0.9])?.numbers("x2", vec![0.5, 0.5])?, 0.95, None, false)?;
    let names = ["mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"];
    let headers = ["y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"];
    let columns: Vec<(&str, Vec<String>)> = headers.iter().zip(names).map(|(h, n)| (*h, column(&p[n].values, 3, false))).collect();
    println!("{}", table_text(&["1".into(), "2".into()], &columns));
    end_block(&[4246]);

    let options_data = read_csv(&data.join("wrapper_options.csv"));
    let x = options_data.without(&["z", "y"]).table()?;
    let constrained = options
        .clone()
        .use_missing_data(true)
        .interaction_constraints([&["x1", "x2", "propensity_score"][..], &["treatment"]])
        .seed(1)
        .num_chains(4)
        .bart_machine_causal(&x, &options_data.numbers("z"), &options_data.numbers("y"), &wrapper)?;
    let summary = constrained.summary_values()?;
    let estimates = summary["estimates"].to_matrix();
    let (n, treated) = (summary["num_units"].values[0], summary["num_treated"].values[0]);
    println!(
        "{}",
        table_text(&names_of_estimands(), &[
            ("estimate", column(estimates.column(0), 7, true)),
            ("sd", column(estimates.column(1), 7, true)),
            ("lower", column(estimates.column(2), 7, true)),
            ("upper", column(estimates.column(3), 7, true)),
            ("n", vec![format!("{n}"), format!("{treated}"), format!("{}", n - treated)])
        ])
    );
    fn names_of_estimands() -> Vec<String> {
        ["1 ATE", "2 ATT", "3 ATC"].map(String::from).to_vec()
    }
    end_block(&[4289]);

    let cate = &constrained.fit_results()?["cate_mean"].values;
    println!("{} {}", r7(cate.iter().copied().fold(f64::INFINITY, f64::min)), r7(cate.iter().copied().fold(f64::NEG_INFINITY, f64::max)));
    end_block(&[4307]);

    let rows = train.rows(&[0, 1, 2, 3]).without(&["y"]);
    let mut csv = rows.names.iter().map(|n| format!("\"{n}\"")).collect::<Vec<_>>().join(",") + "\n";
    for i in 0..4 {
        csv += &(rows.names.iter().map(|n| format!("{:.14e}", rows.numbers(n)[i])).collect::<Vec<_>>().join(",") + "\n");
    }
    let x_new = std::env::temp_dir().join("x_new.csv");
    std::fs::write(&x_new, csv)?;
    println!("{}", r_vector(&bart_machine.predict(&read_csv(&x_new).table()?)?));
    end_block(&[5063]);

    // END OF BLOCKS

    compare(&blocks);
    Ok(())
}
