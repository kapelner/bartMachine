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

macro_rules! print {
    ($($arg:tt)*) => {{
        let text = format!($($arg)*);
        std::io::Write::write_all(&mut std::io::stdout(), text.as_bytes()).unwrap();
        PRINTED.with(|p| p.borrow_mut().push_str(&text));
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
    number_tokens(&mask_build_time(r_output(r_outputs, line)))
}

/// The names in an output of R: its strings (a rule of selection as the crate names it, "local"), or the values of a factor
fn r_words(text: &str) -> Vec<String> {
    let strings: Vec<&str> = text.split('"').skip(1).step_by(2).collect();
    if strings.is_empty() && text.contains("\nLevels:") {
        let values = text.lines().find_map(|l| l.strip_prefix("[1] ")).unwrap_or("");
        return values.split_whitespace().map(String::from).collect();
    }
    strings.iter().map(|s| s.strip_prefix("important_vars_").and_then(|s| s.strip_suffix("_names")).unwrap_or(s).to_string()).collect()
}

/// The names that a block prints; what stands before a colon is a label
fn printed_words(text: &str) -> Vec<String> {
    text.lines()
        .flat_map(|l| l.split_once(':').map_or(l, |(_, after)| after).split(|c: char| !(c.is_alphanumeric() || c == '_')))
        .filter(|w| !w.is_empty())
        .map(String::from)
        .collect()
}

/// What R's vignette printed in the block of code at this line of bartMachine.Rnw
fn r_output(r_outputs: &str, line: usize) -> &str {
    // a line may have a header without code too (the file lists the blocks again): the block is the header followed by code and outputs
    let header = format!("##### line {line} (");
    for (start, _) in r_outputs.match_indices(&header) {
        let block = &r_outputs[start..];
        let next = block[1..].find("\n##### line ").map_or(block.len(), |e| e + 1);
        if let Some(now) = block[..next].find("\n----- now\n") {
            return &block[now + "\n----- now\n".len()..next];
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
        let tokens = number_tokens(&mask_build_time(printed));
        if tokens.is_empty() {
            // names, all of R's and in its order, or R's TRUE
            let output = lines.iter().map(|&l| r_output(&r_outputs, l)).collect::<Vec<_>>().join("\n");
            let words = printed_words(printed);
            if !(printed.trim() == "true" && output.contains("TRUE")) && (words.is_empty() || words != r_words(&output)) {
                problems.push(format!("block {} (R's lines {lines:?}): {words:?} are not R's names {:?}", i + 1, r_words(&output)));
            }
        }
        let mut position = 0;
        for t in tokens {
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
    end_block(&[638]);

    fn k_fold_cv(options: &Options, x: &Table, y: &[f64], k_folds: usize) -> bartmachine::Result<String> {
        let y_hat = options.k_fold_cv(x, y, &Grid::new(), &Folds::KFolds(k_folds))?;
        let e = bartmachine::regression_errors(y, y_hat.column(0))?; // as R's k_fold_cv computes them
        Ok(format!("L1_err {}\nL2_err {}\nrmse {}\nPseudoRsq {}", r7(e.l1), r7(e.l2), r7(e.rmse), r7(e.pseudo_rsq)))
    }
    end_block(&[]);

    println!("{}", k_fold_cv(&options.clone().seed(1).num_chains(1), &x, &y, 10)?);
    end_block(&[694]);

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
    end_block(&[780]);

    let cv_options = options.clone().seed(1).k(k).nu(nu).q(q).num_trees(m);
    println!("{}", k_fold_cv(&cv_options.clone().num_chains(1), &x, &y, 10)?);
    end_block(&[804]);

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
    end_block(&[819]);

    let first_seven = automobile.rows(&complete[..7]).without(&["log_price"]).table()?;
    println!("{}", r_vector(&bart_machine_cv.model.predict(&first_seven)?));
    end_block(&[890]);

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
    end_block(&[921]);

    let variance = bart_machine_cv.model.check_assumption_homoskedasticity(&x, &bartmachine::HomoskedasticityOptions::new().seed(1))?;
    println!("{}", tests_table(&variance));
    std::fs::write("residuals.png", variance.figure.as_ref().unwrap().png(800, 600, 1.0)?)?;
    end_block(&[981]);

    let by_body_style = bartmachine::IndependenceOptions::new().groups(automobile.rows(&complete).labels("body_style")).seed(1);
    println!("{}", tests_table(&bart_machine_cv.model.check_assumption_independence(&by_body_style)?));
    end_block(&[1119]);

    let schools = read_csv(&data.join("independence_groups.csv"));
    let student_options = options.clone().num_chains(1).seed(7);
    let students = student_options.bart_machine(&schools.without(&["school", "score"]).table()?, &schools.numbers("score"))?;
    let by_school = bartmachine::IndependenceOptions::new().groups(schools.labels("school")).seed(7);
    println!("{}", tests_table(&students.check_assumption_independence(&by_school)?));
    end_block(&[1133]);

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
    end_block(&[1155]);

    let readings = read_csv(&data.join("independence_order.csv"));
    let seed_eight = options.clone().num_chains(1).seed(8);
    let day_model = seed_eight.bart_machine(&readings.without(&["ozone"]).table()?, &readings.numbers("ozone"))?;
    let day_numbers: Vec<f64> = (1..=readings.num_rows()).map(|day| day as f64).collect();
    let by_day = bartmachine::IndependenceOptions::new().order(day_numbers).seed(8);
    println!("{}", tests_table(&day_model.check_assumption_independence(&by_day)?));
    end_block(&[1176]);

    let land_plots = read_csv(&data.join("independence_coordinates.csv"));
    let land = seed_eight.bart_machine(&land_plots.without(&["east", "north", "yield"]).table()?, &land_plots.numbers("yield"))?;
    let place = bartmachine::Matrix::from_columns(land_plots.num_rows(), 2, [land_plots.numbers("east"), land_plots.numbers("north")].concat());
    let by_place = bartmachine::IndependenceOptions::new().coordinates(place).seed(8);
    println!("{}", tests_table(&land.check_assumption_independence(&by_place)?));
    end_block(&[1191]);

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
    end_block(&[1321]);

    let diagnostics_fr = bart_machine_fr.bart_machine_convergence_diagnostics(Some(&x_fr), &bartmachine::ConvergenceOptions::new())?;
    print!("{diagnostics_fr}");
    end_block(&[1321]);

    std::fs::write("sigsqs_friedman.png", bart_machine_fr.plot_convergence_diagnostics(&["sigsqs"])?.sigsqs.unwrap().png(800, 600, 1.0)?)?;
    end_block(&[]);

    let bart_machine_thin = options.clone().num_chains(4).dispersed_starts(true).thin(20).seed(1).bart_machine(&x_fr, &y_fr)?;
    let c = bart_machine_thin.convergence()?;
    println!("sigsq  rhat {:.2}  ess_bulk {:.2}  ess_tail {:.2}", c.rhat, c.ess_bulk, c.ess_tail);
    end_block(&[1471]);

    let diagnostics_thin = bart_machine_thin.bart_machine_convergence_diagnostics(Some(&x_fr), &bartmachine::ConvergenceOptions::new())?;
    let thin_values = |name: &str| diagnostics_thin.results().get(name).map(|a| a.values.clone()).ok_or("no such diagnostic");
    let (rhat, ess_bulk, ess_tail) = (thin_values("rhat")?, thin_values("ess_bulk")?, thin_values("ess_tail")?);
    println!("  rhat ess_bulk ess_tail");
    for i in 0..2 {
        println!("{} {:.2} {:.2} {:.2}", i + 1, rhat[i], ess_bulk[i], ess_tail[i]);
    }
    end_block(&[1471]);

    let burn = read_csv(&data.join("burn_in.csv"));
    let x_burn = burn.without(&["smooth", "jumps"]).table()?;
    let burn_in = [250, 1000, 4000];
    let row_folds = Folds::FoldsVec((0..1000).map(|i| i % 5).collect());
    println!("{:6}{:6}{:6}{:6}", "", burn_in[0], burn_in[1], burn_in[2]);
    for name in ["smooth", "jumps"] {
        let y_burn = burn.numbers(name);
        let mut row = format!("{name:6}");
        for b in burn_in {
            let y_hat = options.clone().num_burn_in(b).num_chains(4).seed(1).k_fold_cv(&x_burn, &y_burn, &Grid::new(), &row_folds)?;
            row += &format!("{:6.3}", bartmachine::regression_errors(&y_burn, y_hat.column(0))?.rmse);
        }
        println!("{row}");
    }
    end_block(&[1413]);

    let start = || options.clone().num_samples(4000).thin(100).num_chains(4).seed(1).bart_machine_no_wait(&x, &y);
    let natural = start()?;
    end_block(&[]);

    loop {
        std::thread::sleep(std::time::Duration::from_secs(2)); // ... do something else ...
        let now = natural.bart_machine_progress()?; // now.progress, now.num_samples_completed, now.convergence, ...; format!("{natural}") is R's message
        if now.done {
            break;
        }
    }
    end_block(&[]);

    let natural = natural.bart_machine_wait()?;
    end_block(&[]);

    // as R prints a number in powers of ten, with 7 significant digits
    fn power(v: f64) -> String {
        let text = format!("{v:.6e}");
        let (mantissa, exponent) = text.split_once('e').unwrap();
        let exponent: i32 = exponent.parse().unwrap();
        format!("{mantissa}e{}{:02}", if exponent < 0 { '-' } else { '+' }, exponent.abs())
    }
    end_block(&[]);

    let natural_values = natural.summary_values(0.5)?.values;
    let errors = [natural_values["rhat"].values[0], natural_values["sampling_error"].values[0]];
    println!("rhat {} sampling_error {}", power(errors[0]), power(errors[1]));
    end_block(&[1588]);

    let build = options.clone().num_samples(4000).num_chains(4).seed(1).bart_machine_no_wait(&x, &y)?;
    build.bart_machine_watch(Some(5.0), |now| {
        if let Some(figure) = &now.figure {
            std::fs::write("background_watch.png", figure.png(1000, 570, 1.0).unwrap()).unwrap();
        }
        std::ops::ControlFlow::Continue(())
    })?;
    end_block(&[]);

    let manual = start()?;
    std::thread::sleep(std::time::Duration::from_secs(2));
    manual.bart_machine_stop()?;
    let manual = manual.bart_machine_wait()?;
    assert!((1..4000).contains(&manual.num_samples()));
    end_block(&[]);

    let sigsq = natural.convergence()?;
    println!("draws  rhat  ess_bulk  rmse_train");
    println!(" {}  {:.2}   {:.2}       {:.3}", natural.num_samples(), sigsq.rhat, sigsq.ess_bulk, natural_values["rmse"].values[0]);
    end_block(&[1657]);

    let again = options.clone().num_samples(manual.num_samples()).thin(100).num_chains(manual.num_chains()).seed(1).bart_machine(&x, &y)?;
    println!("{}", again.predict(&x)? == manual.predict(&x)?);
    end_block(&[1681]);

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
    end_block(&[1725]);

    println!("{}", ends(&bart_machine_cv.model.calc_prediction_intervals(&row_100, 0.95, None)?, 2));
    end_block(&[1733]);

    let test = read_csv(&data.join("friedman_intervals_test.csv"));
    let (x_test, f_test, y_test) = (test.without(&["y", "f"]).table()?, test.numbers("f"), test.numbers("y"));
    let ci = bart_machine_fr.calc_credible_intervals(&x_test, 0.95)?;
    let covered = |intervals: &[Interval], v: &[f64]| intervals.iter().zip(v).filter(|(i, &v)| i.lower <= v && v <= i.upper).count() as f64 / 10000.0;
    println!("{}", covered(&ci, &f_test));
    end_block(&[1771]);

    let pred = bart_machine_fr.calc_prediction_intervals(&x_test, 0.95, None)?;
    println!("{}", covered(&pred, &y_test));
    end_block(&[1778]);

    let y_hat_test = bart_machine_fr.predict(&x_test)?;
    let credible = plot::plot_y_vs_yhat(&f_test[..500], &y_hat_test[..500], Some((&ci[..500], plot::Intervals::Credible)), 0.95, false)?;
    std::fs::write("y_vs_yhat_credible.png", credible.png(800, 600, 1.0)?)?;
    let prediction = plot::plot_y_vs_yhat(&y_test[..500], &y_hat_test[..500], Some((&pred[..500], plot::Intervals::Prediction)), 0.95, false)?;
    std::fs::write("y_vs_yhat_prediction.png", prediction.png(800, 600, 1.0)?)?;
    end_block(&[]);

    let checking = bartmachine::CalibrationOptions::new().seed(1);
    println!("{}", bart_machine_cv.model.check_calibration(&x, &checking)?);
    end_block(&[1874]);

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
    end_block(&[1895]);

    println!("{}", poisson.check_posterior_predictive(&x_count, &bartmachine::PosteriorPredictiveOptions::new().seed(1))?);
    end_block(&[1953]);

    let comparing = bartmachine::LogPredictiveDensityOptions::new().seed(1);
    let densities = [poisson.log_predictive_density(&x_count, &comparing)?.table, negative_binomial.log_predictive_density(&x_count, &comparing)?.table];
    let log_density = test_column(&densities.each_ref().map(|d| d.log_density[0]));
    let se = test_column(&densities.each_ref().map(|d| d.se[0]));
    let mean = test_column(&densities.each_ref().map(|d| d.mean[0]));
    println!("{:>17} {:>11} {:>8} {:>9} {:>3}", "", "log_density", "se", "mean", "n");
    for (i, name) in ["poisson", "negative_binomial"].iter().enumerate() {
        println!("{name:>17} {:>11} {:>8} {:>9} {:>3}", log_density[i], se[i], mean[i], densities[i].n[0]);
    }
    end_block(&[1973]);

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
    end_block(&[1995]);

    let mut new_cars = automobile.rows(&complete[..3]).without(&["log_price"]);
    for (name, values) in [("horsepower", [100.0, 200.0, 600.0]), ("width", [66.0, 66.0, 90.0])] {
        let j = new_cars.names.iter().position(|n| n == name).unwrap();
        new_cars.columns[j] = Column::Numbers(values.to_vec());
    }
    println!("{}", bart_machine_cv.model.check_extrapolation(&x, &new_cars.table()?, &bartmachine::ExtrapolationOptions::new())?);
    end_block(&[2026]);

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
    end_block(&[2088]);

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
    end_block(&[2198]);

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
    end_block(&[2274]);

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
    end_block(&[2454]);

    let before = bart_machine.feature_names();
    let new: Vec<String> = bart_machine_missing.feature_names().into_iter().filter(|f| !before.contains(f)).collect();
    println!("{}", new.join(" "));
    end_block(&[]);

    let bart_machine = options.clone().use_missing_data(true).seed(1).num_chains(4).bart_machine(&x_all, &y_all)?;
    let mut x_star = automobile.rows(&[19]).without(&["log_price"]);
    println!("{}", ends(&bart_machine.calc_credible_intervals(&x_star.table()?, 0.95)?, 2));
    end_block(&[2521]);

    for (name, column) in x_star.names.iter().zip(x_star.columns.iter_mut()) {
        if name == "curb_weight" || name == "symboling" {
            *column = Column::Numbers(vec![f64::NAN]);
        }
    }
    println!("{}", ends(&bart_machine.calc_credible_intervals(&x_star.table()?, 0.95)?, 2));
    end_block(&[2529]);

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
    end_block(&[2559, 2569, 2575]);

    let selection_cv = bartmachine::SelectionCv::default();
    let vs_cv = options.clone().use_missing_data(true).seed(1).num_chains(4).var_selection_by_permute_cv(&x_all, &y_all, &selection_cv)?;
    println!("best method: {}", format!("{:?}", vs_cv.best_method).to_lowercase());
    println!("important variables: {}", vs_cv.important_vars_cv.join(" "));
    end_block(&[2622]);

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
    end_block(&[2715, 2724]);

    let bart_machine_sparse = options.clone().sparse(true).seed(1).num_chains(4).bart_machine(&x, &y)?;
    println!("{}", r7(rmse(&bart_machine_sparse.predict(&x_test)?, &y_test)));
    end_block(&[2742]);

    let mut weights = bart_machine_sparse.split_probabilities()?;
    weights.sort_by(|a, b| b.1.total_cmp(&a.1));
    let names: Vec<&str> = weights[..7].iter().map(|(name, _)| name.as_str()).collect();
    let shares: Vec<String> = weights[..7].iter().map(|(_, w)| round(*w, 3).to_string()).collect();
    println!("{}\n{}", names.join(" "), shares.join(" "));
    end_block(&[2749]);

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
    end_block(&[2864, 2875]);

    let heavy_train = read_csv(&data.join("heavy_tailed_train.csv"));
    let heavy_test = read_csv(&data.join("heavy_tailed_test.csv"));
    let (x_heavy, y_heavy) = (heavy_train.without(&["y"]).table()?, heavy_train.numbers("y"));
    let (x_heavy_test, y_heavy_test) = (heavy_test.without(&["y"]).table()?, heavy_test.numbers("y"));
    let bart_machine_default = options.clone().seed(2).num_chains(4).bart_machine(&x_heavy, &y_heavy)?;
    let bart_machine_grid = options.clone().num_cuts(100).seed(2).num_chains(4).bart_machine(&x_heavy, &y_heavy)?;
    println!("{}", r7(rmse(&bart_machine_default.predict(&x_heavy_test)?, &y_heavy_test)));
    println!("{}", r7(rmse(&bart_machine_grid.predict(&x_heavy_test)?, &y_heavy_test)));
    end_block(&[2901, 2917]);

    // R's quantile(), type 7
    fn quantiles(values: &[f64], at: &[f64]) -> Vec<f64> {
        let mut sorted = values.to_vec();
        sorted.sort_by(f64::total_cmp);
        let quantile = |p: f64| {
            let h = (sorted.len() - 1) as f64 * p;
            let (low, high) = (h as usize, (h as usize + 1).min(sorted.len() - 1));
            sorted[low] + (h - low as f64) * (sorted[high] - sorted[low])
        };
        at.iter().map(|&p| quantile(p)).collect()
    }
    fn correlation(a: &[f64], b: &[f64]) -> f64 {
        let (mean_a, mean_b) = (bartmachine::mean(a), bartmachine::mean(b));
        let sum = |u: &[f64], mu: f64, v: &[f64], mv: f64| u.iter().zip(v).map(|(x, y)| (x - mu) * (y - mv)).sum::<f64>();
        sum(a, mean_a, b, mean_b) / (sum(a, mean_a, a, mean_a) * sum(b, mean_b, b, mean_b)).sqrt()
    }
    // columns as R prints round(data.frame(...), digits), after the names of the rows, if there are any
    fn rounded_table(digits: usize, row_names: &[&str], columns: &[(&str, &[f64])]) -> String {
        let texts: Vec<Vec<String>> = columns.iter().map(|(_, values)| column(values, digits, false)).collect();
        let indent = if row_names.is_empty() { 0 } else { 16 };
        let mut lines = vec![" ".repeat(indent) + &columns.iter().map(|(name, _)| format!("{name:>10}")).collect::<Vec<_>>().join(" ")];
        for i in 0..columns[0].1.len() {
            let name = row_names.get(i).copied().unwrap_or("");
            lines.push(format!("{name:<indent$}") + &texts.iter().map(|t| format!("{:>10}", t[i])).collect::<Vec<_>>().join(" "));
        }
        lines.join("\n")
    }
    // the share of the rows for which a condition holds
    fn share(rows: impl ExactSizeIterator<Item = bool>) -> f64 {
        let n = rows.len() as f64;
        rows.filter(|&holds| holds).count() as f64 / n
    }
    end_block(&[]);

    let clinics = read_csv(&data.join("random_intercepts.csv"));
    let parts = bartmachine::ExtendedOptions::new().linear_covariates(["x1"]).random_intercepts("g");
    let one_chain = |seed: i32| options.clone().num_chains(1).seed(seed);
    let mixed = one_chain(1).bart_machine_extended(&clinics.without(&["y"]).table()?, &clinics.numbers("y"), &parts)?;
    let linear_part = mixed.get_linear_part()?;
    println!("{}", r_vector(&quantiles(&linear_part["beta"].values, &[0.025, 0.5, 0.975])));
    end_block(&[2954]);

    let true_intercepts = read_csv(&data.join("random_intercepts_groups.csv")).numbers("intercept");
    let intercept_draws = linear_part["random_intercepts"].to_matrix(); // a column per group
    let intercepts: Vec<f64> = (0..8).map(|g| bartmachine::mean(intercept_draws.column(g))).collect();
    println!("{}", round(correlation(&true_intercepts, &intercepts), 3));
    end_block(&[2971]);

    let times_data = read_csv(&data.join("censored.csv"));
    let (x_times, log_times) = (times_data.without(&["y", "censored"]).table()?, times_data.numbers("y"));
    let censored: Vec<bool> = times_data.numbers("censored").iter().map(|&c| c == 1.0).collect();
    let aft = one_chain(2).bart_machine_extended(&x_times, &log_times, &bartmachine::ExtendedOptions::new().censored(censored))?;
    let naive = one_chain(2).bart_machine(&x_times, &log_times)?;
    let three_rows = Table::new().numbers("x1", vec![0.1, 0.5, 0.9])?.numbers("x2", vec![0.5; 3])?;
    let (of_aft, of_naive) = (aft.predict(&three_rows, 0.95, false)?, naive.predict(&three_rows)?);
    let at_x1: Vec<[f64; 2]> = (0..3).map(|i| [of_aft["mean"].values[i], of_naive[i]]).collect();
    println!("{}", rounded_table(2, &["aft", "naive"], &[("low", &at_x1[0]), ("middle", &at_x1[1]), ("high", &at_x1[2])]));
    end_block(&[2994]);

    let aft_curves = aft.bart_machine_aft_survival(&three_rows, &[5.0, 10.0, 20.0, 40.0], true, None, 0.95, false)?;
    let survival_at = |time: usize| (0..3).map(|i| aft_curves["survival_mean"].values[time + 4 * i]).collect::<Vec<f64>>(); // times x rows
    println!("{}", rounded_table(3, &[], &[("S(5)", &survival_at(0)), ("S(10)", &survival_at(1)), ("S(20)", &survival_at(2)), ("S(40)", &survival_at(3))]));
    end_block(&[3026]);

    let median = |end: &str| aft_curves[format!("median_{end}").as_str()].values.clone();
    println!("{}", rounded_table(6, &[], &[("estimate", &median("estimate")), ("lower", &median("lower")), ("upper", &median("upper"))]));
    end_block(&[3036]);

    let noisy = read_csv(&data.join("heteroskedastic.csv"));
    let growing_noise = bartmachine::ExtendedOptions::new().heteroskedastic(true);
    let noisy_model = one_chain(4).bart_machine_extended(&noisy.without(&["y"]).table()?, &noisy.numbers("y"), &growing_noise)?;
    let noisy_rows = Table::new().numbers("x1", vec![0.5; 3])?.numbers("x2", vec![0.1, 0.5, 0.9])?;
    let sd_hat = bartmachine::reduce(&noisy_model.bart_machine_get_sd_posterior(&noisy_rows)?, bartmachine::Over::Rows, true, false)?;
    println!("{}", column(&sd_hat, 2, false).join(" "));
    end_block(&[3066]);

    let of_noisy = noisy_model.predict(&noisy_rows, 0.95, false)?;
    println!("{}", rounded_table(2, &[], &[("pi_lower", &of_noisy["prediction_lower"].values), ("pi_upper", &of_noisy["prediction_upper"].values)]));
    end_block(&[3079]);

    let (growing, growing_test) = (read_csv(&data.join("growing_noise_train.csv")), read_csv(&data.join("growing_noise_test.csv")));
    let (x_growing, x_growing_test) = (growing.without(&["y", "y_flat", "y_mult"]).table()?, growing_test.without(&["y"]).table()?);
    let plain = one_chain(6).bart_machine(&x_growing, &growing.numbers("y"))?;
    let het = one_chain(6).bart_machine_extended(&x_growing, &growing.numbers("y"), &growing_noise)?;
    end_block(&[]);

    let fan = plain.check_assumption_homoskedasticity(&x_growing, &bartmachine::HomoskedasticityOptions::new().tests(["white"]))?;
    std::fs::write("heteroskedastic_residuals.png", fan.figure.as_ref().unwrap().png(800, 600, 1.0)?)?;
    end_block(&[]);

    let true_mean: Vec<f64> = growing_test.numbers("x1").iter().zip(growing_test.numbers("x2")).map(|(x1, x2)| 5.0 * x1 + 3.0 * x2).collect();
    let error_of_mean = |y_hat: &[f64]| (true_mean.iter().zip(y_hat).map(|(f, v)| (f - v).powi(2)).sum::<f64>() / 2000.0).sqrt();
    let het_test = het.predict(&x_growing_test, 0.95, false)?;
    let (plain_error, het_error) = (error_of_mean(&plain.predict(&x_growing_test)?), error_of_mean(&het_test["mean"].values));
    println!("plain {}, heteroskedastic {}", round(plain_error, 3), round(het_error, 3));
    end_block(&[3141]);

    let (noise, y_growing_test): (Vec<f64>, _) = (growing_test.numbers("x1").iter().map(|x1| 0.05 + 2.5 * x1 * x1).collect(), growing_test.numbers("y"));
    let cuts = quantiles(&noise, &[1.0 / 3.0, 2.0 / 3.0]);
    let plain_ends: Vec<(f64, f64)> = plain.calc_prediction_intervals(&x_growing_test, 0.95, None)?.iter().map(|i| (i.lower, i.upper)).collect();
    let (het_lower, het_upper) = (&het_test["prediction_lower"].values, &het_test["prediction_upper"].values);
    let het_ends: Vec<(f64, f64)> = het_lower.iter().copied().zip(het_upper.iter().copied()).collect();
    let coverage = |third: usize| {
        let rows: Vec<usize> = (0..2000).filter(|&i| cuts.iter().filter(|&&cut| noise[i] > cut).count() == third).collect();
        [&plain_ends, &het_ends].map(|ends| share(rows.iter().map(|&i| ends[i].0 <= y_growing_test[i] && y_growing_test[i] <= ends[i].1)))
    };
    println!("{}", rounded_table(3, &["plain", "heteroskedastic"], &[("low", &coverage(0)), ("middle", &coverage(1)), ("high", &coverage(2))]));
    end_block(&[3156]);

    let all_three = bartmachine::HomoskedasticityOptions::new().seed(6);
    println!("{}", tests_table(&plain.check_assumption_homoskedasticity(&x_growing, &all_three)?));
    end_block(&[3179]);

    let plain_flat = one_chain(6).bart_machine(&x_growing, &growing.numbers("y_flat"))?;
    println!("{}", tests_table(&plain_flat.check_assumption_homoskedasticity(&x_growing, &all_three)?));
    end_block(&[3193]);

    let of_log = one_chain(8).response_transform(bartmachine::ResponseTransform::Log);
    let log_fit = of_log.bart_machine_extended(&x_growing, &growing.numbers("y_mult"), &bartmachine::ExtendedOptions::new())?;
    let of_log_fit = log_fit.predict(&x_growing_test, 0.95, false)?;
    println!("{}", of_log_fit.names().collect::<Vec<_>>().join(" "));
    end_block(&[]);

    let (skewed, fresh) = (read_csv(&data.join("skewed_train.csv")), read_csv(&data.join("skewed_test.csv")));
    let (x_skew, x_fresh) = (skewed.without(&["y_skew", "y_exp"]).table()?, fresh.without(&["y_skew", "y_exp"]).table()?);
    let nothing_added = bartmachine::ExtendedOptions::new();
    let quantile_fit = |p: f64| one_chain(11).quantile(p).bart_machine_extended(&x_skew, &skewed.numbers("y_skew"), &nothing_added);
    let (q05, q95) = (quantile_fit(0.05)?, quantile_fit(0.95)?);
    let truth = |p: f64| [0.1, 0.5, 0.9].map(|x1: f64| 4.0 * x1 - (0.5 + x1) * (1.0 - p).ln());
    let (at_q05, at_q95) = (q05.predict(&three_rows, 0.95, false)?, q95.predict(&three_rows, 0.95, false)?);
    let quantile_columns = [("q05", at_q05["mean"].values.as_slice()), ("true_q05", &truth(0.05)), ("q95", &at_q95["mean"].values), ("true_q95", &truth(0.95))];
    println!("{}", rounded_table(2, &[], &quantile_columns));
    end_block(&[3271]);

    let (low_end, high_end) = (q05.predict(&x_fresh, 0.95, false)?, q95.predict(&x_fresh, 0.95, false)?);
    let y_skew_fresh = fresh.numbers("y_skew");
    let below = share((0..5000).map(|i| y_skew_fresh[i] < low_end["mean"].values[i]));
    let above = share((0..5000).map(|i| y_skew_fresh[i] > high_end["mean"].values[i]));
    println!("below {} above {}", round(below, 3), round(above, 3));
    end_block(&[3295]);

    let any_shape = one_chain(12).nonparametric_errors(true).bart_machine_extended(&x_skew, &skewed.numbers("y_exp"), &nothing_added)?;
    let errors_at = [-1.5, -0.75, 0.0, 1.0, 3.0];
    let density = any_shape.get_error_density(Some(&errors_at), 0.95)?;
    let true_density = errors_at.map(|e: f64| if e >= -1.0 { (-(e + 1.0)).exp() } else { 0.0 });
    let band = density["intervals"].to_matrix();
    println!("{}", rounded_table(3, &[], &[("error", &errors_at), ("truth", &true_density), ("estimate", &density["density"].values), ("ci_lower", band.column(0)),
        ("ci_upper", band.column(1))]));
    end_block(&[3321]);

    let normal_errors = one_chain(12).bart_machine(&x_skew, &skewed.numbers("y_exp"))?;
    let (shape_ends, normal_ends) = (any_shape.predict(&x_fresh, 0.95, false)?, normal_errors.calc_prediction_intervals(&x_fresh, 0.95, None)?);
    let (shape_lower, shape_upper) = (&shape_ends["prediction_lower"].values, &shape_ends["prediction_upper"].values);
    let y_exp_fresh = fresh.numbers("y_exp");
    let below = [share((0..5000).map(|i| y_exp_fresh[i] < shape_lower[i])), share((0..5000).map(|i| y_exp_fresh[i] < normal_ends[i].lower))];
    let above = [share((0..5000).map(|i| y_exp_fresh[i] > shape_upper[i])), share((0..5000).map(|i| y_exp_fresh[i] > normal_ends[i].upper))];
    println!("{}", rounded_table(3, &["any shape", "normal"], &[("below", &below), ("above", &above)]));
    end_block(&[3339]);

    let visits = read_csv(&data.join("visits.csv"));
    let per_hour = bartmachine::WrapperOptions::new().family(bartmachine::CountFamily::NegativeBinomial).exposure(visits.numbers("hours"));
    let visit_model = one_chain(13).bart_machine_count(&visits.without(&["hours", "visits"]).table()?, &visits.numbers("visits"), &per_hour)?;
    let expected = visit_model.predict_count(&three_rows, Some(&[1.0, 1.0, 4.0]), 0.95, false)?;
    let true_counts = [1.1_f64.exp(), 1.5_f64.exp(), 4.0 * 1.9_f64.exp()];
    let mut count_columns: Vec<(&str, &[f64])> = vec![("truth", &true_counts)];
    for (name, result) in [("y_hat", "mean"), ("ci_lower", "lower"), ("ci_upper", "upper"), ("pi_lower", "pi_lower"), ("pi_upper", "pi_upper"), ("prob_zero", "prob_zero")] {
        count_columns.push((name, &expected[result].values));
    }
    println!("{}", rounded_table(2, &[], &count_columns));
    end_block(&[3368]);

    println!("{}", column(&quantiles(&visit_model.summary_values()?["dispersion"].values, &[0.025, 0.5, 0.975]), 2, false).join(" "));
    end_block(&[3384]);

    let replicates = options.clone().seed(1).num_chains(4).replicates(&x, &y, 9)?;
    let arr: Vec<&Model> = std::iter::once(&bart_machine).chain(&replicates).collect();
    let y_hat_arr = bartmachine::predict_bart_machine_arr(&arr, &x_test)?;
    println!("{}", r7(rmse(&y_hat_arr, &y_test)));
    end_block(&[3411]);

    let bart_machine = options.clone().seed(1).num_chains(4).bart_machine(&x, &y)?;
    let demo = std::env::temp_dir().join("bart_demo.bart");
    bart_machine.bart_machine_save(&demo)?;
    let first_four = train.rows(&[0, 1, 2, 3]).without(&["y"]).table()?;
    println!("{}", r7(std::fs::metadata(&demo)?.len() as f64 / 1e6));
    println!("{}", Model::try_from(bart_machine_load(&demo)?)?.predict(&first_four)? == bart_machine.predict(&first_four)?);
    end_block(&[3526]);

    let bart_machine = Model::try_from(bart_machine_load(&demo)?)?;
    let first_four = train.rows(&[0, 1, 2, 3]).without(&["y"]).table()?;
    println!("{}", r_vector(&bart_machine.predict(&first_four)?));
    end_block(&[3449]);

    let bm4 = options.clone().num_chains(4).seed(1).num_threads(4).bart_machine(&x, &y)?;
    let bm1 = options.clone().num_chains(4).seed(1).num_threads(1).bart_machine(&x, &y)?;
    println!("{}", bm4.predict(&x)? == bm1.predict(&x)?);
    end_block(&[3610]);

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
    end_block(&[3662]);

    println!("{}", model.summary()?);
    end_block(&[3673]);

    let mut order: Vec<usize> = (0..grid.len()).collect();
    order.sort_by(|&a, &b| oos_error[a].total_cmp(&oos_error[b]));
    for g in order {
        println!("{} {} {:.4}", grid[g].k.unwrap(), grid[g].num_trees.unwrap(), oos_error[g]);
    }
    end_block(&[3702]);

    let default_model = options.clone().seed(1).num_threads(4).bart_machine(&x, y.clone())?;
    println!("{}", default_model.summary_with(default_model.classes(), 0.7)?);
    end_block(&[3742]);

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
    end_block(&[3774, 3784]);

    let first_two = pima.rows(&[0, 1]).without(&["type"]).table()?;
    let p: Vec<String> = model.predict(&first_two)?.iter().map(|p| format!("{p:.3}")).collect();
    println!("{}", p.join(" "));
    end_block(&[3805]);

    println!("{:?}", model.predict_class(&first_two, 0.5)?);
    end_block(&[3811]);

    let age = options.clone().k(k).num_trees(m).seed(1).num_chains(4).cov_importance_test(&x, y.clone(), &["age"], 100, None)?;
    println!("p_val =  {}", r7(age.p_value));
    let figure = plot::cov_importance_test(&age, true, labels.len(), "bartMachine test for importance of covariate(s): age")?;
    std::fs::write("cov_test_age.png", figure.png(800, 600, 1.0)?)?;
    end_block(&[3834]);

    std::fs::write("pd_glu.png", pd_plot(&model, &x, &pima.numbers("glu"), "glu")?)?;
    end_block(&[]);

    println!("{}", ends(&model.calc_credible_intervals(&first_two, 0.95)?, 3));
    end_block(&[3882]);

    let calibration = model.check_calibration(&x, &checking)?;
    println!("{calibration}");
    std::fs::write("calibration_pima.png", calibration.figure.as_ref().unwrap().png(800, 600, 1.0)?)?;
    end_block(&[3901]);

    let (iris_train, iris_test) = (read_csv(&data.join("iris_train.csv")), read_csv(&data.join("iris_test.csv")));
    let (x_iris, species) = (iris_train.without(&["Species"]).table()?, iris_train.labels("Species"));
    let sequential = bartmachine::MulticlassOptions::new().multiclass_method(bartmachine::MulticlassMethod::Sequential);
    let mc_sequential = one_chain(1).bart_machine_multiclass(&x_iris, &species, &sequential)?;
    let of_three = mc_sequential.predict(&iris_test.rows(&[0, 19, 39]).without(&["Species"]).table()?)?;
    let class_labels = mc_sequential.class_labels();
    let by_class: Vec<(&str, &[f64])> = (0..3).map(|k| (class_labels[k].as_str(), of_three.column(k))).collect();
    println!("{}", rounded_table(3, &[], &by_class));
    end_block(&[3950]);

    let (x_iris_test, species_test) = (iris_test.without(&["Species"]).table()?, iris_test.labels("Species"));
    let test_errors = |model: &bartmachine::MulticlassModel| -> bartmachine::Result<String> {
        let e = model.bart_predict_for_test_data(&x_iris_test, &species_test)?.errors;
        Ok(format!("error {:.3}  brier {:.3}  log_loss {:.3}", e["misclassified"].values[0], e["brier"].values[0], e["log_loss"].values[0]))
    };
    println!("{}", test_errors(&mc_sequential)?);
    end_block(&[3964]);

    let log_linear = bartmachine::MulticlassOptions::new().multiclass_method(bartmachine::MulticlassMethod::Logit);
    println!("{}", test_errors(&one_chain(1).bart_machine_multiclass(&x_iris, &species, &log_linear)?)?);
    end_block(&[3999]);

    let iris_grid = bartmachine::CvOptions::new().num_trees_cvs([20, 50]).k_cvs([1.0, 2.0]).folds(Folds::KFolds(3));
    let by_default = bartmachine::MulticlassOptions::new();
    let iris_stats = one_chain(1).bart_machine_multiclass_cv(&x_iris, &species, &by_default, &iris_grid)?.cv_stats;
    let iris_columns = [("k", "k"), ("num_trees", "num_trees"), ("brier", "brier_score"), ("log_loss", "log_loss")].map(|(name, of)| (name, iris_stats[of].values.as_slice()));
    println!("{}", rounded_table(3, &[], &iris_columns));
    end_block(&[4030]);

    let mc_default = one_chain(1).bart_machine_multiclass(&x_iris, &species, &by_default)?;
    let petal_lengths = quantiles(&iris_train.numbers("Petal.Length"), &[0.1, 0.5, 0.9]);
    let petal_length = mc_default.pd_plot(&x_iris, "Petal.Length", &petal_lengths, 0.95, false)?.averages; // values x draws x classes
    let draws = petal_length.dims[1];
    let average = |value: usize, class: usize| (0..draws).map(|draw| petal_length.values[value + 3 * (draw + draws * class)]).sum::<f64>() / draws as f64;
    let averages: Vec<Vec<f64>> = (0..3).map(|class| (0..3).map(|value| average(value, class)).collect()).collect();
    let by_class: Vec<(&str, &[f64])> = (0..3).map(|k| (class_labels[k].as_str(), averages[k].as_slice())).collect();
    println!("{}", rounded_table(3, &[], &by_class));
    end_block(&[4043]);

    let width = one_chain(1).cov_importance_test_multiclass(&x_iris, &species, &by_default, &["Petal.Width"], 20)?;
    println!("{}", r7(width.p_value));
    end_block(&[4056]);

    let grades = read_csv(&data.join("ordinal.csv"));
    let levels = ["poor", "fair", "good", "excellent"];
    let ordinal = one_chain(3).bart_machine_ordinal(&grades.without(&["y"]).table()?, &grades.labels("y"), &levels, &bartmachine::ExtendedOptions::new())?;
    let low_and_high = Table::new().numbers("x1", vec![0.1, 0.9])?.numbers("x2", vec![0.5; 2])?;
    let level_probs = ordinal.predict(&low_and_high, 0.95, false)?["class_probs"].to_matrix();
    let by_level: Vec<(&str, &[f64])> = (0..4).map(|k| (levels[k], level_probs.column(k))).collect();
    println!("{}", rounded_table(3, &[], &by_level));
    end_block(&[4095]);

    let cutpoints = bartmachine::reduce(&ordinal.get_cutpoints()?, bartmachine::Over::Columns, true, false)?;
    println!("{}", column(&cutpoints, 2, false).join(" "));
    end_block(&[4110]);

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
    end_block(&[4155]);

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
    end_block(&[4188]);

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
    end_block(&[4234, 4243, 4251]);

    let of_forest = |seed: i32, num_chains: usize| Options::for_bcf().num_threads(num_threads).seed(seed).num_chains(num_chains); // R's: more trees, a longer burn-in
    let x_causal = causal_data.without(&["z", "y"]).table()?;
    let bcf = of_forest(1, 4).bart_machine_bcf(&x_causal, &causal_data.numbers("z"), &causal_data.numbers("y"), &bartmachine::BcfOptions::new())?;
    let summary = bcf.summary_values()?;
    let (estimates, averaged) = (summary["estimates"].to_matrix(), &summary["num_averaged"].values);
    println!("n = {} ({} treated), overlap rule \"sd\" flags {} units", averaged[0], averaged[1], summary["num_flagged"].values[0]);
    println!(
        "{}",
        table_text(&names, &[
            ("estimate", column(estimates.column(0), 3, false)),
            ("sd", column(estimates.column(1), 5, false)),
            ("lower_95", column(estimates.column(2), 3, false)),
            ("upper_95", column(estimates.column(3), 3, false)),
            ("n", averaged.iter().map(|a| format!("{a}")).collect()),
        ])
    );
    end_block(&[4287]);

    let bcf_data = read_csv(&data.join("bcf.csv"));
    let known = bartmachine::BcfOptions::new().propensity(bcf_data.numbers("propensity"));
    let x_bcf = bcf_data.without(&["propensity", "z", "y"]).table()?;
    let forest = of_forest(5, 1).bart_machine_bcf(&x_bcf, &bcf_data.numbers("z"), &bcf_data.numbers("y"), &known)?;
    println!("{}", column(&quantiles(&forest.summary_values()?["ate_draws"].values, &[0.025, 0.5, 0.975]), 2, false).join(" "));
    end_block(&[4319]);

    let two_rows = Table::new().numbers("x1", vec![0.5; 2])?.numbers("x2", vec![0.1, 0.9])?;
    println!("{}", column(&forest.bcf_effects(&two_rows, Some(&[0.5, 0.5]), 0.95)?["cate_mean"].values, 2, false).join(" "));
    end_block(&[4334]);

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
    end_block(&[4360]);

    let median = |name: &str| curves[name].values.iter().map(|v| format!("{v}")).collect::<Vec<_>>();
    println!(
        "{}",
        table_text(&["1".into(), "2".into()], &[
            ("estimate", median("median_estimate")),
            ("lower", median("median_lower")),
            ("upper", median("median_upper"))
        ])
    );
    end_block(&[4375]);

    println!(
        "{}",
        table_text(&["1".into(), "2".into()], &[
            ("estimate", column(&curves["rmst_mean"].values, 1, false)),
            ("sd", column(&curves["rmst_sd"].values, 1, false)),
            ("lower", column(&curves["rmst_lower"].values, 1, false)),
            ("upper", column(&curves["rmst_upper"].values, 1, false))
        ])
    );
    end_block(&[4383]);

    let with_sex = |sex: f64| -> bartmachine::Result<Table<'static>> {
        let n = lung_data.num_rows();
        Table::new().numbers("age", lung_data.numbers("age"))?.numbers("sex", vec![sex; n])?.numbers("ph.ecog", lung_data.numbers("ph.ecog"))
    };
    let hr = surv.bart_machine_hazard_ratio(&with_sex(2.0)?, &with_sex(1.0)?, 1, 0.95)?;
    let last = |name: &str| r7(*hr[name].values.last().unwrap());
    println!("{} average {} {} {} {}", k + 1, last("mean"), last("median"), last("lower"), last("upper"));
    end_block(&[4402]);

    println!("{}", surv.check_survival_predictions(&x, &bartmachine::SurvivalPredictionsOptions::new().seed(1))?);
    end_block(&[4415]);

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
        println!("{}", column(&[times[4], times[9], times[14]], 7, false).join(" "));
        for i in 0..2 {
            let at = |t: usize| incidence[t + k * (c * 2 + i)];
            println!("[{},] {}", i + 1, column(&[at(4), at(9), at(14)], 3, false).join(" "));
        }
        println!("");
    }
    end_block(&[4454]);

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
    end_block(&[4491]);

    let hurdle_data = read_csv(&data.join("hurdle.csv"));
    let x = hurdle_data.without(&["y"]).table()?;
    let hurdle = options.clone().seed(1).num_chains(4).bart_machine_hurdle(&x, &hurdle_data.numbers("y"), &wrapper)?;
    let p = hurdle.predict_hurdle(&Table::new().numbers("x1", vec![0.1, 0.9])?.numbers("x2", vec![0.5, 0.5])?, 0.95, None, false)?;
    let names = ["mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"];
    let headers = ["y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"];
    let columns: Vec<(&str, Vec<String>)> = headers.iter().zip(names).map(|(h, n)| (*h, column(&p[n].values, 3, false))).collect();
    println!("{}", table_text(&["1".into(), "2".into()], &columns));
    end_block(&[4525]);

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
    end_block(&[4568]);

    let cate = &constrained.fit_results()?["cate_mean"].values;
    println!("{} {}", r7(cate.iter().copied().fold(f64::INFINITY, f64::min)), r7(cate.iter().copied().fold(f64::NEG_INFINITY, f64::max)));
    end_block(&[4586]);

    let rows = train.rows(&[0, 1, 2, 3]).without(&["y"]);
    let mut csv = rows.names.iter().map(|n| format!("\"{n}\"")).collect::<Vec<_>>().join(",") + "\n";
    for i in 0..4 {
        csv += &(rows.names.iter().map(|n| format!("{:.14e}", rows.numbers(n)[i])).collect::<Vec<_>>().join(",") + "\n");
    }
    let x_new = std::env::temp_dir().join("x_new.csv");
    std::fs::write(&x_new, csv)?;
    println!("{}", r_vector(&bart_machine.predict(&read_csv(&x_new).table()?)?));
    end_block(&[5342]);

    // END OF BLOCKS

    compare(&blocks);
    Ok(())
}
