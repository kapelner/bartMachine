//! A regression with intervals, saved as a picture: cargo run --example regression
use bartmachine::{guide, plot, Options, Table};

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let d = guide::data();
    let table = Table::new().numbers("x1", &d.x1)?.numbers("x2", &d.x2)?.numbers("x3", &d.x3)?.numbers("x4", &d.x4)?.factor("region", &d.region)?;
    let model = Options::new().num_chains(4).seed(1).bart_machine(&table, &d.y)?;
    let fitted = model.predict(&table)?;
    let intervals = model.calc_prediction_intervals(&table, 0.95, None)?;
    let covered = intervals.iter().zip(&d.y).filter(|(i, y)| i.lower <= **y && **y <= i.upper).count();
    println!("{model:?}\n{covered} of {} responses are in their 95% prediction intervals", d.y.len());
    let figure = plot::plot_y_vs_yhat(&d.y, &fitted, Some((&intervals, plot::Intervals::Prediction)), 0.95, true)?;
    let path = std::env::temp_dir().join("bartmachine_regression.png");
    std::fs::write(&path, figure.png(800, 600, 1.0)?)?;
    println!("the plot is in {}", path.display());
    Ok(())
}
