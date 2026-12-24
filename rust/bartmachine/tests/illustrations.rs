//! `print_tree_illustrations`: the trees drawn to files in the working directory, which this program, with one test, changes

use bartmachine::{CvOptions, ExtendedOptions, MulticlassOptions, Options, Response, ResponseTransform, Table, WrapperOptions};
use std::fs;
use std::ops::ControlFlow;
use std::path::Path;

fn names() -> Vec<String> {
    let mut names: Vec<String> = fs::read_dir(".").unwrap().map(|f| f.unwrap().file_name().into_string().unwrap()).collect();
    names.sort();
    names
}

fn clear() {
    names().iter().for_each(|f| fs::remove_file(f).unwrap());
}

/// The width and the height in the header of a PNG file, and that its parts have the sizes that they say
fn size(file: &str) -> (usize, usize) {
    let png = fs::read(file).unwrap();
    let at = |i: usize| u32::from_be_bytes(png[i..i + 4].try_into().unwrap()) as usize;
    assert_eq!(&png[..8], b"\x89PNG\r\n\x1a\n");
    assert_eq!((&png[12..16], &png[37..41]), (&b"IHDR"[..], &b"PLTE"[..]));
    assert_eq!(&png[813 + 12 + at(813) + 4..][..4], b"IEND");
    (at(16), at(20))
}

#[test]
fn trees_are_drawn_to_files() {
    let reference = fs::canonicalize(Path::new(env!("CARGO_MANIFEST_DIR")).join("../../bindings/reference")).unwrap();
    let csv = fs::read_to_string(reference.join("regression/data.csv")).unwrap();
    let rows: Vec<Vec<&str>> = csv.lines().map(|line| line.split(',').collect()).collect();
    let column = |name: &str| -> Vec<&str> {
        let j = rows[0].iter().position(|c| *c == name).unwrap();
        rows[1..].iter().map(|row| row[j]).collect()
    };
    let numbers = |name: &str| -> Vec<f64> { column(name).iter().map(|v| v.parse().unwrap_or(f64::NAN)).collect() };
    let (x1, x2, group, y) = (numbers("x1"), numbers("x2"), column("group"), numbers("y"));
    let table = Table::new().numbers("x1", &x1).unwrap().numbers("x2", &x2).unwrap().factor("group", &group).unwrap();
    // the sizes of R's files
    let layouts = fs::read_to_string(reference.join("illustrations/layouts.txt")).unwrap();
    let sizes_of = |model: &str| -> Vec<(usize, usize)> {
        layouts
            .lines()
            .filter_map(|line| line.strip_prefix(&format!("size\t{model}\t")))
            .map(|line| line.split('\t').skip(1).map(|v| v.parse().unwrap()).collect::<Vec<usize>>())
            .map(|v| (v[0], v[1]))
            .collect()
    };
    let (sizes, sizes_of_log) = (sizes_of("small"), sizes_of("small_log"));
    assert_eq!((sizes.len(), sizes_of_log.len()), (4, 4));

    let folder = std::env::temp_dir().join(format!("bartmachine-illustrations-{}", std::process::id()));
    fs::create_dir_all(&folder).unwrap();
    std::env::set_current_dir(&folder).unwrap();
    let options = Options::new().num_trees(3).num_burn_in(50).num_samples(4).num_chains(1).seed(5).num_threads(1);
    let plain = options.bart_machine(&table, &y).unwrap();
    assert!(names().is_empty());
    let drawn = options.clone().print_tree_illustrations(true).verbose(true).bart_machine(&table, &y).unwrap();
    assert_eq!(drawn.to_bytes().unwrap(), plain.to_bytes().unwrap());
    assert_eq!(names(), (1..=4).map(|g| format!("BART_sample_{g:05}.png")).collect::<Vec<String>>());
    assert_eq!(names().iter().map(|f| size(f)).collect::<Vec<_>>(), sizes);
    clear();

    let two = ["BART_sample_00001.png", "BART_sample_00002.png"];
    let few = Options::new().num_trees(2).num_burn_in(5).num_samples(2).num_chains(1).seed(1).num_threads(1).print_tree_illustrations(true);
    few.bart_machine_extended(&table, &y, &ExtendedOptions::new().heteroskedastic(true)).unwrap();
    assert_eq!(names(), two);
    clear();
    let thirds: Vec<&str> = y.iter().map(|&v| if v < 5.0 { "a" } else if v < 9.0 { "b" } else { "c" }).collect();
    few.bart_machine_ordinal(&table, &thirds, &["a", "b", "c"], &ExtendedOptions::new()).unwrap();
    assert_eq!(names(), two);
    clear();
    let cv = CvOptions::new().num_trees_cvs([2]).k_cvs([2.0]).folds(bartmachine::Folds::KFolds(2));
    few.bart_machine_cv(&table, &y, &cv).unwrap();
    assert_eq!(names(), two);
    clear();
    few.bart_machine_ordinal_cv(&table, &thirds, &["a", "b", "c"], &ExtendedOptions::new(), &cv).unwrap();
    assert_eq!(names(), two);
    clear();

    // with a response_transform, by bart_machine_extended() and by the cross-validation: once, as the progress of the drawing starts once
    let lowest = y.iter().copied().fold(f64::INFINITY, f64::min);
    let positive: Vec<f64> = y.iter().map(|v| v - lowest + 1.0).collect();
    let log = options.clone().response_transform(ResponseTransform::Log).print_tree_illustrations(true);
    log.bart_machine_extended(&table, &positive, &ExtendedOptions::new()).unwrap();
    assert_eq!(names().len(), 4);
    assert_eq!(names().iter().map(|f| size(f)).collect::<Vec<_>>(), sizes_of_log);
    clear();
    let mut halves = 0;
    let few_of_log = few.clone().response_transform(ResponseTransform::Log);
    few_of_log
        .progress(|share| {
            halves += usize::from(share == 0.5 && !names().is_empty()); // after the first of two files
            ControlFlow::Continue(())
        })
        .bart_machine_extended_cv(&table, &positive, &cv)
        .unwrap();
    assert_eq!(halves, 1);
    assert_eq!(names(), two);
    clear();

    let refused = [
        few.bart_machine_multiclass(&table, &thirds, &MulticlassOptions::new()).err(),
        few.bart_machine_multiclass_cv(&table, &thirds, &MulticlassOptions::new(), &cv).err(),
        few.bart_machine_hurdle(&table, &y, &WrapperOptions::new()).err(),
        few.bart_machine_arr(&table, Response::from(&y), 2).err(),
    ];
    assert!(refused.iter().all(|e| e.as_ref().unwrap().to_string().contains("print_tree_illustrations")), "{refused:?}");
    assert!(names().is_empty());
    std::env::set_current_dir(std::env::temp_dir()).unwrap();
    fs::remove_dir(&folder).unwrap();
}
