use crate::error::{invalid, Result};
use crate::Matrix;
use std::borrow::Cow;
use std::collections::{BTreeSet, HashMap};

#[derive(Debug, Clone)]
pub(crate) enum Values<'a> {
    Numbers(Cow<'a, [f64]>),
    /// a code 0, 1, ... per row, negative where the value is missing
    Factor { codes: Vec<i32>, levels: Vec<String> },
}

#[derive(Debug, Clone)]
pub(crate) struct Column<'a> {
    pub name: String,
    pub values: Values<'a>,
}

/// The predictors: columns with names, of numbers or factors
///
/// Numbers are borrowed, not copied, if they are given as a slice. A NaN is a missing value.
///
/// ```
/// use bartmachine::Table;
///
/// let area = [35.0, 62.5, f64::NAN];
/// let city = ["Rome", "Oslo", "Rome"];
/// let homes = Table::new().numbers("area", &area)?.factor("city", &city)?;
/// assert_eq!((homes.num_rows(), homes.num_columns()), (3, 2));
/// # Ok::<(), bartmachine::Error>(())
/// ```
#[derive(Debug, Clone, Default)]
pub struct Table<'a> {
    num_rows: usize,
    pub(crate) columns: Vec<Column<'a>>,
}

impl<'a> Table<'a> {
    /// A table without columns
    pub fn new() -> Self {
        Table::default()
    }

    /// Columns of numbers from the columns of a matrix
    pub fn from_matrix<S: AsRef<str>>(names: &[S], matrix: &'a Matrix<f64>) -> Result<Self> {
        if names.len() != matrix.num_columns() {
            return invalid(format!("there are {} names for {} columns", names.len(), matrix.num_columns()));
        }
        let mut table = Table::new();
        for (j, name) in names.iter().enumerate() {
            table = table.numbers(name.as_ref(), matrix.column(j))?;
        }
        Ok(table)
    }

    /// Columns of numbers from the columns of an array, copied unless they are contiguous
    #[cfg(feature = "ndarray")]
    pub fn from_array<S: AsRef<str>>(names: &[S], array: &'a ndarray::Array2<f64>) -> Result<Self> {
        if names.len() != array.ncols() {
            return invalid(format!("there are {} names for {} columns", names.len(), array.ncols()));
        }
        let mut table = Table::new();
        for (j, name) in names.iter().enumerate() {
            let column = array.index_axis(ndarray::Axis(1), j);
            table = match column.to_slice() {
                Some(numbers) => table.numbers(name.as_ref(), numbers)?,
                None => table.numbers(name.as_ref(), column.to_vec())?,
            };
        }
        Ok(table)
    }

    /// Adds a column of numbers: a `&[f64]`, which is borrowed, or a `Vec<f64>`.
    pub fn numbers(self, name: &str, numbers: impl IntoNumbers<'a>) -> Result<Self> {
        let numbers = numbers.into_numbers();
        self.add(name, numbers.len(), Values::Numbers(numbers))
    }

    /// Adds a factor (a categorical variable). Its levels are the different values, sorted by their bytes.
    pub fn factor<S: AsRef<str>>(self, name: &str, values: &[S]) -> Result<Self> {
        self.factor_of(name, values.iter().map(|v| Some(v.as_ref())))
    }

    /// Adds a factor with missing values, which are `None`. All of them may be missing in data to predict at.
    pub fn factor_with_missing<S: AsRef<str>>(self, name: &str, values: &[Option<S>]) -> Result<Self> {
        self.factor_of(name, values.iter().map(|v| v.as_ref().map(AsRef::as_ref)))
    }

    /// Adds a factor whose value in row i is `levels[codes[i]]`, or missing if `codes[i]` is negative. The order of the levels is kept.
    pub fn factor_codes<S: AsRef<str>>(self, name: &str, codes: Vec<i32>, levels: &[S]) -> Result<Self> {
        if codes.iter().any(|&c| c >= 0 && c as usize >= levels.len()) {
            return invalid(format!("the factor \"{name}\" has a code beyond its levels"));
        }
        let levels: Vec<String> = levels.iter().map(|l| l.as_ref().to_string()).collect();
        if levels.iter().collect::<BTreeSet<_>>().len() != levels.len() {
            return invalid(format!("the factor \"{name}\" has a level twice"));
        }
        self.add(name, codes.len(), Values::Factor { codes, levels })
    }

    fn factor_of<'s>(self, name: &str, values: impl Iterator<Item = Option<&'s str>> + Clone) -> Result<Self> {
        let levels: BTreeSet<&str> = values.clone().flatten().collect();
        let code_of: HashMap<&str, i32> = levels.iter().zip(0..).map(|(&l, c)| (l, c)).collect();
        let codes: Vec<i32> = values.map(|v| v.map_or(-1, |v| code_of[v])).collect();
        let levels = levels.into_iter().map(String::from).collect();
        self.add(name, codes.len(), Values::Factor { codes, levels })
    }

    fn add(mut self, name: &str, num_rows: usize, values: Values<'a>) -> Result<Self> {
        if !self.columns.is_empty() && num_rows != self.num_rows {
            return invalid(format!("the column \"{name}\" has {num_rows} rows and those before it have {}", self.num_rows));
        }
        if self.columns.iter().any(|c| c.name == name) {
            return invalid(format!("there are two columns \"{name}\""));
        }
        self.num_rows = num_rows;
        self.columns.push(Column { name: name.to_string(), values });
        Ok(self)
    }

    pub fn num_rows(&self) -> usize {
        self.num_rows
    }
    pub fn num_columns(&self) -> usize {
        self.columns.len()
    }
    pub fn column_names(&self) -> impl Iterator<Item = &str> + '_ {
        self.columns.iter().map(|c| c.name.as_str())
    }

    pub(crate) fn position(&self, name: &str) -> Result<i32> {
        match self.columns.iter().position(|c| c.name == name) {
            Some(j) => Ok(j as i32),
            None => invalid(format!("the data have no column \"{name}\"")),
        }
    }
}

/// What can be a column of numbers: `&[f64]`, `&[f64; N]` and `&Vec<f64>`, which are borrowed, and `Vec<f64>`
pub trait IntoNumbers<'a> {
    fn into_numbers(self) -> Cow<'a, [f64]>;
}
impl<'a> IntoNumbers<'a> for &'a [f64] {
    fn into_numbers(self) -> Cow<'a, [f64]> {
        Cow::Borrowed(self)
    }
}
impl<'a, const N: usize> IntoNumbers<'a> for &'a [f64; N] {
    fn into_numbers(self) -> Cow<'a, [f64]> {
        Cow::Borrowed(self)
    }
}
impl<'a> IntoNumbers<'a> for &'a Vec<f64> {
    fn into_numbers(self) -> Cow<'a, [f64]> {
        Cow::Borrowed(self)
    }
}
impl<'a> IntoNumbers<'a> for Vec<f64> {
    fn into_numbers(self) -> Cow<'a, [f64]> {
        Cow::Owned(self)
    }
}

/// What a model explains: a number per row (regression) or one of two classes per row (classification)
///
/// Functions take numbers directly: `options.bart_machine(&table, &y)`.
#[derive(Debug, Clone)]
pub struct Response<'a> {
    pub(crate) y: Cow<'a, [f64]>,
    /// the other class and the one whose probability is predicted
    pub(crate) classes: Option<[String; 2]>,
    /// those of [`Response::test_classes`]
    pub(crate) labels: Option<Vec<String>>,
}

impl<'a> Response<'a> {
    /// Two classes. The model predicts the probability of the second in the order of their bytes: of "yes", not of "no".
    pub fn classes<S: AsRef<str>>(labels: &[S]) -> Result<Response<'static>> {
        match Response::two_classes(labels)? {
            [_, target] => Response::target_class(labels, &target),
        }
    }

    /// Two classes, `target` being the one whose probability is predicted
    pub fn target_class<S: AsRef<str>>(labels: &[S], target: &str) -> Result<Response<'static>> {
        let [first, second] = Response::two_classes(labels)?;
        let classes = if target == second {
            [first, second]
        } else if target == first {
            [second, first]
        } else {
            return invalid(format!("no row has the class \"{target}\""));
        };
        let y = labels.iter().map(|l| f64::from(l.as_ref() == target)).collect();
        Ok(Response { y: Cow::Owned(y), classes: Some(classes), labels: None })
    }

    /// The classes of new data, for [`Model::bart_predict_for_test_data`](crate::Model::bart_predict_for_test_data) only: which class is which is the model's
    /// matter, so all rows may be of one class
    pub fn test_classes<S: AsRef<str>>(labels: &[S]) -> Response<'static> {
        let labels: Vec<String> = labels.iter().map(|l| l.as_ref().to_string()).collect();
        Response { y: Cow::Owned(vec![0.0; labels.len()]), classes: None, labels: Some(labels) }
    }

    fn two_classes<S: AsRef<str>>(labels: &[S]) -> Result<[String; 2]> {
        let different: BTreeSet<&str> = labels.iter().map(AsRef::as_ref).collect();
        match different.iter().collect::<Vec<_>>()[..] {
            [a, b] => Ok([a.to_string(), b.to_string()]),
            _ => invalid(format!(
                "classification needs two classes, and the response has {}; for more, use bart_machine_multiclass or bart_machine_classes",
                different.len()
            )),
        }
    }
}

/// Regression
impl<'a, T: IntoNumbers<'a>> From<T> for Response<'a> {
    fn from(y: T) -> Self {
        Response { y: y.into_numbers(), classes: None, labels: None }
    }
}
