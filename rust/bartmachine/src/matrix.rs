use std::ops::Index;

/// A matrix, stored column by column
#[derive(Debug, Clone, PartialEq)]
pub struct Matrix<T> {
    num_rows: usize,
    num_columns: usize,
    data: Vec<T>,
}

impl<T> Matrix<T> {
    /// `data` holds the columns one after the other.
    ///
    /// # Panics
    /// If `data` does not have `num_rows * num_columns` elements.
    pub fn from_columns(num_rows: usize, num_columns: usize, data: Vec<T>) -> Self {
        assert_eq!(Some(data.len()), num_rows.checked_mul(num_columns), "a matrix must have num_rows * num_columns elements");
        Matrix { num_rows, num_columns, data }
    }
    pub fn num_rows(&self) -> usize {
        self.num_rows
    }
    pub fn num_columns(&self) -> usize {
        self.num_columns
    }
    /// # Panics
    /// If there is no such column.
    pub fn column(&self, j: usize) -> &[T] {
        assert!(j < self.num_columns, "there are {} columns and no column {j}", self.num_columns);
        &self.data[j * self.num_rows..(j + 1) * self.num_rows]
    }
    /// # Panics
    /// If there is no such row.
    pub fn row(&self, i: usize) -> impl Iterator<Item = &T> + '_ {
        assert!(i < self.num_rows, "there are {} rows and no row {i}", self.num_rows);
        self.data[i.min(self.data.len())..].iter().step_by(self.num_rows)
    }
    /// All elements, column by column
    pub fn as_slice(&self) -> &[T] {
        &self.data
    }
    /// All elements, column by column
    pub fn into_vec(self) -> Vec<T> {
        self.data
    }
}

/// `matrix[(row, column)]`
impl<T> Index<(usize, usize)> for Matrix<T> {
    type Output = T;
    fn index(&self, (i, j): (usize, usize)) -> &T {
        &self.column(j)[i]
    }
}

#[cfg(feature = "ndarray")]
impl<T> From<Matrix<T>> for ndarray::Array2<T> {
    /// Takes the elements over without copying them.
    fn from(m: Matrix<T>) -> Self {
        use ndarray::ShapeBuilder;
        ndarray::Array2::from_shape_vec((m.num_rows, m.num_columns).f(), m.data).expect("the shape of a matrix")
    }
}

/// Sums or means of the rows or the columns of a matrix, as R's bartMachine computes them (the engine's reduction): plain sums in index order,
/// a mean divided once by its count, so that they equal R's bit for bit. With `skip_nan`, NaN values are left out of the sum and the count; a
/// row or column without any number then gives NaN.
///
/// ```
/// use bartmachine::{reduce, Matrix, Over};
/// let x = Matrix::from_columns(2, 2, vec![1.0, f64::NAN, 3.0, 5.0]);
/// assert_eq!(reduce(&x, Over::Columns, true, true)?, [1.0, 4.0]);
/// assert_eq!(reduce(&x, Over::Rows, false, false)?[0], 4.0);
/// # Ok::<(), bartmachine::Error>(())
/// ```
pub fn reduce(x: &Matrix<f64>, over: Over, mean: bool, skip_nan: bool) -> crate::Result<Vec<f64>> {
    reduce_slice(x.as_slice(), x.num_rows(), x.num_columns(), over, mean, skip_nan)
}

/// The mean of numbers, as R's bartMachine computes it: [`reduce`] of a vector
pub fn mean(values: &[f64]) -> f64 {
    reduce_slice(values, values.len(), 1, Over::Columns, true, false).map_or(f64::NAN, |m| m[0])
}

/// What [`reduce`] reduces
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Over {
    /// a number per row
    Rows,
    /// a number per column
    Columns,
}

pub(crate) fn reduce_slice(x: &[f64], n: usize, m: usize, over: Over, mean: bool, skip_nan: bool) -> crate::Result<Vec<f64>> {
    use crate::engine::{check, int};
    let (rows, columns) = (int("the number of rows", n)?, int("the number of columns", m)?);
    if Some(x.len()) != n.checked_mul(m) {
        return Err(crate::Error::Invalid("the matrix must have rows x columns numbers".into()));
    }
    let mut out = vec![0.0; if over == Over::Rows { n } else { m }];
    check(unsafe {
        bartmachine_sys::bart_reduce(x.as_ptr(), rows, columns, i32::from(over == Over::Rows), i32::from(mean), i32::from(skip_nan), out.as_mut_ptr())
    })?;
    Ok(out)
}
