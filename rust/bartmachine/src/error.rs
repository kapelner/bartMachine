use std::fmt;

/// Why a call failed
#[derive(Debug)]
#[non_exhaustive]
pub enum Error {
    /// An argument is wrong, such as an option out of its range, or data without a column of the training data
    Invalid(String),
    /// Something else went wrong in the engine, such as a lack of memory
    Failed(String),
    /// The progress function or a [`Stop`](crate::Stop) asked to stop
    Interrupted,
    /// A model could not be read from a file or written to one
    Io(std::io::Error),
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Error::Invalid(message) | Error::Failed(message) => f.write_str(message),
            Error::Interrupted => f.write_str("interrupted"),
            Error::Io(e) => write!(f, "the file of the model: {e}"),
        }
    }
}

impl std::error::Error for Error {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Error::Io(e) => Some(e),
            _ => None,
        }
    }
}

impl From<std::io::Error> for Error {
    fn from(e: std::io::Error) -> Self {
        Error::Io(e)
    }
}

pub type Result<T> = std::result::Result<T, Error>;

pub(crate) fn invalid<T>(message: impl Into<String>) -> Result<T> {
    Err(Error::Invalid(message.into()))
}
