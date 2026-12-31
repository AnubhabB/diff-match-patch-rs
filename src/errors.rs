use std::fmt;

#[derive(Debug)]
pub enum Error {
    InvalidInput,
    Utf8Error,
    HtmlWithError(String),
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Error::InvalidInput => write!(f, "invalid input"),
            Error::Utf8Error => write!(f, "invalid utf-8"),
            Error::HtmlWithError(html) => write!(f, "html error: {html}"),
        }
    }
}

impl std::error::Error for Error {}
