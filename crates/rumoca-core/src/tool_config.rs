//! Filesystem-neutral ownership shared by source tools' configuration loaders.

use std::error::Error;
use std::fmt;
use std::io;
use std::path::{Path, PathBuf};

/// The common read/parse failure shape for one tool-owned config schema.
#[derive(Debug)]
pub enum ToolConfigError<ParseError> {
    /// The selected configuration file could not be read.
    ReadError(io::Error),
    /// The selected configuration file did not decode as the tool's schema.
    ParseError(ParseError),
}

impl<ParseError: fmt::Display> fmt::Display for ToolConfigError<ParseError> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::ReadError(error) => write!(formatter, "failed to read config file: {error}"),
            Self::ParseError(error) => write!(formatter, "failed to parse config file: {error}"),
        }
    }
}

impl<ParseError> Error for ToolConfigError<ParseError>
where
    ParseError: Error + 'static,
{
    fn source(&self) -> Option<&(dyn Error + 'static)> {
        match self {
            Self::ReadError(error) => Some(error),
            Self::ParseError(error) => Some(error),
        }
    }
}

impl<ParseError> From<io::Error> for ToolConfigError<ParseError> {
    fn from(error: io::Error) -> Self {
        Self::ReadError(error)
    }
}

/// Find the nearest ancestor file whose name appears in caller priority order.
/// The project path is absolute before walking; a relative filename therefore
/// sees exactly the same configuration as its absolute form. Resolve symlinks
/// in the starting directory, as the compiler does for on-disk source roots.
pub fn find_nearest_named_config(start_dir: &Path, names: &[&str]) -> io::Result<Option<PathBuf>> {
    let start = if start_dir.as_os_str().is_empty() {
        Path::new(".")
    } else {
        start_dir
    };
    let mut current = match std::fs::canonicalize(start) {
        Ok(path) => path,
        Err(error) if error.kind() == io::ErrorKind::NotFound => std::path::absolute(start)?,
        Err(error) => return Err(error),
    };
    loop {
        for name in names {
            let candidate = current.join(name);
            match std::fs::metadata(&candidate) {
                Ok(metadata) if metadata.is_file() => return Ok(Some(candidate)),
                Ok(_) => {
                    return Err(io::Error::new(
                        io::ErrorKind::InvalidInput,
                        format!("configuration path is not a file: {}", candidate.display()),
                    ));
                }
                Err(error) if error.kind() == io::ErrorKind::NotFound => {}
                Err(error) => return Err(error),
            }
        }
        if !current.pop() {
            return Ok(None);
        }
    }
}
