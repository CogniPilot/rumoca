use thiserror::Error;

#[derive(Debug, Error)]
pub enum CudaError {
    #[error("CUDA tool not found ({tool}): {source}")]
    ToolNotFound {
        tool: &'static str,
        source: std::io::Error,
    },
    #[error("{tool} failed (exit {code}):\n{stderr}")]
    ToolFailed {
        tool: &'static str,
        code: i32,
        stderr: String,
    },
    #[error("CUDA symbol not found: {0}")]
    MissingSymbol(String),
    #[error("{operation} invalid input: {message}")]
    InvalidInput {
        operation: &'static str,
        message: String,
    },
}
