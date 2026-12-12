//! Error types, mirroring `NGLess/NGLess/NGError.hs`.

use std::fmt;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NgErrorType {
    /// A bug in NGLess itself.
    ShouldNotOccur,
    /// A bug in the user's script.
    ScriptError,
    /// Bad input data.
    DataError,
    /// An IO/system failure.
    SystemError,
    /// A generic error.
    GenericError,
    /// Exit without an error status.
    NoErrorExit,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NgError {
    pub kind: NgErrorType,
    pub message: String,
}

impl NgError {
    pub fn new(kind: NgErrorType, message: impl Into<String>) -> Self {
        NgError {
            kind,
            message: message.into(),
        }
    }
    pub fn script(message: impl Into<String>) -> Self {
        NgError::new(NgErrorType::ScriptError, message)
    }
    pub fn should_not_occur(message: impl Into<String>) -> Self {
        NgError::new(NgErrorType::ShouldNotOccur, message)
    }
}

impl fmt::Display for NgError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.message)
    }
}

impl std::error::Error for NgError {}

pub type NgResult<T> = Result<T, NgError>;

/// How a child process ended, for an error message: `exit code 1`, or `killed by signal 9
/// (SIGKILL)` with a hint for the common causes.
pub fn describe_exit(status: &std::process::ExitStatus) -> String {
    if let Some(code) = status.code() {
        return format!("exit code {code}");
    }
    #[cfg(unix)]
    {
        use std::os::unix::process::ExitStatusExt;
        if let Some(sig) = status.signal() {
            let name = match sig {
                6 => " (SIGABRT)",
                9 => " (SIGKILL; this often means that it ran out of memory)",
                11 => " (SIGSEGV; the program crashed)",
                15 => " (SIGTERM)",
                _ => "",
            };
            return format!("killed by signal {sig}{name}");
        }
    }
    "unknown exit status".to_string()
}

#[cfg(test)]
mod tests {
    #[cfg(unix)]
    #[test]
    fn describe_exit_status() {
        use std::os::unix::process::ExitStatusExt;
        use std::process::ExitStatus;
        assert_eq!(
            super::describe_exit(&ExitStatus::from_raw(1 << 8)),
            "exit code 1"
        );
        assert!(super::describe_exit(&ExitStatus::from_raw(9)).starts_with("killed by signal 9"));
    }
}
