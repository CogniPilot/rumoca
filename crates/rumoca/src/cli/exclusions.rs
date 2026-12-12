//! Argument exclusion lists shared by an owning flag and the flags that
//! require it.
//!
//! clap drops an argument's `requires = OWNER` when OWNER conflicts with an
//! argument that is present, so a dependent flag would be accepted and never
//! read. Each owner's conflicts are therefore one list that the owner and
//! every flag requiring it declare.

/// Batch-only arguments: `--serve-stdio` and its `--input` values refuse each.
pub(super) const SERVE_STDIO_EXCLUDES: [&str; 3] = ["inspect", "output", "config"];
/// What `sim --inspect` and its inspection flags refuse.
pub(super) const SIM_INSPECT_EXCLUDES: [&str; 1] = ["serve_stdio"];
/// What `compile --target` and its target-only flags refuse.
pub(super) const COMPILE_TARGET_EXCLUDES: [&str; 3] = ["emit", "emit_standard_modelica", "inspect"];
/// What `compile --inspect` and its inspection flags refuse.
pub(super) const COMPILE_INSPECT_EXCLUDES: [&str; 3] = ["emit", "target", "emit_standard_modelica"];
