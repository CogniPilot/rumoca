//! Stable Solve-lowering diagnostic codes.

/// A checked DAE expression has semantics not yet representable in Solve IR.
pub const EL001_UNSUPPORTED_EXPRESSION: &str = "EL001";
/// A checked DAE cannot be lowered to a computable Solve problem or a Solve
/// constructor contract was violated.
pub const EL005_INVALID_SOLVE_CONTRACT: &str = "EL005";
/// Solve lowering stopped before a compile-time resource budget (register
/// file) was exceeded; the diagnostic names the owner and the count.
pub const EL006_SOLVE_RESOURCE_BUDGET: &str = "EL006";
/// A checked GALEC Algorithm Code construct is not yet refined into Solve IR,
/// or a block variable is stored outside the methods its lifecycle allows.
pub const EL007_UNSUPPORTED_ALGORITHM_CODE: &str = "EL007";
/// The root class is declared `partial` (MLS §4.6): a partial class compiles but
/// is not a simulation model, so Solve lowering refuses it.
pub const EL008_PARTIAL_ROOT_CLASS: &str = "EL008";
/// A `when`/`elsewhen` mixes a branch a `sample()` schedule activates with
/// one none does: lowered as before, and its sampled branch reads values
/// updated at a tick as they were before it (MLS §8.6).
pub const WL001_MIXED_CLOCK_WHEN: &str = "WL001";
