//! Common types for the Rumoca compiler.
//!
//! This crate provides shared types used across compiler phases.
//!
//! # Error Infrastructure
//!
//! This crate provides common error infrastructure for compiler phases:
//!
//! - [`Span`] - Source-identified spans retained by phase errors
//! - [`BoxedResult`] - Type alias for `Result<T, Box<E>>` pattern
//! - [`error_constructor!`] - Macro for generating error constructors
//!
//! ## Example Usage
//!
//! ```ignore
//! use rumoca_core::{BoxedResult, Span, error_constructor};
//!
//! pub type FlattenResult<T> = BoxedResult<T, FlattenError>;
//!
//! #[derive(Debug, Clone, Error, Diagnostic)]
//! pub enum FlattenError {
//!     #[error("undefined variable: {name}")]
//!     #[diagnostic(code(rumoca::flatten::EF001))]
//!     UndefinedVariable { name: String, span: Span },
//! }
//!
//! impl FlattenError {
//!     error_constructor!(undefined_variable, UndefinedVariable { name: String });
//! }
//! ```

use indexmap::IndexSet;
use miette::{Diagnostic as MietteDiagnostic, LabeledSpan, NamedSource, Severity};
use rendered_path::Boundary;
use serde::{Deserialize, Serialize};
use std::path::PathBuf;

// IR vocabulary and foundation primitives (DefId, Span, Expression, ...).
// Previously lived in `rumoca-ir-core`; merged here per SPEC_0029 §3a.
pub mod artifact_build;
pub mod browser_profile;
mod clock_lattice;
mod component_occurrence;
pub mod dependency_graph;
mod effective_type;
mod enumeration_declaration;
mod expression_rewriter;
mod expression_visitor;
pub mod foreign_read;
mod generated_function_locals;
pub mod initialization_input;
mod ir_primitives;
pub mod linear_solve;
mod modelica_builtins;
pub mod native_body;
pub mod real_math;
mod rendered_path;
pub mod resource_roots;
pub mod scenario_config;
pub mod simulation_terminal;
mod source_map;
mod start_confidence;
mod statement_rewriter;
mod structured_domain;
mod subscript;
pub mod table_runtime;
pub mod text_position;
pub mod tool_config;
pub use clock_lattice::{
    ClockLattice, ClockLatticeError, ClockLatticeErrorKind, ClockPhaseAnchor, ClockRational,
    PeriodicClockSchedule,
};
pub use component_occurrence::{ClassEquation, ComponentOccurrence};
pub use dependency_graph::{DependencyGraphError, DependencyScc, dependency_first_sccs};
pub use effective_type::{EffectiveType, EffectiveTypeError};
pub use enumeration_declaration::EnumerationDeclaration;
pub use expression_rewriter::{ExpressionRewriter, FallibleExpressionRewriter};
pub use expression_visitor::{ExpressionScope, ExpressionVisitor, FallibleExpressionVisitor};
pub use generated_function_locals::{
    GeneratedBooleanLocal, GeneratedFunctionLocalCatalog, GeneratedFunctionLocalKey,
    GeneratedFunctionLocals, GeneratedLocalError,
};
pub use ir_primitives::*;
pub use modelica_builtins::*;
pub use source_map::{SourceMap, placeholder_source_name, source_id_for_name};
pub use start_confidence::{StartConfidence, StartOrigin};
pub use statement_rewriter::{FallibleStatementRewriter, StatementRewriter};
pub use structured_domain::{
    AffineForm, ArrayAccess, ComprehensionScalarView, ComprehensionTemplate, IndexAxis, IndexBox,
    IndexUnion, IntegerInterval, Progression, RealInterval, RegularForFamily, SetAnswer,
    StructuredIndexBinder, StructuredIndexDomain, StructuredIndexDomainError, checked_product,
    flatten_coordinates, image, row_major_coordinates, row_major_strides,
    scalar_component_display_name, scalar_component_name, solve_point,
};
pub use subscript::Subscript;

/// Relative tolerance used by the scheduler and lowered clock-tick predicates.
///
/// Both compare the scheduled instant and the event time in seconds using
/// `tol * (1 + scale)`, capped by `sqrt(EPSILON) * scale` where `scale` is
/// the larger magnitude. The cap distinguishes ticks near the time origin.
pub const SCHEDULE_TIME_RELATIVE_TOLERANCE: f64 = 1.0e-12;

/// Return the canonical name for source temporal function-call operators that
/// must be lowered before DAE/Solve exits.
pub fn source_temporal_function_name(name: &str) -> Option<&'static str> {
    match name {
        "pre" => Some("pre"),
        "edge" => Some("edge"),
        "change" => Some("change"),
        "sample" => Some("sample"),
        "previous" => Some("previous"),
        "reinit" => Some("reinit"),
        _ => None,
    }
}

/// Return the canonical name for any source-level temporal or synchronous
/// function-call operator forbidden in solver-facing DAE expressions.
///
/// Callers with a structured [`Reference`] should pass `reference.last_segment()`;
/// this exact-name table is the shared vocabulary owner and does not recover
/// hierarchy from rendered strings.
/// Return the canonical name for source temporal function-call operators after
/// removing a qualified package prefix.
pub fn source_temporal_function_short_name(name: &str) -> Option<&'static str> {
    source_temporal_function_name(top_level_last_segment(name))
}

/// Return the canonical name for source-level runtime flow actions.
pub fn runtime_flow_action_function_name(name: &str) -> Option<&'static str> {
    match name {
        "assert" => Some("assert"),
        "terminate" => Some("terminate"),
        "reinit" => Some("reinit"),
        _ => None,
    }
}

/// Return the canonical runtime flow action name after removing a qualified
/// package prefix.
pub fn runtime_flow_action_function_short_name(name: &str) -> Option<&'static str> {
    runtime_flow_action_function_name(top_level_last_segment(name))
}

/// Return the canonical name for typed source temporal or synchronous
/// intrinsics that must be lowered before DAE/Solve exits.
pub fn source_dae_forbidden_builtin_name(function: BuiltinFunction) -> Option<&'static str> {
    match function {
        BuiltinFunction::Pre => Some("pre"),
        BuiltinFunction::Edge => Some("edge"),
        BuiltinFunction::Change => Some("change"),
        BuiltinFunction::Sample => Some("sample"),
        BuiltinFunction::Reinit => Some("reinit"),
        BuiltinFunction::Clock => Some("Clock"),
        BuiltinFunction::Hold => Some("hold"),
        BuiltinFunction::Previous => Some("previous"),
        BuiltinFunction::Interval => Some("interval"),
        BuiltinFunction::FirstTick => Some("firstTick"),
        BuiltinFunction::SubSample => Some("subSample"),
        BuiltinFunction::SuperSample => Some("superSample"),
        BuiltinFunction::ShiftSample => Some("shiftSample"),
        BuiltinFunction::BackSample => Some("backSample"),
        BuiltinFunction::NoClock => Some("noClock"),
        _ => None,
    }
}

pub mod eval_lookup;
pub use eval_lookup::EvalLookup;
pub mod enum_compare;
pub use enum_compare::{enum_values_compare, enum_values_equal};
pub mod integer_binary;
pub use integer_binary::{
    IntegerBinaryOperator, eval_ast_integer_binary, eval_integer_binary,
    integer_within_binary64_exact_range,
};
pub mod integer_division;
pub use integer_division::{
    eval_integer_div_builtin, eval_integer_mod_builtin, eval_integer_rem_builtin,
    eval_integer_slash,
};
pub mod timing;
pub use timing::{
    OptionalTimer, maybe_elapsed_duration, maybe_elapsed_ms, maybe_elapsed_seconds,
    maybe_start_timer, maybe_start_timer_if,
};

/// Resolve the workspace root from a crate manifest directory.
///
/// For crates under `<workspace>/crates/*`, this returns `<workspace>`.
pub fn workspace_root_from_manifest_dir(manifest_dir: &str) -> PathBuf {
    PathBuf::from(manifest_dir).join("../..")
}

/// Resolve the MSL cache directory: `<workspace>/target/msl`.
pub fn msl_cache_dir_from_manifest(manifest_dir: &str) -> PathBuf {
    workspace_root_from_manifest_dir(manifest_dir).join("target/msl")
}

/// The pinned Modelica Standard Library a test compiles against:
/// `<workspace>/target/msl/ModelicaStandardLibrary-4.1.0`.
///
/// # Panics
///
/// When the library is missing or incomplete. A test that needs it fails
/// there, naming the file, instead of passing without checking anything.
#[track_caller]
pub fn required_msl_root(manifest_dir: &str) -> PathBuf {
    let root = msl_cache_dir_from_manifest(manifest_dir).join("ModelicaStandardLibrary-4.1.0");
    for file in ["Complex.mo", "Modelica 4.1.0/package.mo"] {
        let path = root.join(file);
        assert!(
            path.is_file(),
            "required library file {} is missing; run cargo xtask repo modelica-deps ensure",
            path.display()
        );
    }
    root
}

/// Every solver a user may name, in the spelling reports and errors use.
///
/// This is the whole set. A solver that cannot run today carries no name here:
/// a surface that still offered one would be advertising a method the tree
/// cannot deliver, and the caller would have no way to tell the difference
/// until the run silently used another one.
pub const SOLVER_NAMES: [&str; 5] = ["auto", "bdf", "rk-like", "velimplicit", "fixed-step"];

/// A solver name that is not one this tree can run.
///
/// Reported rather than absorbed. The alternative — dropping an unrecognized
/// name and keeping whatever solver was already in effect — is a silent
/// downgrade: the caller asked for one integrator and a different one ran, with
/// nothing in the output saying so.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnknownSolverName {
    pub requested: String,
}

impl std::fmt::Display for UnknownSolverName {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "unknown solver '{}'; valid solvers are: {}",
            self.requested,
            SOLVER_NAMES.join(", ")
        )
    }
}

impl std::error::Error for UnknownSolverName {}

/// Canonicalize a user-supplied solver name, or say it is not one we run.
///
/// Matching ignores case and `-` / `_` / space, so `RK_Like` and `rk-like` are
/// the same request; the returned spelling is always the canonical one from
/// [`SOLVER_NAMES`], so a name recorded downstream is comparable by equality.
///
/// Every surface that accepts a solver as free text — scenario configs, the
/// editor preset, `experiment(Solver=...)` — resolves through this, so an
/// unrunnable name is reported the same way everywhere instead of being
/// rejected on one route and quietly ignored on another.
pub fn canonical_solver_name(raw: &str) -> Result<&'static str, UnknownSolverName> {
    let trimmed = raw.trim();
    let normalized = trimmed.to_ascii_lowercase().replace(['-', '_', ' '], "");
    SOLVER_NAMES
        .into_iter()
        .find(|name| name.replace(['-', '_', ' '], "") == normalized)
        .ok_or_else(|| UnknownSolverName {
            requested: trimmed.to_string(),
        })
}

#[cfg(test)]
mod required_library_tests {
    #[test]
    #[should_panic(expected = "run cargo xtask repo modelica-deps ensure")]
    fn a_missing_library_fails_the_test_that_needs_it() {
        super::required_msl_root("no-such-workspace/crates/none");
    }
}

#[cfg(test)]
mod solver_name_tests {
    use super::{SOLVER_NAMES, canonical_solver_name};

    #[test]
    fn spelling_variants_resolve_to_the_canonical_name() {
        for (raw, canonical) in [
            ("auto", "auto"),
            ("  AUTO ", "auto"),
            ("bdf", "bdf"),
            ("BDF", "bdf"),
            ("rk-like", "rk-like"),
            ("RK_Like", "rk-like"),
            ("rk like", "rk-like"),
            ("velimplicit", "velimplicit"),
            ("Vel_Implicit", "velimplicit"),
            ("fixed-step", "fixed-step"),
            ("Fixed_Step", "fixed-step"),
            ("fixed step", "fixed-step"),
            ("FixedStep", "fixed-step"),
        ] {
            assert_eq!(canonical_solver_name(raw), Ok(canonical));
        }
    }

    /// A name we cannot run is reported, never silently replaced by whichever
    /// solver happened to be in effect.
    #[test]
    fn an_unrunnable_name_is_reported_with_the_valid_set() {
        for raw in ["esdirk34", "trbdf2", "dassl", "cvode", ""] {
            let error = canonical_solver_name(raw)
                .expect_err("only the names this tree can run may resolve");
            let rendered = error.to_string();
            assert!(rendered.contains("unknown solver"), "{rendered}");
            for name in SOLVER_NAMES {
                assert!(
                    rendered.contains(name),
                    "the report must list every valid solver; missing {name}: {rendered}"
                );
            }
        }
    }
}

/// Split a dotted path while preserving quoted identifiers and bracket expressions.
///
/// For `bus[data.medium].pin.v`, returns `["bus[data.medium]", "pin", "v"]`.
pub fn split_path_with_indices(path: &str) -> Vec<&str> {
    let mut parts = Vec::with_capacity(4);
    visit_top_level_path_segments(path, |segment| parts.push(segment));
    parts
}

/// Visit non-empty path segments, preserving quoted identifiers and bracket expressions.
pub fn visit_top_level_path_segments<'a>(path: &'a str, mut visit: impl FnMut(&'a str)) {
    for segment in rendered_path::segments(path) {
        if !segment.is_empty() {
            visit(segment);
        }
    }
}

/// Return the byte index of the last top-level `.` in `path`.
///
/// Dots inside quoted identifiers and subscript expressions are ignored.
pub fn find_last_top_level_dot(path: &str) -> Option<usize> {
    // Ordinary leaves only require scanning the final segment. A closing
    // delimiter needs the forward scan to account for escapes and nesting.
    for (idx, byte) in path.bytes().enumerate().rev() {
        match byte {
            b'.' => return Some(idx),
            b']' | b'\'' | b'"' => return rendered_path::dots(path).last(),
            _ => {}
        }
    }
    None
}

/// Return the byte index of the first top-level `.` in `path`.
pub fn find_first_top_level_dot(path: &str) -> Option<usize> {
    rendered_path::dots(path).next()
}

/// True when `path` has at least one top-level `.`.
pub fn has_top_level_dot(path: &str) -> bool {
    find_last_top_level_dot(path).is_some()
}

/// Return the final top-level segment of `path`.
pub fn top_level_last_segment(path: &str) -> &str {
    find_last_top_level_dot(path)
        .map(|dot_idx| &path[dot_idx + 1..])
        .unwrap_or(path)
}

/// Return the parent scope prefix of `path` (before the last top-level `.`).
pub fn parent_scope(path: &str) -> Option<&str> {
    find_last_top_level_dot(path).map(|dot_idx| &path[..dot_idx])
}

/// Lexical form of a plain identifier in generated Modelica source.
/// Parsing still determines whether a word is reserved in context.
pub fn is_plain_identifier(name: &str) -> bool {
    name.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_')
        && name.bytes().all(|c| c.is_ascii_alphanumeric() || c == b'_')
}

/// A nonempty path of plain identifiers, as accepted by source generators.
pub fn is_plain_class_path(mut path: &str) -> bool {
    while let Some((head, rest)) = split_first_top_level(path) {
        if !is_plain_identifier(head) {
            return false;
        }
        path = rest;
    }
    is_plain_identifier(path)
}

/// Split `path` at the first top-level `.`.
pub fn split_first_top_level(path: &str) -> Option<(&str, &str)> {
    find_first_top_level_dot(path).map(|dot_idx| (&path[..dot_idx], &path[dot_idx + 1..]))
}

/// Split `path` at the last top-level `.`.
pub fn split_last_top_level(path: &str) -> Option<(&str, &str)> {
    find_last_top_level_dot(path).map(|dot_idx| (&path[..dot_idx], &path[dot_idx + 1..]))
}

/// Visit top-level dotted split points from right to left and return the first
/// value produced by `f`.
///
/// For `a.b.c`, calls `f("a.b", "c")` and then `f("a", "b.c")`.
/// Dots inside bracketed subscripts are ignored.
pub fn find_map_top_level_splits_rev<'a, T>(
    path: &'a str,
    mut f: impl FnMut(&'a str, &'a str) -> Option<T>,
) -> Option<T> {
    let mut end = path.len();
    while let Some(dot_idx) = find_last_top_level_dot(&path[..end]) {
        let base = &path[..dot_idx];
        let suffix = &path[dot_idx + 1..];
        if let Some(value) = f(base, suffix) {
            return Some(value);
        }
        end = dot_idx;
    }
    None
}

/// Return true when `candidate` ends with `suffix` at whole top-level path
/// segment boundaries.
///
/// The suffix may be supplied with or without a leading top-level dot. Dots
/// inside bracketed subscripts are ignored when segmenting either path.
pub fn top_level_path_ends_with(candidate: &str, suffix: &str) -> bool {
    let suffix = suffix.strip_prefix('.').unwrap_or(suffix);
    if suffix.is_empty() {
        return false;
    }
    let mut candidate_end = candidate.len();
    let mut suffix_end = suffix.len();
    loop {
        match (
            previous_top_level_path_segment(candidate, &mut candidate_end),
            previous_top_level_path_segment(suffix, &mut suffix_end),
        ) {
            (_, None) => return true,
            (Some(candidate_part), Some(suffix_part)) if candidate_part == suffix_part => {}
            _ => return false,
        }
    }
}

fn previous_top_level_path_segment<'a>(path: &'a str, end: &mut usize) -> Option<&'a str> {
    while *end > 0 {
        let segment_end = *end;
        let Some(dot_idx) = find_last_top_level_dot(&path[..segment_end]) else {
            *end = 0;
            return (segment_end > 0).then_some(&path[..segment_end]);
        };
        *end = dot_idx;
        if dot_idx + 1 < segment_end {
            return Some(&path[dot_idx + 1..segment_end]);
        }
    }
    None
}

/// Return true when two qualified type names refer to the same leaf type.
///
/// This is a compatibility helper for phase boundaries that still carry type
/// names as strings. It requires whole top-level path segment matches, so
/// `A.B.Record` matches `Record`, but `MyRecord` does not match `Record`.
pub fn qualified_type_name_matches(candidate: &str, expected: &str) -> bool {
    top_level_path_ends_with(candidate, expected)
}

/// Strip array indexing from one path segment.
///
/// Examples:
/// - `resistor[1]` -> `resistor`
/// - `p` -> `p`
pub fn strip_array_index(segment: &str) -> &str {
    let mut base = segment;
    while let Some((next_base, _subscript)) = split_trailing_subscript_suffix(base) {
        base = next_base;
    }
    base
}

/// Return the first top-level path segment with array indices removed.
pub fn first_path_segment_without_index(path: &str) -> Option<&str> {
    rendered_top_level_segment(path).map(strip_array_index)
}

/// Return the top-level segment of an already-rendered path, preserving any
/// index expression.
///
/// For `bus[data.medium].pin.v`, returns `bus[data.medium]`.
pub fn rendered_top_level_segment(path: &str) -> Option<&str> {
    for boundary in rendered_path::boundaries(path) {
        match boundary {
            Boundary::Dot(idx) => return Some(&path[..idx]),
            Boundary::Unmatched(_) => return None,
            Boundary::Subscript { .. } => {}
        }
    }
    (!path.is_empty()).then_some(path)
}

/// Strip array indexing from a top-level path segment.
///
/// For `plug[1]` returns `plug`.
pub fn normalize_top_level_segment(segment: &str) -> &str {
    strip_array_index(segment)
}

/// Strip all bracketed subscript groups from a path while preserving dots and identifiers.
///
/// Examples:
/// - `pc[2*i-1].i` -> `pc.i`
/// - `pin_n[1].v` -> `pin_n.v`
/// - `R[1].w` -> `R.w`
pub fn strip_all_subscripts(path: &str) -> String {
    let mut out = String::with_capacity(path.len());
    let mut from = 0;
    for boundary in rendered_path::boundaries(path) {
        let (start, end) = match boundary {
            Boundary::Dot(_) => continue,
            Boundary::Subscript { start, end } => (start, end),
            Boundary::Unmatched(i) if path.as_bytes()[i] == b'[' => (i, path.len() - 1),
            Boundary::Unmatched(i) => (i, i),
        };
        out.push_str(&path[from..start]);
        from = end + 1;
    }
    out.push_str(&path[from..]);
    out
}

/// Normalize top-level names by stripping array indexing from each entry.
pub fn normalized_top_level_names<'a>(names: impl Iterator<Item = &'a String>) -> IndexSet<String> {
    names
        .map(|name| normalize_top_level_segment(name).to_string())
        .collect()
}

/// Strip the last top-level array subscript group from a variable name.
pub fn strip_subscript(name: &str) -> Option<VarName> {
    let s = name;
    let (start, end) = last_top_level_subscript_span(s)?;
    let mut out = String::with_capacity(s.len());
    out.push_str(&s[..start]);
    out.push_str(&s[end + 1..]);
    Some(VarName::new(out))
}

/// Build a fallback chain by repeatedly stripping one top-level subscript group.
pub fn subscript_fallback_chain(name: &str) -> Vec<VarName> {
    let mut chain = Vec::new();
    let mut current = VarName::new(name);

    while let Some(stripped) = strip_subscript(current.as_str()) {
        if stripped == current {
            break;
        }
        chain.push(stripped.clone());
        current = stripped;
    }

    chain
}

/// Return the byte-span of the last top-level `[ ... ]` group in a name.
pub fn last_top_level_subscript_span(name: &str) -> Option<(usize, usize)> {
    let mut last = None;
    for boundary in rendered_path::boundaries(name) {
        match boundary {
            Boundary::Subscript { start, end } => last = Some((start, end)),
            Boundary::Dot(_) => {}
            Boundary::Unmatched(_) => return None,
        }
    }
    last
}

/// Convert an IR source span to miette's SourceSpan for error reporting.
///
/// This is used by phase-specific error types to create miette diagnostics
/// without making `rumoca-ir-core` depend on `miette`.
pub fn span_to_source_span(span: Span) -> SourceSpan {
    let start = span.start.0;
    let len = span.end.0.saturating_sub(span.start.0);
    (start, len).into()
}

impl From<Span> for SourceSpan {
    fn from(span: Span) -> Self {
        span_to_source_span(span)
    }
}

/// Built-in types that can be extended (MLS §4.9, §16).
///
/// - `Real`, `Integer`, `Boolean`, `String` - Core numeric and logic types (MLS §4.9)
/// - `ExternalObject` - Base for external object types (MLS §12.9.7)
/// - `Clock` - Synchronous clock type (MLS §16)
/// - `StateSelect` - Enumeration for state selection hints (MLS §4.4.4.2)
/// - `AssertionLevel` - Enumeration for assertion levels (MLS §8.3.7)
pub const BUILTIN_TYPES: &[&str] = &[
    "Real",
    "Integer",
    "Boolean",
    "String",
    "ExternalObject",
    "Clock",
    // Built-in enumerations (MLS §4.4.4.2, §8.3.7)
    "StateSelect",
    "AssertionLevel",
];

/// Built-in functions (MLS §3.7).
///
/// These are predefined operators and functions available in all scopes.
pub const BUILTIN_FUNCTIONS: &[&str] = &[
    // Classes that act like functions (MLS §4.9)
    "Real",
    "Integer",
    "Boolean",
    "String",
    "Clock",
    // Event/state functions (MLS §3.7.3)
    "der",
    "pre",
    "previous",
    "edge",
    "change",
    "initial",
    "terminal",
    "sample",
    "hold",
    "subSample",
    "superSample",
    "shiftSample",
    "backSample",
    "noClock",
    "firstTick",
    "interval",
    "smooth",
    "delay",
    "cardinality",
    "homotopy",
    "semiLinear",
    "inStream",
    "actualStream",
    "getInstanceName",
    "spatialDistribution",
    "reinit",
    "assert",
    "terminate",
    // Math functions (MLS §3.7.1)
    "abs",
    "sign",
    "sqrt",
    "sin",
    "cos",
    "tan",
    "asin",
    "acos",
    "atan",
    "atan2",
    "sinh",
    "cosh",
    "tanh",
    "exp",
    "log",
    "log10",
    "floor",
    "ceil",
    "mod",
    "rem",
    "div",
    "integer",
    // Array functions (MLS §10.3)
    "size",
    "ndims",
    "scalar",
    "vector",
    "matrix",
    "transpose",
    "outerProduct",
    "symmetric",
    "cross",
    "skew",
    "identity",
    "diagonal",
    "zeros",
    "ones",
    "fill",
    "linspace",
    "min",
    "max",
    "sum",
    "product",
    "cat",
    "array",
    // Special (MLS §3.7.4)
    "noEvent",
    "connect",
    // MLS §12.3 purity wrapper; see [`PURITY_WRAPPER`].
    PURITY_WRAPPER,
];

/// MLS 3.7 §12.3 purity wrapper: `pure(impureFunction(…))`.
///
/// `pure` is a keyword, so this name can never be shadowed by a declaration.
/// The wrapper "only by-passes the purity checking of the callee
/// impureFunction; the argument expressions of the function call are not
/// affected", so it carries no value of its own: the purity checks skip the
/// callee it wraps, the type checker gives it the type of what it wraps, and
/// lowering erases it.
pub const PURITY_WRAPPER: &str = "pure";

/// Built-in variables/constants available in all scopes.
///
/// `Connections` is a built-in namespace used by overconstrained connector
/// operators (MLS §9.4), e.g. `Connections.root(...)`.
pub const BUILTIN_VARIABLES: &[&str] = &["time", "Connections"];

/// Check if a type name is a built-in primitive type.
pub fn is_builtin_type(name: &str) -> bool {
    matches!(
        name,
        "Real"
            | "Integer"
            | "Boolean"
            | "String"
            | "ExternalObject"
            | "Clock"
            | "StateSelect"
            | "AssertionLevel"
    )
}

/// Check if a name is a built-in function.
pub fn is_builtin_function(name: &str) -> bool {
    matches!(
        name,
        "Real"
            | "Integer"
            | "Boolean"
            | "String"
            | "Clock"
            | "der"
            | "pre"
            | "previous"
            | "edge"
            | "change"
            | "initial"
            | "terminal"
            | "sample"
            | "hold"
            | "subSample"
            | "superSample"
            | "shiftSample"
            | "backSample"
            | "noClock"
            | "firstTick"
            | "interval"
            | "smooth"
            | "delay"
            | "cardinality"
            | "homotopy"
            | "semiLinear"
            | "inStream"
            | "actualStream"
            | "getInstanceName"
            | "spatialDistribution"
            | "reinit"
            | "assert"
            | "terminate"
            | "abs"
            | "sign"
            | "sqrt"
            | "sin"
            | "cos"
            | "tan"
            | "asin"
            | "acos"
            | "atan"
            | "atan2"
            | "sinh"
            | "cosh"
            | "tanh"
            | "exp"
            | "log"
            | "log10"
            | "floor"
            | "ceil"
            | "mod"
            | "rem"
            | "div"
            | "integer"
            | "size"
            | "ndims"
            | "scalar"
            | "vector"
            | "matrix"
            | "transpose"
            | "outerProduct"
            | "symmetric"
            | "cross"
            | "skew"
            | "identity"
            | "diagonal"
            | "zeros"
            | "ones"
            | "fill"
            | "linspace"
            | "min"
            | "max"
            | "sum"
            | "product"
            | "cat"
            | "array"
            | "noEvent"
            | "connect"
            | "pure"
    )
}

/// Severity level for diagnostics.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum DiagnosticSeverity {
    Error,
    Warning,
    Note,
}

/// A label pointing to a span in source code.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Label {
    pub span: Span,
    pub message: Option<String>,
    pub primary: bool,
}

impl Label {
    /// Create a primary label (the main error location).
    pub fn primary(span: Span) -> Self {
        Self {
            span,
            message: None,
            primary: true,
        }
    }

    /// Create a secondary label (additional context).
    pub fn secondary(span: Span) -> Self {
        Self {
            span,
            message: None,
            primary: false,
        }
    }

    /// Add a message to this label.
    pub fn with_message(mut self, msg: impl Into<String>) -> Self {
        self.message = Some(msg.into());
        self
    }
}

/// A required primary label for source-backed diagnostics.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PrimaryLabel {
    span: Span,
    message: Option<String>,
}

impl PrimaryLabel {
    /// Create a new primary label from a source span.
    pub fn new(span: Span) -> Self {
        Self {
            span,
            message: None,
        }
    }

    /// Attach a human-readable message to the label.
    pub fn with_message(mut self, msg: impl Into<String>) -> Self {
        self.message = Some(msg.into());
        self
    }
}

impl From<PrimaryLabel> for Label {
    fn from(value: PrimaryLabel) -> Self {
        Self {
            span: value.span,
            message: value.message,
            primary: true,
        }
    }
}

/// Normalize a miette-namespaced diagnostic code to its bare SPEC_0008 form.
///
/// Phase errors render their codes as `rumoca::<phase>::<CODE>` (for example
/// `rumoca::todae::ED001`), but SPEC_0008 defines the canonical code as the
/// bare `ED001`. Artifact writers that key maps or taxonomies by code must
/// normalize first, otherwise the same failure appears under two names.
/// Codes that are already bare pass through unchanged.
pub fn short_phase_error_code(code: &str) -> &str {
    match code.rsplit("::").next() {
        Some(short) if !short.is_empty() => short,
        _ => code,
    }
}

/// A diagnostic message (error, warning, or note).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Diagnostic {
    pub severity: DiagnosticSeverity,
    pub code: Option<String>,
    pub message: String,
    pub labels: Vec<Label>,
    pub notes: Vec<String>,
}

impl Diagnostic {
    /// Create an error diagnostic.
    pub fn error(
        code: impl Into<String>,
        message: impl Into<String>,
        primary_label: PrimaryLabel,
    ) -> Self {
        Self {
            severity: DiagnosticSeverity::Error,
            code: Some(code.into()),
            message: message.into(),
            labels: vec![primary_label.into()],
            notes: Vec::new(),
        }
    }

    /// Create a warning diagnostic.
    pub fn warning(
        code: impl Into<String>,
        message: impl Into<String>,
        primary_label: PrimaryLabel,
    ) -> Self {
        Self {
            severity: DiagnosticSeverity::Warning,
            code: Some(code.into()),
            message: message.into(),
            labels: vec![primary_label.into()],
            notes: Vec::new(),
        }
    }

    /// Create a global (non-source) error diagnostic.
    pub fn global_error(code: impl Into<String>, message: impl Into<String>) -> Self {
        Self {
            severity: DiagnosticSeverity::Error,
            code: Some(code.into()),
            message: message.into(),
            labels: Vec::new(),
            notes: Vec::new(),
        }
    }

    /// Create a global (non-source) warning diagnostic.
    pub fn global_warning(code: impl Into<String>, message: impl Into<String>) -> Self {
        Self {
            severity: DiagnosticSeverity::Warning,
            code: Some(code.into()),
            message: message.into(),
            labels: Vec::new(),
            notes: Vec::new(),
        }
    }

    /// Create an informational diagnostic.
    pub fn note(message: impl Into<String>) -> Self {
        Self {
            severity: DiagnosticSeverity::Note,
            code: None,
            message: message.into(),
            labels: Vec::new(),
            notes: Vec::new(),
        }
    }

    /// Add a label.
    pub fn with_label(mut self, label: Label) -> Self {
        self.labels.push(label);
        self
    }

    /// Add a note.
    pub fn with_note(mut self, note: impl Into<String>) -> Self {
        self.notes.push(note.into());
        self
    }

    /// Check if this is an error.
    pub fn is_error(&self) -> bool {
        matches!(self.severity, DiagnosticSeverity::Error)
    }

    /// Convert to a miette report using the source map for automatic source lookup.
    ///
    /// Looks up the source file from the primary label's SourceId. Falls back
    /// to the first label, then to empty source if no label source is found.
    pub fn to_miette_with_source_map(&self, source_map: &SourceMap) -> MietteReport {
        let source_id = self
            .labels
            .iter()
            .find(|label| label.primary)
            .or_else(|| self.labels.first())
            .map(|l| l.span.source)
            .and_then(|source_id| {
                source_map
                    .get_source(source_id)
                    .map(|source| (source_id, source))
            });
        match source_id {
            Some((source_id, (name, content))) => {
                self.to_miette_filtered(name, content, Some(source_id))
            }
            None => self.to_miette_filtered("unknown", "", None),
        }
    }

    pub fn to_miette(&self, source_name: &str, source: &str) -> MietteReport {
        self.to_miette_filtered(source_name, source, None)
    }

    fn to_miette_filtered(
        &self,
        source_name: &str,
        source: &str,
        source_id: Option<SourceId>,
    ) -> MietteReport {
        MietteReport {
            message: self.message.clone(),
            code: self.code.clone(),
            severity: match self.severity {
                DiagnosticSeverity::Error => Severity::Error,
                DiagnosticSeverity::Warning => Severity::Warning,
                DiagnosticSeverity::Note => Severity::Advice,
            },
            labels: self
                .labels
                .iter()
                .filter(|label| source_id.is_none_or(|source_id| label.span.source == source_id))
                .map(|l| {
                    LabeledSpan::new(
                        l.message.clone(),
                        l.span.start.0,
                        l.span.end.0.saturating_sub(l.span.start.0),
                    )
                })
                .collect(),
            notes: self.notes.clone(),
            source_code: NamedSource::new(source_name, source.to_string()),
        }
    }
}

/// A miette-compatible report for pretty error display.
#[derive(Debug)]
pub struct MietteReport {
    message: String,
    code: Option<String>,
    severity: Severity,
    labels: Vec<LabeledSpan>,
    notes: Vec<String>,
    source_code: NamedSource<String>,
}

impl std::fmt::Display for MietteReport {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.message)
    }
}

impl std::error::Error for MietteReport {}

impl MietteDiagnostic for MietteReport {
    fn code<'a>(&'a self) -> Option<Box<dyn std::fmt::Display + 'a>> {
        self.code
            .as_ref()
            .map(|c| Box::new(c.clone()) as Box<dyn std::fmt::Display>)
    }

    fn severity(&self) -> Option<Severity> {
        Some(self.severity)
    }

    fn labels(&self) -> Option<Box<dyn Iterator<Item = LabeledSpan> + '_>> {
        Some(Box::new(self.labels.iter().cloned()))
    }

    fn help<'a>(&'a self) -> Option<Box<dyn std::fmt::Display + 'a>> {
        if self.notes.is_empty() {
            None
        } else {
            Some(Box::new(self.notes.join("\n")))
        }
    }

    fn source_code(&self) -> Option<&dyn miette::SourceCode> {
        Some(&self.source_code)
    }
}

/// Trait for phase-specific errors.
pub trait PhaseError {
    /// Convert this error to a diagnostic.
    fn to_diagnostic(&self) -> Diagnostic;
}

/// Convert a miette-derived phase error without discarding Rumoca source ids.
///
/// Miette labels retain byte offsets but do not identify which source in a
/// multi-file [`SourceMap`] owns those offsets. Phase-local error enums keep
/// the original [`Span`] values and pass them here in the same order as their
/// `#[label]` fields. The miette representation remains useful for standalone
/// rendering while the common diagnostic remains source-identifiable.
#[must_use]
pub fn miette_phase_error_to_diagnostic(
    error: &dyn MietteDiagnostic,
    source_spans: &[Span],
) -> Diagnostic {
    let code = error
        .code()
        .map(|code| short_phase_error_code(&code.to_string()).to_string())
        .expect("phase-local user errors must have a SPEC_0008 diagnostic code");
    let severity = match error.severity().unwrap_or(Severity::Error) {
        Severity::Error => DiagnosticSeverity::Error,
        Severity::Warning => DiagnosticSeverity::Warning,
        Severity::Advice => DiagnosticSeverity::Note,
    };
    let mut labels = Vec::new();
    if let Some(miette_labels) = error.labels() {
        for (index, miette_label) in miette_labels.enumerate() {
            let Some(span) = source_spans.get(index).copied() else {
                continue;
            };
            if span.is_dummy() {
                continue;
            }
            debug_assert_eq!(miette_label.offset(), span.start.0);
            debug_assert_eq!(miette_label.len(), span.end.0.saturating_sub(span.start.0));
            labels.push(Label {
                span,
                message: miette_label.label().map(str::to_string),
                primary: miette_label.primary() || index == 0,
            });
        }
    }
    let mut notes = Vec::new();
    if let Some(help) = error.help() {
        notes.push(help.to_string());
    }
    if !source_spans.is_empty() && labels.is_empty() {
        notes.push(
            "source provenance was unavailable for this diagnostic; the producing phase must \
             preserve a non-dummy owner span"
                .to_string(),
        );
    }
    Diagnostic {
        severity,
        code: Some(code),
        message: error.to_string(),
        labels,
        notes,
    }
}

/// A collection of diagnostics.
#[derive(Debug, Default, Clone, Serialize, Deserialize)]
pub struct Diagnostics {
    diags: Vec<Diagnostic>,
}

impl Diagnostics {
    /// Create a new empty diagnostics collection.
    pub fn new() -> Self {
        Self::default()
    }

    /// Emit a diagnostic.
    pub fn emit(&mut self, diag: Diagnostic) {
        self.diags.push(diag);
    }

    /// Check if any errors were emitted.
    pub fn has_errors(&self) -> bool {
        self.diags.iter().any(Diagnostic::is_error)
    }

    /// Get the number of errors emitted.
    pub fn error_count(&self) -> usize {
        self.diags.iter().filter(|diag| diag.is_error()).count()
    }

    /// Get the total number of diagnostics (errors + warnings).
    pub fn len(&self) -> usize {
        self.diags.len()
    }

    /// Check if no diagnostics have been emitted.
    pub fn is_empty(&self) -> bool {
        self.diags.is_empty()
    }

    /// Get all diagnostics.
    pub fn iter(&self) -> impl Iterator<Item = &Diagnostic> {
        self.diags.iter()
    }
}

/// Re-export SourceSpan from miette for use in phase error types.
///
/// This allows phase crates to use `SourceSpan` without directly depending
/// on miette for this single type.
pub use miette::SourceSpan;

/// Type alias for results with boxed errors.
///
/// Boxing error types avoids clippy::result_large_err warnings while
/// preserving rich diagnostic information. The error path is cold (errors
/// are exceptional), so the allocation overhead is negligible.
///
/// # Usage
///
/// ```ignore
/// use rumoca_core::BoxedResult;
///
/// pub type FlattenResult<T> = BoxedResult<T, FlattenError>;
/// ```
pub type BoxedResult<T, E> = Result<T, Box<E>>;

/// Macro for generating error constructor methods.
///
/// This macro generates constructor methods for error enum variants that
/// contain a `span: Span` field. It handles the common pattern of:
/// 1. Taking `impl Into<String>` for string fields
/// 2. Retaining the source-identified `Span`
///
/// # Syntax
///
/// ```ignore
/// error_constructor!(method_name, VariantName { field1: Type1, field2: Type2 });
/// ```
///
/// The last field is assumed to be `span: Span`, retaining source identity.
///
/// # Example
///
/// ```ignore
/// impl FlattenError {
///     // Generates: pub fn undefined_variable(name: impl Into<String>, span: Span) -> Self
///     error_constructor!(undefined_variable, UndefinedVariable { name: String });
///
///     // Generates: pub fn incompatible_connectors(a: impl Into<String>, b: impl Into<String>, span: Span) -> Self
///     error_constructor!(incompatible_connectors, IncompatibleConnectors { a: String, b: String });
/// }
/// ```
#[macro_export]
macro_rules! error_constructor {
    // Single String field + span
    ($fn_name:ident, $variant:ident { $field:ident : String }) => {
        /// Create an error with the given field and span.
        pub fn $fn_name($field: impl Into<String>, span: $crate::Span) -> Self {
            Self::$variant {
                $field: $field.into(),
                span,
            }
        }
    };

    // Two String fields + span
    ($fn_name:ident, $variant:ident { $f1:ident : String, $f2:ident : String }) => {
        /// Create an error with the given fields and span.
        pub fn $fn_name(
            $f1: impl Into<String>,
            $f2: impl Into<String>,
            span: $crate::Span,
        ) -> Self {
            Self::$variant {
                $f1: $f1.into(),
                $f2: $f2.into(),
                span,
            }
        }
    };

    // Three String fields + span
    ($fn_name:ident, $variant:ident { $f1:ident : String, $f2:ident : String, $f3:ident : String }) => {
        /// Create an error with the given fields and span.
        pub fn $fn_name(
            $f1: impl Into<String>,
            $f2: impl Into<String>,
            $f3: impl Into<String>,
            span: $crate::Span,
        ) -> Self {
            Self::$variant {
                $f1: $f1.into(),
                $f2: $f2.into(),
                $f3: $f3.into(),
                span,
            }
        }
    };

    // Four String fields + span
    ($fn_name:ident, $variant:ident { $f1:ident : String, $f2:ident : String, $f3:ident : String, $f4:ident : String }) => {
        /// Create an error with the given fields and span.
        pub fn $fn_name(
            $f1: impl Into<String>,
            $f2: impl Into<String>,
            $f3: impl Into<String>,
            $f4: impl Into<String>,
            span: $crate::Span,
        ) -> Self {
            Self::$variant {
                $f1: $f1.into(),
                $f2: $f2.into(),
                $f3: $f3.into(),
                $f4: $f4.into(),
                span,
            }
        }
    };

    // Five String fields + span
    ($fn_name:ident, $variant:ident { $f1:ident : String, $f2:ident : String, $f3:ident : String, $f4:ident : String, $f5:ident : String }) => {
        /// Create an error with the given fields and span.
        pub fn $fn_name(
            $f1: impl Into<String>,
            $f2: impl Into<String>,
            $f3: impl Into<String>,
            $f4: impl Into<String>,
            $f5: impl Into<String>,
            span: $crate::Span,
        ) -> Self {
            Self::$variant {
                $f1: $f1.into(),
                $f2: $f2.into(),
                $f3: $f3.into(),
                $f4: $f4.into(),
                $f5: $f5.into(),
                span,
            }
        }
    };

    // Span only (no other fields)
    ($fn_name:ident, $variant:ident {}) => {
        /// Create an error with the given span.
        pub fn $fn_name(span: $crate::Span) -> Self {
            Self::$variant { span }
        }
    };

    // Single String field, no span
    ($fn_name:ident, $variant:ident, no_span { $field:ident : String }) => {
        /// Create an error with the given field.
        pub fn $fn_name($field: impl Into<String>) -> Self {
            Self::$variant($field.into())
        }
    };
}

#[cfg(test)]
mod path_utils_tests {
    use super::*;

    #[test]
    fn quoted_dots_belong_to_the_identifier_at_every_path_boundary() {
        let path = r#"'a.\'b'.'c.d'[index.'.'].ε.'e.\\'"#;
        let expected = [r#"'a.\'b'"#, "'c.d'[index.'.']", "ε", r#"'e.\\'"#];
        assert_eq!(split_path_with_indices(path), expected);
        assert_eq!(rendered_top_level_segment(path), Some(expected[0]));
        assert_eq!(top_level_last_segment(path), expected[3]);
        assert_eq!(parent_scope(path), Some(expected[..3].join(".").as_str()));
        assert!(!has_top_level_dot(expected[0]));
        let name = VarName::intern(path);
        assert_eq!(name.segments(), expected);
        assert_eq!(name.root_split(), split_first_top_level(path));
        assert_eq!(name.scope_split(), split_last_top_level(path));
        assert!(!VarName::intern("'a.b'").is_nested());
    }

    #[test]
    fn quoted_brackets_are_not_subscripts() {
        let path = r#"'a[..'.b[f("].", 'x]')].'c.]'"#;
        assert_eq!(
            split_path_with_indices(path),
            ["'a[..'", r#"b[f("].", 'x]')]"#, "'c.]'"]
        );
        assert_eq!(strip_all_subscripts(path), "'a[..'.b.'c.]'");
        assert_eq!(
            component_path_base_name(path).as_deref(),
            Some("'a[..'.b.'c.]'")
        );
        assert_eq!(strip_array_index("'a['[']']"), "'a['");
    }

    #[test]
    fn rendered_top_level_segment_preserves_dots_inside_subscripts() {
        assert_eq!(
            rendered_top_level_segment("bus[data.medium].pin.v"),
            Some("bus[data.medium]")
        );
        assert_eq!(
            first_path_segment_without_index("plug_p[a.b].pin[2].i"),
            Some("plug_p")
        );
    }

    #[test]
    fn rendered_top_level_segment_rejects_unbalanced_brackets() {
        assert_eq!(rendered_top_level_segment("arr[record.value.field"), None);
        assert_eq!(rendered_top_level_segment("arr].field"), None);
    }

    #[test]
    fn normalized_top_level_names_deduplicates_indices() {
        let names = [
            "plug".to_string(),
            "plug[1]".to_string(),
            "frame_a[2]".to_string(),
        ];
        let normalized = normalized_top_level_names(names.iter());
        assert!(normalized.contains("plug"));
        assert!(normalized.contains("frame_a"));
        assert_eq!(normalized.len(), 2);
    }

    #[test]
    fn generated_source_paths_have_only_plain_identifiers() {
        assert!(is_plain_class_path("RumPakStd.Entities._Rdd2"));
        assert!(is_plain_class_path("One"));
        for path in [
            "", ".", "A.", ".B", "A..B", "A.2B", "A[1]", "A(a=3)", "a; b", "A.'B'",
        ] {
            assert!(!is_plain_class_path(path), "{path}");
        }
    }

    #[test]
    fn qualified_type_name_matching_requires_segment_boundaries() {
        assert!(qualified_type_name_matches("Modelica.Complex", "Complex"));
        assert!(qualified_type_name_matches(
            "Modelica.Units.SI.ComplexVoltage",
            "Units.SI.ComplexVoltage"
        ));
        assert!(qualified_type_name_matches(
            "recordArray[1].Nested.Type",
            "Nested.Type"
        ));
        assert!(!qualified_type_name_matches("MyComplex", "Complex"));
        assert!(!qualified_type_name_matches("A.B", "A.B.C"));
    }

    #[test]
    fn top_level_path_suffix_matching_requires_segment_boundaries() {
        assert!(top_level_path_ends_with("source.medium.nXi", ".medium.nXi"));
        assert!(top_level_path_ends_with("source.medium.nXi", "medium.nXi"));
        assert!(top_level_path_ends_with("a[index.with.dot].b.c", "b.c"));
        assert!(top_level_path_ends_with("source..medium.nXi", "medium.nXi"));
        assert!(!top_level_path_ends_with(
            "source.amediumnXi",
            ".medium.nXi"
        ));
        assert!(!top_level_path_ends_with("source.medium.nXi", "ium.nXi"));
        assert!(!top_level_path_ends_with("source.medium.nXi", ""));
    }

    #[test]
    fn split_last_top_level_ignores_dots_inside_brackets() {
        assert_eq!(
            split_last_top_level("a[index.with.dot].b.c"),
            Some(("a[index.with.dot].b", "c"))
        );
        assert_eq!(
            split_last_top_level("a.b[index.with.dot]"),
            Some(("a", "b[index.with.dot]"))
        );
        assert_eq!(split_last_top_level("a[index.with.dot]"), None);
    }

    #[test]
    fn find_map_top_level_splits_rev_ignores_dots_inside_brackets() {
        let mut splits = Vec::new();
        let found = find_map_top_level_splits_rev("a[index.with.dot].b.c", |base, suffix| {
            splits.push((base.to_string(), suffix.to_string()));
            (base == "a[index.with.dot]").then_some((base.to_string(), suffix.to_string()))
        });
        assert_eq!(
            splits,
            vec![
                ("a[index.with.dot].b".to_string(), "c".to_string()),
                ("a[index.with.dot]".to_string(), "b.c".to_string()),
            ]
        );
        assert_eq!(
            found,
            Some(("a[index.with.dot]".to_string(), "b.c".to_string()))
        );
    }

    #[test]
    fn subscript_fallback_chain_peels_all_subscript_layers() {
        let chain = subscript_fallback_chain("a[1].b[2].c[3]");
        assert_eq!(
            chain,
            vec![
                VarName::new("a[1].b[2].c"),
                VarName::new("a[1].b.c"),
                VarName::new("a.b.c")
            ]
        );
    }

    #[test]
    fn top_level_subscript_span_requires_balanced_brackets() {
        assert!(last_top_level_subscript_span("a[index.with.dot]").is_some());
        assert!(last_top_level_subscript_span("a[1].b").is_some());
        assert!(last_top_level_subscript_span("a").is_none());
        assert!(last_top_level_subscript_span("a[1").is_none());
        assert!(last_top_level_subscript_span("a]").is_none());
    }

    #[test]
    fn strip_all_subscripts_normalizes_embedded_indices() {
        assert_eq!(strip_all_subscripts("pc[((2*1)-1)].i"), "pc.i");
        assert_eq!(strip_all_subscripts("pin_n[1].v"), "pin_n.v");
        assert_eq!(strip_all_subscripts("R[1].w"), "R.w");
    }
}

#[cfg(test)]
pub mod error_macro_tests {
    use super::*;

    // Test enum for the macro
    #[derive(Debug, Clone)]
    pub enum TestError {
        SingleField { name: String, span: Span },
        TwoFields { a: String, b: String, span: Span },
        SpanOnly { span: Span },
    }

    impl TestError {
        error_constructor!(single_field, SingleField { name: String });
        error_constructor!(
            two_fields,
            TwoFields {
                a: String,
                b: String
            }
        );
        error_constructor!(span_only, SpanOnly {});
    }

    #[test]
    fn test_single_field_constructor() {
        let span = Span::from_offsets(SourceId::from_source_name("core_lib_source_0.mo"), 10, 20);
        let err = TestError::single_field("test_name", span);
        match err {
            TestError::SingleField { name, span: s } => {
                assert_eq!(name, "test_name");
                assert_eq!(s.source, span.source);
                assert_eq!(s.start.0, 10);
                assert_eq!(s.end.0, 20);
            }
            _ => panic!("Wrong variant"),
        }
    }

    #[test]
    fn test_two_fields_constructor() {
        let span = Span::from_offsets(SourceId::from_source_name("core_lib_source_0.mo"), 10, 20);
        let err = TestError::two_fields("first", "second", span);
        match err {
            TestError::TwoFields { a, b, span: s } => {
                assert_eq!(a, "first");
                assert_eq!(b, "second");
                assert_eq!(s.source, span.source);
                assert_eq!(s.start.0, 10);
                assert_eq!(s.end.0, 20);
            }
            _ => panic!("Wrong variant"),
        }
    }

    #[test]
    fn test_span_only_constructor() {
        let span = Span::from_offsets(SourceId::from_source_name("core_lib_source_0.mo"), 10, 20);
        let err = TestError::span_only(span);
        match err {
            TestError::SpanOnly { span: s } => {
                assert_eq!(s.source, span.source);
                assert_eq!(s.start.0, 10);
                assert_eq!(s.end.0, 20);
            }
            _ => panic!("Wrong variant"),
        }
    }
}

#[cfg(test)]
mod builtin_registry_tests {
    use super::BUILTIN_FUNCTIONS;

    #[test]
    fn builtin_registry_covers_ir_builtin_call_variants() {
        for builtin in crate::BuiltinFunction::ALL {
            assert!(
                BUILTIN_FUNCTIONS.contains(&builtin.name()),
                "{} is an IR builtin but is missing from rumoca-core::BUILTIN_FUNCTIONS",
                builtin.name()
            );
        }
    }
}

#[cfg(test)]
mod short_phase_error_code_tests {
    use super::short_phase_error_code;

    #[test]
    fn short_phase_error_code_strips_miette_namespace() {
        assert_eq!(short_phase_error_code("rumoca::todae::ED001"), "ED001");
        assert_eq!(short_phase_error_code("rumoca::resolve::ER003"), "ER003");
    }

    #[test]
    fn short_phase_error_code_passes_bare_codes_through() {
        assert_eq!(short_phase_error_code("ED001"), "ED001");
        assert_eq!(short_phase_error_code(""), "");
        // A trailing separator has no bare code to extract; keep the input.
        assert_eq!(short_phase_error_code("rumoca::todae::"), "rumoca::todae::");
    }
}
