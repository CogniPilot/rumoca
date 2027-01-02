//! The checked GALEC builtin subset (eFMI 1.0.0 Beta 2, §3.11) as data,
//! plus the Appendix C reserved-name list and the keyword/reserved-word
//! lists.
//!
//! This module is the normative parity source (SPEC_0034 GAL-005): the
//! validator checks name collisions and call signatures against it, and the
//! Modelica→GALEC mapping renders only names present here. Signatures were
//! authored independently from the standard's catalog
//! description (no standard text is reproduced).
//!
//! Unimplemented signatures remain reserved, never callable.

use crate::ast::PredefinedSignal;

/// Type of one builtin parameter, shape included (array-native, GAL-026).
/// Dimension *relations* between parameters (e.g. a right-hand side sized by
/// the matrix) are semantic detail beyond what the collision/mapping checks
/// need and are documented per builtin in the standard, not encoded here.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BuiltinType {
    Boolean,
    Integer,
    Real,
    /// `Integer …[:]`
    IntegerVector,
    /// `Real …[:]`
    RealVector,
    /// `Real …[:, :]`
    RealMatrix,
    /// `Real …[:, :, :]` (only `interpolation3D`'s table).
    RealArray3,
}

impl BuiltinType {
    /// True for the scalar types (participate in `C_builtin4` lifting).
    #[must_use]
    pub const fn is_scalar(self) -> bool {
        matches!(self, Self::Boolean | Self::Integer | Self::Real)
    }
}

/// One parameter of a builtin signature.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct BuiltinParam {
    pub name: &'static str,
    pub ty: BuiltinType,
}

const fn param(name: &'static str, ty: BuiltinType) -> BuiltinParam {
    BuiltinParam { name, ty }
}

/// One builtin function with its exact signature.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Builtin {
    pub name: &'static str,
    pub inputs: &'static [BuiltinParam],
    pub outputs: &'static [BuiltinParam],
    /// Error signals the builtin can raise (empty for almost all, trap T14).
    pub signals: &'static [PredefinedSignal],
}

impl Builtin {
    /// Only §3.11 entries explicitly marked for lifting have array variants.
    #[must_use]
    pub fn is_lifted(&self) -> bool {
        let scalar_inputs =
            matches!(self.inputs.len(), 1 | 2) && self.inputs.iter().all(|p| p.ty.is_scalar());
        let scalar_output = self.outputs.len() == 1 && self.outputs[0].ty.is_scalar();
        scalar_inputs
            && scalar_output
            && !matches!(
                self.name,
                "isNan" | "isInfinite" | "isFinite" | "divisionTowardZero" | "remainderTowardZero"
            )
    }
}

use BuiltinType::{Boolean, Integer, Real, RealMatrix, RealVector};

const R_TO_R: &[BuiltinParam] = &[param("x", Real)];
const R_OUT: &[BuiltinParam] = &[param("y", Real)];
const RR_TO_R: &[BuiltinParam] = &[param("u1", Real), param("u2", Real)];
const II_TO_I: &[BuiltinParam] = &[param("u1", Integer), param("u2", Integer)];
const I_OUT: &[BuiltinParam] = &[param("y", Integer)];
const B_OUT: &[BuiltinParam] = &[param("b", Boolean)];
const NO_PARAMS: &[BuiltinParam] = &[];
const SOLVE_SIGNALS: &[PredefinedSignal] = &[PredefinedSignal::SolveLinearEquationsFailed];

const fn simple(
    name: &'static str,
    inputs: &'static [BuiltinParam],
    outputs: &'static [BuiltinParam],
) -> Builtin {
    Builtin {
        name,
        inputs,
        outputs,
        signals: &[],
    }
}

/// Checked subset of §3.11. See [`Builtin::is_lifted`] for array variants.
pub const BUILTINS: &[Builtin] = &[
    // Properties of Integer.
    simple("minInteger", NO_PARAMS, I_OUT),
    simple("maxInteger", NO_PARAMS, I_OUT),
    // Properties of Real.
    simple("minReal", NO_PARAMS, R_OUT),
    simple("maxReal", NO_PARAMS, R_OUT),
    simple("posMinReal", NO_PARAMS, R_OUT),
    simple("epsReal", NO_PARAMS, R_OUT),
    simple("nan", NO_PARAMS, R_OUT),
    simple("isNan", R_TO_R, B_OUT),
    simple("minusInfinite", NO_PARAMS, R_OUT),
    simple("plusInfinite", NO_PARAMS, R_OUT),
    simple("isInfinite", R_TO_R, B_OUT),
    simple("isFinite", R_TO_R, B_OUT),
    // Multi-dimensional properties of Real.
    simple("hasNan1D", &[param("r", RealVector)], B_OUT),
    simple("hasNan2D", &[param("r", RealMatrix)], B_OUT),
    // Numeric type conversions.
    Builtin {
        name: "real",
        inputs: &[param("i", Integer)],
        outputs: R_OUT,
        signals: &[PredefinedSignal::Overflow],
    },
    Builtin {
        name: "integer",
        inputs: &[param("r", Real)],
        outputs: &[param("i", Integer)],
        signals: &[PredefinedSignal::Nan, PredefinedSignal::Overflow],
    },
    // Rounding.
    simple("roundDown", R_TO_R, R_OUT),
    simple("roundUp", R_TO_R, R_OUT),
    simple("roundHalfToEven", R_TO_R, R_OUT),
    // Relational.
    simple("imin", II_TO_I, I_OUT),
    simple("imax", II_TO_I, I_OUT),
    simple("rmin", RR_TO_R, R_OUT),
    simple("rmax", RR_TO_R, R_OUT),
    // Mathematical constants and functions.
    simple("euler", NO_PARAMS, R_OUT),
    simple("sign", R_TO_R, R_OUT),
    simple("absolute", R_TO_R, R_OUT),
    simple("fractionalPart", R_TO_R, R_OUT),
    simple("sqrt", R_TO_R, R_OUT),
    simple("exp", R_TO_R, R_OUT),
    simple("ln", R_TO_R, R_OUT),
    simple("lg", R_TO_R, R_OUT),
    simple("sqrtSafe", R_TO_R, R_OUT),
    simple("lnSafe", R_TO_R, R_OUT),
    simple("lgSafe", R_TO_R, R_OUT),
    // Trigonometric constants and functions.
    simple("pi", NO_PARAMS, R_OUT),
    simple("sin", R_TO_R, R_OUT),
    simple("cos", R_TO_R, R_OUT),
    simple("tan", R_TO_R, R_OUT),
    simple("asin", R_TO_R, R_OUT),
    simple("acos", R_TO_R, R_OUT),
    simple("atan", R_TO_R, R_OUT),
    simple(
        "atan2",
        &[param("y", Real), param("x", Real)],
        &[param("z", Real)],
    ),
    simple("sinh", R_TO_R, R_OUT),
    simple("cosh", R_TO_R, R_OUT),
    simple("tanh", R_TO_R, R_OUT),
    simple("tanSafe", R_TO_R, R_OUT),
    simple("asinSafe", R_TO_R, R_OUT),
    simple("acosSafe", R_TO_R, R_OUT),
    // Systems of linear equations.
    Builtin {
        name: "solveLinearEquations",
        inputs: &[param("A", RealMatrix), param("b", RealVector)],
        outputs: &[param("x", RealVector)],
        signals: SOLVE_SIGNALS,
    },
    Builtin {
        name: "divisionTowardZero",
        inputs: &[param("dividend", Integer), param("divisor", Integer)],
        outputs: &[param("quotient", Integer)],
        signals: &[PredefinedSignal::Nan, PredefinedSignal::Overflow],
    },
    Builtin {
        name: "remainderTowardZero",
        inputs: &[param("dividend", Integer), param("divisor", Integer)],
        outputs: &[param("remainder", Integer)],
        signals: &[PredefinedSignal::Nan, PredefinedSignal::Overflow],
    },
];

/// Active GALEC keywords (G-1.19), excluding the future-reserved words.
pub const KEYWORDS: &[&str] = &[
    "block",
    "protected",
    "public",
    "end",
    "record",
    "function",
    "parameter",
    "constant",
    "true",
    "false",
    "signals",
    "algorithm",
    "input",
    "output",
    "Boolean",
    "Integer",
    "Real",
    "limit",
    "if",
    "signal",
    "in",
    "then",
    "elseif",
    "else",
    "for",
    "loop",
    "and",
    "or",
    "not",
    "size",
];

/// Keywords reserved for future extensions (G-1.19); anything starting with
/// `__` is also reserved — see [`is_reserved_name`].
pub const RESERVED_KEYWORDS: &[&str] = &["while", "do", "until", "break", "return", "enumeration"];

/// Reserved extensions and Beta 2 names outside the executable subset.
/// Keeping these names unavailable prevents user functions shadowing a builtin.
pub const APPENDIX_C_RESERVED: &[&str] = &[
    "allFinite1D",
    "allFinite2D",
    "hasInfinite1D",
    "hasInfinite2D",
    "anyTrue1D",
    "anyTrue2D",
    "allTrue1D",
    "allTrue2D",
    "divisionSafe",
    "solveUnivariatePolynomial",
    "interpolation1D",
    "interpolation2D",
    "interpolation3D",
    "luFactorize",
    "luSolve",
    "realRemainderTowardsZero",
    "safe_posdiv",
    "roundTowardZero",
    "roundHalfTowardZero",
    "divisionHalfTowardZero",
    "remainderHalfTowardZero",
    // Reserved rounding (appended to C_builtin1).
    "roundTowardsZero",
    "roundAwayZero",
    "roundHalfDown",
    "roundHalfUp",
    "roundHalfTowardsZero",
    "roundHalfAwayZero",
    "roundHalfToOdd",
    // Reserved Integer division/remainder (redefine C_builtin2).
    "divisionDown",
    "divisionUp",
    "divisionAwayZero",
    "divisionHalfDown",
    "divisionHalfUp",
    "divisionHalfTowardsZero",
    "divisionHalfAwayZero",
    "divisionHalfToEven",
    "divisionHalfToOdd",
    "divisionEuclidean",
    "remainderDown",
    "remainderUp",
    "remainderAwayZero",
    "remainderHalfDown",
    "remainderHalfUp",
    "remainderHalfTowardsZero",
    "remainderHalfAwayZero",
    "remainderHalfToEven",
    "remainderHalfToOdd",
    "remainderEuclidean",
    // Reserved Real remainder (redefine C_builtin3).
    "realRemainderDown",
    "realRemainderUp",
    "realRemainderAwayZero",
    "realRemainderHalfDown",
    "realRemainderHalfUp",
    "realRemainderHalfTowardsZero",
    "realRemainderHalfAwayZero",
    "realRemainderHalfToEven",
    "realRemainderHalfToOdd",
];

/// Names the Beta-1 text references in conceptual builtin bodies without
/// defining them; reserved defensively so mangling/user names never collide
/// with a plausible future builtin.
pub const REFERENCED_UNDEFINED_NAMES: &[&str] = &["abs", "allNaN1D", "allNaN2D", "remainder"];

/// Look up a base-catalog builtin by exact name.
#[must_use]
pub fn find_builtin(name: &str) -> Option<&'static Builtin> {
    BUILTINS.iter().find(|b| b.name == name)
}

/// If `name` is a `C_builtin4` lifted variant (`<base>1D` / `<base>2D` of a
/// lifted base builtin), return the base builtin.
#[must_use]
pub fn find_lifted_base(name: &str) -> Option<&'static Builtin> {
    let base = name
        .strip_suffix("1D")
        .or_else(|| name.strip_suffix("2D"))?;
    find_builtin(base).filter(|b| b.is_lifted())
}

/// True when `name` is a builtin, including implicit lifted variants.
#[must_use]
pub fn is_builtin_name(name: &str) -> bool {
    find_builtin(name).is_some() || find_lifted_base(name).is_some()
}

/// True when `name` collides with an Appendix C reserved builtin, including
/// the lifted variants Appendix C adoption would create (all Appendix C
/// functions are 1- or 2-scalar-input scalar functions).
#[must_use]
pub fn is_appendix_c_reserved(name: &str) -> bool {
    let base = name
        .strip_suffix("1D")
        .or_else(|| name.strip_suffix("2D"))
        .unwrap_or(name);
    APPENDIX_C_RESERVED.contains(&name)
        || REFERENCED_UNDEFINED_NAMES.contains(&name)
        || APPENDIX_C_RESERVED.contains(&base)
        || REFERENCED_UNDEFINED_NAMES.contains(&base)
}

/// Reserved words and prefixes, independent of namespace.
#[must_use]
pub fn is_lexically_reserved(name: &str) -> bool {
    KEYWORDS.contains(&name) || RESERVED_KEYWORDS.contains(&name) || name.starts_with("__")
}

/// True when `name` may not be used for a declaration in the function
/// namespace (functions, compartments, parameters, locals, error signals):
/// the lexical surface plus builtins (incl. lifted), Appendix C reserved
/// names (incl. lifted), and the six predefined error signals. This full
/// surface is also the collision surface for GAL-015 mangling (mangled
/// names must stay clear of it regardless of declaration position).
#[must_use]
pub fn is_reserved_name(name: &str) -> bool {
    is_lexically_reserved(name)
        || crate::ast::BlockMethodKind::ALL
            .iter()
            .any(|kind| kind.name() == name)
        || is_builtin_name(name)
        || is_appendix_c_reserved(name)
        || PredefinedSignal::ALL.iter().any(|s| s.name() == name)
}

/// All callable builtin names: the base catalog plus derived `1D`/`2D`
/// lifted variants, in catalog order (base, then its lifted names).
pub fn all_builtin_names() -> impl Iterator<Item = String> {
    BUILTINS.iter().flat_map(|b| {
        let mut names = vec![b.name.to_string()];
        if b.is_lifted() {
            names.push(format!("{}1D", b.name));
            names.push(format!("{}2D", b.name));
        }
        names.into_iter()
    })
}
