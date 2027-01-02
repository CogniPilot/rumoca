//! §3.11 builtin catalog integrity: exact name set, signaling set (trap
//! T14), lifting rules, and the reserved-name collision surface (GAL-015).

use rumoca_ir_galec::ast::PredefinedSignal;
use rumoca_ir_galec::builtins::{
    BUILTINS, find_builtin, find_lifted_base, is_appendix_c_reserved, is_builtin_name,
    is_reserved_name,
};

/// The supported §3.11 base catalog, alphabetized.
const EXPECTED_NAMES: &[&str] = &[
    "absolute",
    "acos",
    "acosSafe",
    "asin",
    "asinSafe",
    "atan",
    "atan2",
    "cos",
    "cosh",
    "divisionTowardZero",
    "epsReal",
    "euler",
    "exp",
    "fractionalPart",
    "hasNan1D",
    "hasNan2D",
    "imax",
    "imin",
    "integer",
    "isFinite",
    "isInfinite",
    "isNan",
    "lg",
    "lgSafe",
    "ln",
    "lnSafe",
    "maxInteger",
    "maxReal",
    "minInteger",
    "minReal",
    "minusInfinite",
    "nan",
    "pi",
    "plusInfinite",
    "posMinReal",
    "real",
    "remainderTowardZero",
    "rmax",
    "rmin",
    "roundDown",
    "roundHalfToEven",
    "roundUp",
    "sign",
    "sin",
    "sinh",
    "solveLinearEquations",
    "sqrt",
    "sqrtSafe",
    "tan",
    "tanSafe",
    "tanh",
];

#[test]
fn base_catalog_matches_supported_name_set() {
    let mut names: Vec<&str> = BUILTINS.iter().map(|b| b.name).collect();
    names.sort_unstable();
    assert_eq!(names, EXPECTED_NAMES);
}

#[test]
fn checked_builtins_signal() {
    let signaling: Vec<&str> = BUILTINS
        .iter()
        .filter(|b| !b.signals.is_empty())
        .map(|b| b.name)
        .collect();
    assert_eq!(
        signaling,
        [
            "real",
            "integer",
            "solveLinearEquations",
            "divisionTowardZero",
            "remainderTowardZero"
        ]
    );
    let integer = find_builtin("integer").expect("integer is a builtin");
    assert_eq!(
        integer.signals,
        [PredefinedSignal::Nan, PredefinedSignal::Overflow]
    );
    assert_eq!(
        find_builtin("real").unwrap().signals,
        [PredefinedSignal::Overflow]
    );
    assert_eq!(
        find_builtin("solveLinearEquations").unwrap().signals,
        [PredefinedSignal::SolveLinearEquationsFailed]
    );
}

#[test]
fn exact_signatures_spot_checks() {
    let atan2 = find_builtin("atan2").expect("atan2 exists");
    assert_eq!(atan2.inputs.len(), 2);
    assert_eq!(atan2.inputs[0].name, "y", "argument order is (y, x)");
    assert_eq!(atan2.inputs[1].name, "x");

    for excluded in [
        "luFactorize",
        "luSolve",
        "divisionSafe",
        "interpolation3D",
        "isNaN",
        "min",
        "max",
    ] {
        assert!(find_builtin(excluded).is_none());
    }
}

#[test]
fn lifting_follows_explicit_catalog_permissions() {
    for lifted in ["sqrt", "integer", "rmin", "imax", "atan2", "sign", "real"] {
        let builtin = find_builtin(lifted).expect("base builtin exists");
        assert!(builtin.is_lifted(), "{lifted} must be lifted");
        assert!(is_builtin_name(&format!("{lifted}1D")));
        assert!(is_builtin_name(&format!("{lifted}2D")));
        assert!(find_lifted_base(&format!("{lifted}2D")).is_some());
    }
    for unlifted in [
        "pi",
        "nan",
        "isNan",
        "isFinite",
        "isInfinite",
        "divisionTowardZero",
        "remainderTowardZero",
        "hasNan1D",
        "solveLinearEquations",
    ] {
        let builtin = find_builtin(unlifted).expect("base builtin exists");
        assert!(!builtin.is_lifted(), "{unlifted} must not be lifted");
        assert!(!is_builtin_name(&format!("{unlifted}1D")));
    }
}

#[test]
fn reserved_name_surface() {
    // Keywords and future-reserved keywords.
    for name in [
        "block",
        "parameter",
        "constant",
        "true",
        "size",
        "while",
        "return",
        "enumeration",
    ] {
        assert!(is_reserved_name(name), "{name} must be reserved");
    }
    // The `__` prefix space.
    assert!(is_reserved_name("__anything"));
    // Builtins including lifted variants.
    assert!(is_reserved_name("absolute"));
    assert!(is_reserved_name("sin2D"));
    // Appendix C including its lifted variants and referenced-undefined names.
    assert!(is_appendix_c_reserved("remainderDown"));
    assert!(is_appendix_c_reserved("roundTowardsZero1D"));
    assert!(is_appendix_c_reserved("abs"));
    assert!(is_reserved_name("divisionEuclidean"));
    // Predefined error signals.
    assert!(is_reserved_name("NAN"));
    assert!(is_reserved_name("SOLVE_LINEAR_EQUATIONS_FAILED"));
    // Ordinary user names stay legal.
    for name in ["myVar", "firstTick", "integralGain", "sinBlend"] {
        assert!(!is_reserved_name(name), "{name} must not be reserved");
    }
}

#[test]
fn all_builtin_names_contains_base_and_lifted() {
    let names: Vec<String> = rumoca_ir_galec::builtins::all_builtin_names().collect();
    assert!(names.iter().any(|n| n == "sqrt"));
    assert!(names.iter().any(|n| n == "sqrt1D"));
    assert!(names.iter().any(|n| n == "atan22D"));
    assert!(!names.iter().any(|n| n == "pi1D"));
    // No duplicates.
    let mut sorted = names.clone();
    sorted.sort_unstable();
    sorted.dedup();
    assert_eq!(sorted.len(), names.len());
}
