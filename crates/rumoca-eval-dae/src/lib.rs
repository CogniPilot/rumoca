//! Evaluation and scalar projection over valid-by-construction DAE expressions.
//!
//! This crate consumes only branded [`rumoca_ir_dae::DaeView`] values. It does
//! not accept the source-language expression tree: temporal operators, name
//! lookup, and malformed expression shapes have already been eliminated by
//! checked DAE construction.

mod domain_point;
mod function_context;
mod numeric;
mod projection;
mod selected_values;

pub use domain_point::{DomainPointError, domain_point_integer};
pub use function_context::{
    ExactDeclarationValues, ExactInitialError, ExactInitialRun, ExactInitialValues,
    FunctionCallContext, exact_initial_values, exact_source_values,
};
pub use numeric::{
    InputFallbackBounds, InputInitialization, InputOrigin, InputOriginRun, NumericEvaluationError,
    NumericEvaluationErrorKind, NumericEvaluator, NumericInitialRun, NumericInitialValues,
    NumericWork, Scalar as NumericSourceScalar, SourceValues, declaration_initial_expression,
    invariant_boolean_guards,
};
pub use projection::{
    CoordinateQuery, ForwardedComponents, LiteralBinding, ProjectionError,
    PrunedScalarCoordinateProjection, ScalarCoordinateProjectionCache, StaticProjectionError,
    ZeroCoefficientBindings, ZeroCoefficientPattern, ZeroCoefficientPatternView, ZeroCoefficients,
    for_each_scalar_coordinate, for_each_scalar_coordinate_cached,
    for_each_scalar_coordinate_filtered_cached, for_each_scalar_coordinate_queried_cached,
    literal_bindings, literal_tensor_selection, multiplication_scalar_pairs, owner_bindings,
    project_indexed_scalar, project_static_integer,
};
pub use selected_values::for_each_selected_value_expression;
