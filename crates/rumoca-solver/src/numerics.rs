//! Numerical procedures compiled from Rumoca.DifferentialEquations and Rumoca.LinearAlgebra.
//! The host supplies buffers and obtains model data through the FMI boundary.

#[rustfmt::skip]
pub(crate) mod backward_differences;
// SPEC_0021: Exception - keep the generated Modelica argument lists, return shapes and arithmetic.
#[allow(clippy::double_parens, clippy::assign_op_pattern, clippy::too_many_arguments, clippy::type_complexity)]
#[rustfmt::skip]
pub(crate) mod bdf;
// SPEC_0021: Exception - preserve the generated Modelica calls and arithmetic.
#[allow(clippy::double_parens, clippy::assign_op_pattern, clippy::too_many_arguments)]
#[rustfmt::skip]
pub(crate) mod bdf_startup;
#[rustfmt::skip]
pub(crate) mod continuation;
// SPEC_0021: Exception - retain the operator grouping and assignments emitted from Modelica.
#[allow(clippy::double_parens, clippy::assign_op_pattern, clippy::excessive_nesting)]
#[rustfmt::skip]
pub(crate) mod difference_grid;
// SPEC_0021: Exception - preserve the argument lists and arithmetic emitted from Modelica.
#[allow(clippy::double_parens, clippy::assign_op_pattern, clippy::too_many_arguments)]
#[rustfmt::skip]
pub(crate) mod gmres;
#[rustfmt::skip]
pub(crate) mod projection;
// SPEC_0021: Exception - preserve Modelica expression grouping in generated code.
#[allow(clippy::double_parens)]
#[rustfmt::skip]
pub(crate) mod root_scan;
// SPEC_0021: Exception - generated operations preserve the Modelica grouping.
#[allow(clippy::double_parens)]
#[rustfmt::skip]
pub(crate) mod scaling;
// SPEC_0021: Exception - generated expressions preserve Modelica operator grouping.
#[allow(clippy::double_parens)]
#[rustfmt::skip]
pub(crate) mod time_grid;
// SPEC_0021: Exception - retain the grouping in the generated Modelica expressions.
#[allow(clippy::double_parens, clippy::assign_op_pattern)]
#[rustfmt::skip]
pub(crate) mod trajectory;

pub(crate) fn oriented_zero(positive: bool) -> f64 {
    root_scan::array_zero_side(positive).expect("scalar root orientation")
}

pub(crate) fn scaled_tolerance(tol: f64, scale: f64) -> f64 {
    scaling::array_tolerance(tol, scale).expect("scalar tolerance")
}

pub(crate) fn coincides(first: f64, second: f64, margin: f64) -> bool {
    root_scan::array_coincides(first, second, margin).expect("scalar time comparison")
}
