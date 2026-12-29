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
