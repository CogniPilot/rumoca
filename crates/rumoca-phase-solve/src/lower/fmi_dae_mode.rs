//! The fmi-ls-dae DAE mode of an FMI export, lowered from checked DAE owners.
//!
//! fmi-ls-dae 1.0.0-alpha.1 is semi-explicit: a continuous equation that the
//! structural matching assigned to state derivatives defines `der(x)`, which
//! the FMU keeps computing; one assigned to algebraic unknowns is a residual
//! the importer drives to zero by setting the algebraic variables. Each
//! residual is one DAE owner with its tensor shape and source span; its
//! program reads the algebraic variables from solver Y and substitutes every
//! state derivative by its matched definition. The initial equations are
//! lowered the same way, after the residuals (fmi-ls-dae #72).

use std::cell::RefCell;

use rumoca_ir_dae as dae;
use rumoca_ir_solve as solve;
use rumoca_phase_structural::{self as structural, UnknownId};
use solve::fmi::{
    FmiAttributeInput, FmiAttributeKind, FmiDaeMode, FmiDaeModeError, FmiDaeResidual,
    FmiParameterAttributes,
};

use crate::LowerError;
use crate::layout::lower_layout_with_arithmetic;

use super::continuous_rows::family_row_sources;
use super::scalar::{FunctionConditionalOwnerRegistry, ScalarCompiler};
use super::{ContinuousRowIndex, LoweredLayout, MatchingRows, ScalarRowSource, scalar_count};
use super::{index_continuous_rows, structural_matching};

/// The fmi-ls-dae DAE mode of the primary `problem` lowered from `prepared`
/// for the scalar profile. Only an fmi-ls-dae export asks for it: the layout,
/// the matching and the row index are derived again from the same prepared
/// system, and the residual owners are compiled here, not with every model.
pub(crate) fn prepare_fmi_dae_mode(
    prepared: structural::PreparedSystem<'_, '_>,
    problem: &solve::SolveProblem,
    call_arithmetic: solve::SolveArithmeticProfile,
) -> solve::fmi::FmiDaeModeOutcome {
    let structural::PreparedSystem {
        view,
        manifold,
        structural,
        ..
    } = prepared;
    let failed = |error: LowerError| solve::fmi::FmiDaeModeError::new(error.to_string());
    let profile = crate::RefreshProfile::Scalar;
    let mut lowered = lower_layout_with_arithmetic(
        view,
        crate::SolveModelArithmetic {
            rows: problem.row_arithmetic,
            calls: call_arithmetic,
        },
    )
    .map_err(failed)?;
    lowered.refresh_profile = profile;
    lowered.assertion_roots = crate::layout::AssertionRoots::of_product(
        profile,
        lowered.solve_layout.state_scalar_count(),
    );
    let structural = structural_matching(view, &lowered, structural.as_ref()).map_err(failed)?;
    let derivatives = index_continuous_rows(
        view,
        &structural.rows,
        &structural.algebraic_blocks,
        &lowered,
    )
    .map_err(failed)?;
    // What each state derivative reads, for the dependencies of the DAE mode.
    let derivative_reads =
        rumoca_eval_solve::to_scalar_program_block(&problem.continuous.derivative_rhs)
            .ok()
            .and_then(|block| solve::fmi::FmiDaeReads::of_block(&block));
    let mode = lower_fmi_dae_mode(view, &lowered, &structural.rows, &derivatives, manifold)?;
    // A detached scalar host predates this request. A newly allocated
    // owner index cannot identify a member of the host's frozen table.
    if !lowered.pure_calls.borrow_mut().finish().owners().is_empty() {
        return Err(FmiDaeModeError::new(
            "this DAE mode needs joint call ownership; use lower_fmi_dae_solve_model",
        ));
    }
    Ok(mode.with_derivative_reads(derivative_reads))
}

/// The scalar rows of one owner, its tensor shape and its span.
struct OwnerRows<'dae> {
    rows: Vec<ScalarRowSource<'dae>>,
    dimensions: Vec<usize>,
    span: rumoca_core::Span,
}

impl<'dae> LoweredLayout<'dae> {
    /// DAE residuals and parameter attributes can introduce owners not required
    /// by the ordinary executable. Issue them on the primary layout and matching
    /// before closing its call table. No DAE lowering runs for an ordinary host.
    pub(super) fn finish_calls(
        &self,
        mode: Option<&mut Option<solve::fmi::FmiDaeModeOutcome>>,
        view: dae::DaeView<'dae>,
        structural: &super::StructuralMatching<'dae>,
        derivatives: &ContinuousRowIndex<'dae>,
        manifold: &[dae::ExprId<'dae>],
    ) -> solve::SolvePureCallTable {
        if let Some(outcome) = mode {
            *outcome = Some(lower_fmi_dae_mode(
                view,
                self,
                &structural.rows,
                derivatives,
                manifold,
            ));
        }
        self.pure_calls.borrow_mut().finish()
    }
}
fn lower_fmi_dae_mode<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
    matching: &MatchingRows<'dae>,
    derivatives: &ContinuousRowIndex<'dae>,
    manifold: &[dae::ExprId<'dae>],
) -> Result<FmiDaeMode, FmiDaeModeError> {
    if !manifold.is_empty() {
        return Err(FmiDaeModeError::new(
            "index reduction retained state-manifold rows; fmi-ls-dae 1.0.0-alpha.1 \
             exposes index-1 DAEs only",
        ));
    }
    // Residuals: the continuous owners whose rows are all matched to
    // algebraic unknowns; an owner matched to state derivatives stays in f_der.
    let mut owners = Vec::new();
    let mut row = 0usize;
    for owner in view.continuous_owners() {
        let rows = match owner {
            dae::ContinuousOwnerView::Residual { equation, .. } => {
                residual_rows(view, equation.residual(), equation.provenance().span())
            }
            dae::ContinuousOwnerView::Structured { family, .. } => family_rows(view, family),
        }?;
        let matched = (row..row + rows.rows.len())
            .map(|r| matching.get(&r))
            .collect::<Vec<_>>();
        row += rows.rows.len();
        let algebraic =
            |unknown: &Option<UnknownId<'_>>| matches!(unknown, Some(UnknownId::Algebraic { .. }));
        let derivative =
            |unknown: &Option<UnknownId<'_>>| matches!(unknown, Some(UnknownId::Derivative { .. }));
        if rows.rows.is_empty() {
            // An empty array equation owns no residual.
        } else if matched.iter().all(algebraic) {
            owners.push(rows);
        } else if !matched.iter().all(derivative) {
            return Err(FmiDaeModeError::new(format!(
                "the equation at {:?} is not matched to state derivatives alone nor to \
                 algebraic variables alone",
                rows.span
            )));
        }
    }
    let residual_owners = owners.len();
    for owner in view.initialization_owners() {
        let rows = match owner {
            dae::InitializationOwnerView::Residual { equation, .. } => {
                residual_rows(view, equation.residual(), equation.provenance().span())
            }
            dae::InitializationOwnerView::Structured { family, .. } => family_rows(view, family),
        }?;
        if !rows.rows.is_empty() {
            owners.push(rows);
        }
    }
    let (owners, programs) = compile(view, layout, derivatives, owners)?;
    let algebraic_names = view
        .variables()
        .filter(|(_, variable)| {
            // An empty array has no FMI variable and no residual scalar.
            variable.scalar_count() > 0
                && matches!(
                    variable.role(),
                    dae::VariableRole::Algebraic | dae::VariableRole::Output
                )
        })
        .map(|(_, variable)| variable.name().to_string())
        .collect();
    let attributes = lower_parameter_attributes(view, layout)?;
    let storage = (layout.layout.y_scalars(), layout.layout.p_scalars());
    FmiDaeMode::construct(owners, residual_owners, programs, algebraic_names, storage)
        .map(|mode| mode.with_parameter_attributes(attributes))
}

/// The attribute programs of com.yacoda.fmi-ls-param-attr: one program per
/// `min`, `max`, `nominal` or `start` of a continuous variable, its outputs
/// the expression's scalars. The component decides which need an attribute
/// variable (FmiParameterAttributes::resolve).
fn lower_parameter_attributes<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
) -> Result<FmiParameterAttributes, FmiDaeModeError> {
    let mut inputs = Vec::new();
    let mut programs = Vec::new();
    let mut spans = Vec::new();
    let mut first_output = 0usize;
    for (_, variable) in view.variables() {
        if variable.scalar_count() == 0
            || !matches!(
                variable.role(),
                dae::VariableRole::State
                    | dae::VariableRole::Algebraic
                    | dae::VariableRole::Output
                    | dae::VariableRole::Input
            )
        {
            continue;
        }
        let attributes = [
            (FmiAttributeKind::Min, variable.minimum()),
            (FmiAttributeKind::Max, variable.maximum()),
            (FmiAttributeKind::Nominal, variable.nominal()),
            (FmiAttributeKind::Start, variable.start()),
        ];
        for (kind, expression) in attributes {
            let Some(expression) = expression else {
                continue;
            };
            let Some(node) = view.expression(expression) else {
                continue;
            };
            let parameter = match node.operation() {
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::Parameter(parameter)) => {
                    view.variable(parameter.into())
                        .map(|parameter| parameter.name().to_string())
                }
                _ => None,
            };
            let scalar_count = scalar_count(view, expression);
            let span = node.provenance().span();
            // An attribute that cannot be lowered keeps its literal.
            let Ok(program) = ScalarCompiler::new(view, layout, None)
                .program_outputs((0..scalar_count).map(|scalar| (expression, scalar)))
            else {
                continue;
            };
            let reads_parameters =
                solve::StructuralPattern::derive_execution_p_dependency_union(&program, Some(span))
                    .map_or(true, |reads| !reads.is_empty());
            inputs.push(FmiAttributeInput {
                target: variable.name().to_string(),
                kind,
                parameter,
                first_output,
                scalar_count,
                reads_parameters,
            });
            programs.push(program);
            spans.push(span);
            first_output += scalar_count;
        }
    }
    let block = solve::ScalarProgramBlock::with_program_spans(programs, spans)
        .map_err(|error| FmiDaeModeError::new(error.to_string()))?;
    Ok(FmiParameterAttributes::new(inputs, block))
}

/// The expression of which `rows` are all scalars, in order.
fn complete_expression<'dae>(
    view: dae::DaeView<'dae>,
    rows: &[ScalarRowSource<'dae>],
) -> Option<dae::ExprId<'dae>> {
    let expression = rows.first()?.expression;
    let complete = rows.len() == scalar_count(view, expression)
        && rows
            .iter()
            .enumerate()
            .all(|(scalar, row)| row.expression == expression && row.scalar == scalar);
    complete.then_some(expression)
}

/// A residual equation keeps the shape of its residual expression.
fn residual_rows<'dae>(
    view: dae::DaeView<'dae>,
    residual: dae::ExprId<'dae>,
    span: rumoca_core::Span,
) -> Result<OwnerRows<'dae>, FmiDaeModeError> {
    let dimensions = view
        .expression(residual)
        .ok_or_else(|| {
            FmiDaeModeError::new(format!(
                "the residual expression at {span:?} does not resolve"
            ))
        })?
        .value_type()
        .dimensions()
        .iter()
        .map(|&extent| extent as usize)
        .collect();
    let rows = (0..scalar_count(view, residual))
        .map(|scalar| ScalarRowSource {
            expression: residual,
            scalar,
            domain_point: None,
        })
        .collect();
    Ok(OwnerRows {
        rows,
        dimensions,
        span,
    })
}

/// A structured family (a `for` equation) has the shape of its index domain
/// when every point owns one scalar; otherwise it is a flat run of rows.
fn family_rows<'dae>(
    view: dae::DaeView<'dae>,
    family: dae::StructuredFamilyView<'dae>,
) -> Result<OwnerRows<'dae>, FmiDaeModeError> {
    let span = family.provenance().span();
    let mut rows = family_row_sources(view, family);
    // A family that projects one array expression row-major, and whose body
    // reads no binder, is that expression: without domain points it is
    // compiled once (see `compile`), as the continuous lowering does.
    let projects_one_expression = family.bodies().len() == 1
        && family.scalar_view() == rumoca_core::ComprehensionScalarView::RowMajorProjection
        && rows.first().is_some_and(|row| {
            view.expression(row.expression)
                .is_some_and(|body| body.binder_domain().is_none())
        });
    if projects_one_expression {
        for row in &mut rows {
            row.domain_point = None;
        }
    }
    let domain = view.domain(family.domain()).ok_or_else(|| {
        FmiDaeModeError::new(format!("the family domain at {span:?} does not resolve"))
    })?;
    let dimensions = if rows.len() == domain.scalar_count() as usize {
        domain
            .extents()
            .iter()
            .map(|&extent| extent as usize)
            .collect()
    } else {
        vec![rows.len()]
    };
    Ok(OwnerRows {
        rows,
        dimensions,
        span,
    })
}

/// One program per owner without domain points (a residual equation); one
/// program per row of a structured family, as each row binds its own index
/// values. The outputs are dense, owner after owner.
fn compile<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
    derivatives: &ContinuousRowIndex<'dae>,
    owners: Vec<OwnerRows<'dae>>,
) -> Result<(Vec<FmiDaeResidual>, solve::ScalarProgramBlock), FmiDaeModeError> {
    let registry = RefCell::new(FunctionConditionalOwnerRegistry::default());
    let compiler = |point: Option<(dae::DomainId<'dae>, &[i64])>| {
        ScalarCompiler::new(view, layout, point)
            .with_function_conditional_owners(&registry)
            .with_derivative_definitions(derivatives)
    };
    let mut programs = Vec::new();
    let mut spans = Vec::new();
    let mut residuals = Vec::with_capacity(owners.len());
    let mut first_output = 0usize;
    for owner in owners {
        let failed = |error: crate::LowerError| {
            FmiDaeModeError::new(format!(
                "the residual at {:?} cannot be lowered: {error}",
                owner.span
            ))
        };
        if owner.rows.iter().all(|row| row.domain_point.is_none()) {
            // A complete array or record expression is compiled once, so a
            // call it contains is not packed again for every scalar.
            let program = match complete_expression(view, &owner.rows) {
                Some(expression) => compiler(None).aggregate_program([expression]),
                None => compiler(None)
                    .program_outputs(owner.rows.iter().map(|row| (row.expression, row.scalar))),
            };
            programs.push(program.map_err(failed)?);
            spans.push(owner.span);
        } else {
            for row in &owner.rows {
                let point = row
                    .domain_point
                    .as_ref()
                    .map(|(domain, values)| (*domain, values.as_slice()));
                programs.push(
                    compiler(point)
                        .program(row.expression, row.scalar)
                        .map_err(failed)?,
                );
                spans.push(owner.span);
            }
        }
        residuals.push(FmiDaeResidual {
            dimensions: owner.dimensions,
            first_output,
            scalar_count: owner.rows.len(),
            span: owner.span,
            dependencies: None,
        });
        first_output += owner.rows.len();
    }
    let block = solve::ScalarProgramBlock::with_program_spans(programs, spans)
        .map_err(|error| FmiDaeModeError::new(error.to_string()))?;
    Ok((residuals, block))
}
