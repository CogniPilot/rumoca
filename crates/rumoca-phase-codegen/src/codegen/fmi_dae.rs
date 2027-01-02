//! Template projection of a component's fmi-ls-dae DAE mode.
//!
//! The value is present for every FMI component. `available` is false, with
//! the reason, when the lowering issued no DAE mode; the fmi-ls-dae target
//! refuses such a model instead of degrading.
//!
//! The residuals and the initial equations share one program block and one
//! storage run, residuals first; the initial residuals of fmi-ls-dae #72 are
//! the whole run. Each owner carries its value reference; its dependencies
//! are the component's, mapped to value references.

use std::collections::BTreeSet;
use std::sync::Arc;

use minijinja::Value;
use rumoca_ir_solve::ScalarProgramBlock;
use rumoca_ir_solve::fmi::{
    FmiAttributeSource, FmiCCodegenView, FmiDaeDependencies, FmiDaeMode, fmi_attribute_literal,
};

use super::scalar_program_plan::{RegisterNumbering, ScalarProgramPlan};
use crate::errors::CodegenError;

/// Keep precisely the programs printed by this projection alive for
/// reachability, entry demand and workspace preparation.
pub(super) struct DaePrograms {
    pub(super) value: Value,
    pub(super) blocks: Vec<Arc<ScalarProgramBlock>>,
    pub(super) directional: bool,
}

/// The template value `dae_mode`.
pub(super) fn value(component: &FmiCCodegenView) -> Result<DaePrograms, CodegenError> {
    let mut blocks = Vec::new();
    let mode = match component.dae_mode() {
        Ok(mode) => mode,
        Err(error) => {
            let value = minijinja::context! { available => false, reason => error.reason() };
            return Ok(DaePrograms {
                value,
                blocks,
                directional: false,
            });
        }
    };
    // Value references follow FmiCCodegenView::dae_value_reference_base: the
    // owners in order, then the switch.
    let base = component.dae_value_reference_base().ok_or_else(|| {
        CodegenError::template("the FMI value references of the DAE mode exceed 32 bits")
    })?;
    let owners = mode
        .residuals()
        .iter()
        .chain(mode.initial_equations())
        .zip(base..)
        .map(|(owner, value_reference)| {
            minijinja::context! {
                dimensions => owner.dimensions,
                first_output => owner.first_output,
                scalar_count => owner.scalar_count,
                value_reference => value_reference,
                dependencies => owner.dependencies.as_ref().map(|d| value_references(component, d)),
            }
        })
        .collect::<Vec<_>>();
    let (residuals, initial_equations) = owners.split_at(mode.residuals().len());
    let derivative_rhs =
        rumoca_eval_solve::to_scalar_program_block(&component.problem().continuous.derivative_rhs);
    let derivative_dependencies = mode
        .derivative_dependencies()
        .iter()
        .map(|(_, dependencies)| Some(value_references(component, dependencies.as_ref()?)))
        .collect::<Option<Vec<_>>>();
    let (tangents, directional) = tangents(component, mode, derivative_rhs.ok(), &mut blocks)?;
    let value = minijinja::context! {
        available => true,
        residuals => residuals,
        initial_equations => initial_equations,
        residual_scalars => mode.residual_scalar_count(),
        scalars => mode.scalar_count(),
        programs => plan(mode.programs().clone(), &mut blocks)?,
        switch => base + u32::try_from(owners.len()).expect("FMI value references fit in u32"),
        parameter_attributes => parameter_attributes(
            component,
            mode,
            base + u32::try_from(owners.len()).expect("FMI value references fit in u32") + 1,
            &mut blocks,
        )?,
        algebraic_variables => mode.algebraic_variables(),
        initial_algebraic_variables => mode.initial_algebraic_variables(),
        derivative_dependencies => derivative_dependencies,
        tangents => tangents,
    };
    Ok(DaePrograms {
        value,
        blocks,
        directional,
    })
}

/// The attribute variables of com.yacoda.fmi-ls-param-attr. A parameter
/// keeps its value reference; a calculated or constant attribute variable is
/// added after the switch, its value computed by the attribute programs into
/// one storage run. `annotations` has one list per FMI variable: the
/// annotation elements of that target.
fn parameter_attributes(
    component: &FmiCCodegenView,
    mode: &FmiDaeMode,
    first_value_reference: u32,
    blocks: &mut Vec<Arc<ScalarProgramBlock>>,
) -> Result<Value, CodegenError> {
    let attributes = mode.parameter_attributes();
    let variables = component.variables();
    let mut annotations = vec![Vec::new(); variables.len()];
    let mut added = Vec::new();
    let mut value_reference = first_value_reference;
    for attribute in attributes.attributes() {
        let target = &variables[attribute.target];
        let (element, literal) = attribute.kind.names();
        let vr = match attribute.source {
            FmiAttributeSource::Variable(parameter) => variables[parameter].value_reference_fmi3(),
            FmiAttributeSource::Calculated | FmiAttributeSource::Constant => {
                let constant = attribute.source == FmiAttributeSource::Constant;
                added.push(minijinja::context! {
                    name => format!("__{literal}({})", target.name()),
                    value_reference => value_reference,
                    constant => constant,
                    start => constant.then(|| fmi_attribute_literal(target, attribute.kind)).flatten(),
                    dimensions => if attribute.scalar_count > 1 { target.dimensions().to_vec() } else { Vec::new() },
                    first_output => attribute.first_output,
                    scalar_count => attribute.scalar_count,
                });
                value_reference += 1;
                value_reference - 1
            }
        };
        annotations[attribute.target]
            .push(minijinja::context! { element => element, value_reference => vr });
    }
    Ok(minijinja::context! {
        programs => plan(attributes.programs().clone(), blocks)?,
        scalars => attributes.programs().output_count(),
        variables => added,
        annotations => annotations,
    })
}

fn plan(
    block: ScalarProgramBlock,
    blocks: &mut Vec<Arc<ScalarProgramBlock>>,
) -> Result<Value, CodegenError> {
    let block = Arc::new(block);
    blocks.push(Arc::clone(&block));
    Ok(Value::from_object(ScalarProgramPlan::new(
        block,
        RegisterNumbering::CKernel,
    )?))
}

/// The value references of the knowns in `dependencies`, ascending; time is
/// the independent variable, value reference 0.
fn value_references(component: &FmiCCodegenView, dependencies: &FmiDaeDependencies) -> Vec<u32> {
    let variables = component.variables();
    dependencies
        .time
        .then_some(0)
        .into_iter()
        .chain(
            dependencies
                .variables
                .iter()
                .map(|&variable| variables[variable].value_reference_fmi3()),
        )
        .collect::<BTreeSet<_>>()
        .into_iter()
        .collect()
}

/// Forward-mode tangents of the DAE mode over the seed `[solver Y | P | time]`:
/// the state derivatives and the residual run. In DAE mode the algebraic
/// variables are knowns, so a directional derivative is the partial
/// derivative of these explicit programs; no tangent passes through an
/// algebraic solve.
fn tangents(
    component: &FmiCCodegenView,
    mode: &FmiDaeMode,
    derivative_rhs: Option<ScalarProgramBlock>,
    blocks: &mut Vec<Arc<ScalarProgramBlock>>,
) -> Result<(Value, bool), CodegenError> {
    let layout = &component.problem().layout;
    let (y_len, p_len) = (layout.y_scalars(), layout.p_scalars());
    let derive = |block: &ScalarProgramBlock| {
        rumoca_eval_solve::ad::lower_scalar_program_block_full_time_jvp(block, y_len, p_len).ok()
    };
    let Some((rhs, residuals)) = derivative_rhs
        .as_ref()
        .and_then(|rhs| Some((derive(rhs)?, derive(mode.programs())?)))
    else {
        return Ok((minijinja::context! { available => false }, false));
    };
    Ok((
        minijinja::context! {
            available => true,
            y_len => y_len,
            p_len => p_len,
            rhs => plan(rhs, blocks)?,
            residuals => plan(residuals, blocks)?,
        },
        true,
    ))
}
