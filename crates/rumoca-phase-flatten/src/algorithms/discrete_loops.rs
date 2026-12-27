//! A discrete model section with ordered exits can use the existing checked
//! function loop when it closes over plain discrete inputs (SPEC_0040 FLAT-C10).
//! Every optional proof is local to the candidate. On failure the original
//! statements still reach the model algorithm validator unchanged.

mod body;

use rumoca_core::{
    BuiltinFunction, Causality, ComponentReference, EffectiveType, Expression, Function,
    FunctionInstanceId, FunctionParam, InstanceId, OpBinary, Reference, ResolvedFunctionReference,
    Span, Statement, VarName, Variability, component_ref_to_base_reference,
};
use rumoca_ir_flat as flat;

pub(crate) fn outline(flat: &mut flat::Model) {
    if !flat.algorithms.iter().any(|a| has_break(&a.statements)) {
        return;
    }
    let mut last = flat
        .functions
        .values()
        .filter_map(|f| f.instance_id)
        .map(|id| id.index())
        .max();
    for algorithm in std::mem::take(&mut flat.algorithms) {
        let next = last.map_or(Some(0), |value| value.checked_add(1));
        let Some((id, plan)) = next.and_then(|id| {
            let plan = plan_section(flat, &algorithm, FunctionInstanceId::new(id))?;
            Some((id, plan))
        }) else {
            flat.algorithms.push(algorithm);
            continue;
        };
        last = Some(id);
        let Section {
            function,
            call,
            copy,
        } = plan;
        flat.functions.insert(function.name.clone(), function);
        flat.equations.push(call);
        flat.equations.extend(copy);
    }
}

fn has_break(statements: &[Statement]) -> bool {
    statements.iter().any(|statement| match statement {
        Statement::Break { .. } => true,
        Statement::For { equations, .. } => has_break(equations),
        Statement::If {
            cond_blocks,
            else_block,
            ..
        } => {
            cond_blocks.iter().any(|block| has_break(&block.stmts))
                || else_block.as_deref().is_some_and(has_break)
        }
        _ => false,
    })
}

struct Section {
    function: Function,
    call: flat::Equation,
    copy: Option<flat::Equation>,
}

fn plan_section(
    flat: &flat::Model,
    algorithm: &flat::Algorithm,
    id: FunctionInstanceId,
) -> Option<Section> {
    if !has_break(&algorithm.statements) {
        return None;
    }
    let (statements, copy) = terminal_copy(flat, algorithm)?;
    let mut targets = Vec::new();
    for reference in rumoca_core::extract_algorithm_outputs(statements) {
        let variable = flat.variables.get(reference.var_name())?;
        if !writable(variable) || variable.connected {
            return None;
        }
        if !targets
            .iter()
            .any(|target: &Target<'_>| target.variable.instance_id == variable.instance_id)
        {
            targets.push(Target::new(flat, variable, reference, targets.len())?);
        }
    }
    if targets.len() < 2
        || !targets
            .iter()
            .any(|target| !target.variable.dims.is_empty())
    {
        return None;
    }
    let span = algorithm.span;
    let mut function = Function::new(fresh_name(flat, id), span);
    function.instance_id = Some(id);
    let arguments = body::close(
        flat,
        &targets,
        &mut function,
        statements,
        copy.as_ref().map(|c| c.target),
    )?;
    let mut elements = Vec::new();
    let mut count = 0_usize;
    for target in targets {
        count = count.checked_add(scalar_count(target.variable)?)?;
        elements.push(read(target.receiver, span));
        function.add_output(target.output);
    }
    let name = Reference::generated(function.name.as_str()).with_resolved_function(
        ResolvedFunctionReference {
            instance_id: id,
            base_part_count: 0,
            transitively_non_replaceable: false,
        },
    );
    let call = equation(
        algorithm,
        Expression::Tuple { elements, span },
        Expression::FunctionCall {
            name,
            args: arguments,
            is_constructor: false,
            span,
        },
        span,
        count,
    );
    Some(Section {
        function,
        call,
        copy: copy.map(|c| c.equation),
    })
}

fn fresh_name(flat: &flat::Model, id: FunctionInstanceId) -> String {
    let mut name = format!("__ordered_loop_{}", id.index());
    while flat.functions.contains_key(&VarName::new(&name)) {
        name.push('_');
    }
    name
}

fn writable(variable: &flat::Variable) -> bool {
    matches!(
        variable.variability,
        Variability::Empty | Variability::Discrete(_)
    ) && !matches!(variable.causality, Causality::Input(_))
        && !variable.flow
        && !variable.stream
}

fn scalar_count(variable: &flat::Variable) -> Option<usize> {
    variable
        .dims
        .iter()
        .try_fold(1_usize, |count, &extent| {
            count.checked_mul(usize::try_from(extent).ok()?)
        })
        .filter(|&count| count > 0)
}

fn discrete_type<'a>(
    flat: &'a flat::Model,
    variable: &flat::Variable,
) -> Option<&'a EffectiveType> {
    if variable.instance_id == InstanceId::UNSET {
        return None;
    }
    let ty = flat.effective_types.get(&variable.type_id)?;
    let root = ty.canonical_type();
    (root == flat.predefined_types.integer
        || root == flat.predefined_types.boolean
        || flat.enumeration_type_roots.contains(&root))
    .then_some(ty)
}

struct Target<'a> {
    variable: &'a flat::Variable,
    receiver: Reference,
    output: FunctionParam,
    local: ComponentReference,
}

impl<'a> Target<'a> {
    fn new(
        flat: &flat::Model,
        variable: &'a flat::Variable,
        receiver: Reference,
        ordinal: usize,
    ) -> Option<Self> {
        let mut part = receiver.component_ref()?.parts().last()?.clone();
        part.ident = format!("__result_{ordinal}");
        let output = parameter(flat, variable, &part.ident)?.with_def_id(part.def_id);
        let local = ComponentReference::construct(true, part.span, vec![part]).ok()?;
        Some(Self {
            variable,
            receiver: receiver.with_instance_id(variable.instance_id),
            output,
            local,
        })
    }
}

fn parameter(flat: &flat::Model, variable: &flat::Variable, name: &str) -> Option<FunctionParam> {
    let ty = discrete_type(flat, variable)?;
    Some(FunctionParam::new(
        name,
        flat.variable_type_names.get(&variable.name)?.as_str(),
        ty.clone(),
        variable.source_span,
    ))
}

struct CopyOut {
    target: InstanceId,
    equation: flat::Equation,
}

/// A final whole-output copy can stay with its connections. Its destination
/// must have no other assignment or read in the outlined section.
fn terminal_copy<'a>(
    flat: &flat::Model,
    algorithm: &'a flat::Algorithm,
) -> Option<(&'a [Statement], Option<CopyOut>)> {
    let statements = algorithm.statements.as_slice();
    let [
        prefix @ ..,
        Statement::Assignment {
            comp,
            value: value @ Expression::VarRef {
                name, subscripts, ..
            },
            span,
        },
    ] = statements
    else {
        return Some((statements, None));
    };
    let destination = component_ref_to_base_reference(comp);
    let variable = flat.variables.get(destination.var_name())?;
    if !variable.connected && !matches!(variable.causality, Causality::Output(_)) {
        return Some((statements, None));
    }
    if !writable(variable)
        || comp.parts().iter().any(|p| !p.subs.is_empty())
        || !subscripts.is_empty()
    {
        return None;
    }
    let source = flat.variables.get(name.var_name())?;
    if name
        .instance_id()
        .is_some_and(|id| id != source.instance_id)
    {
        return None;
    }
    let outputs = rumoca_core::extract_algorithm_outputs(prefix);
    let owns = |id| {
        outputs.iter().any(|receiver| {
            flat.variables
                .get(receiver.var_name())
                .is_some_and(|v| v.instance_id == id)
        })
    };
    if !owns(source.instance_id)
        || owns(variable.instance_id)
        || variable.dims != source.dims
        || discrete_type(flat, variable)?.canonical_type()
            != discrete_type(flat, source)?.canonical_type()
    {
        return None;
    }
    let equation = equation(
        algorithm,
        read(destination.with_instance_id(variable.instance_id), *span),
        value.clone(),
        *span,
        scalar_count(variable)?,
    );
    Some((
        prefix,
        Some(CopyOut {
            target: variable.instance_id,
            equation,
        }),
    ))
}

fn equation(
    algorithm: &flat::Algorithm,
    lhs: Expression,
    rhs: Expression,
    span: Span,
    count: usize,
) -> flat::Equation {
    flat::Equation::new_array(
        Expression::Binary {
            op: OpBinary::Sub,
            lhs: Box::new(lhs),
            rhs: Box::new(rhs),
            span,
        },
        span,
        flat::EquationOrigin::Algorithm {
            component: algorithm.origin.clone(),
        },
        count,
    )
}

fn read(name: Reference, span: Span) -> Expression {
    Expression::VarRef {
        name,
        subscripts: Vec::new(),
        span,
    }
}
