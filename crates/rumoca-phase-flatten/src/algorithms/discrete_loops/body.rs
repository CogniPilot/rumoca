//! Closure conversion for the pure, discrete subset of model algorithms.
//! The generated parameters capture values, never computations from inside
//! branches. In particular an array index remains inside its source guard.

use super::*;
use rumoca_core::{
    CallResultId, ComponentRefPart, DefId, FallibleExpressionRewriter, ForIndex,
    IndexBinderProvenance, Literal, StatementBlock,
};

pub(super) fn close(
    flat: &flat::Model,
    targets: &[Target<'_>],
    function: &mut Function,
    statements: &[Statement],
    excluded: Option<InstanceId>,
) -> Option<Vec<Expression>> {
    let mut outline = Body {
        flat,
        targets,
        defined: vec![false; targets.len()],
        needs_entry: vec![false; targets.len()],
        inputs: Vec::new(),
        binder: None,
        excluded,
    };
    let body = outline.sequence(statements).ok()?;
    for (i, target) in targets.iter().enumerate() {
        if outline.needs_entry[i] || !outline.defined[i] {
            let span = target.local.span();
            let previous = Expression::BuiltinCall {
                function: BuiltinFunction::Pre,
                args: vec![read(target.receiver.clone(), span)],
                span,
            };
            let variable = target.variable;
            let entry = outline
                .input(Input::Previous(variable.instance_id), variable, previous)
                .ok()?;
            function.body.push(Statement::Assignment {
                comp: target.local.clone(),
                value: read(entry, span),
                span,
            });
        }
    }
    function.body.extend(body);
    let (params, arguments) = outline
        .inputs
        .into_iter()
        .map(|(_, param, arg)| (param, arg))
        .unzip();
    function.inputs = params;
    Some(arguments)
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Input {
    Current(InstanceId),
    Previous(InstanceId),
    Observation,
}

/// One speculative conversion. An unsupported statement or expression drops
/// this whole environment without changing Flat.
struct Body<'a> {
    flat: &'a flat::Model,
    targets: &'a [Target<'a>],
    defined: Vec<bool>,
    needs_entry: Vec<bool>,
    inputs: Vec<(Input, FunctionParam, Expression)>,
    binder: Option<DefId>,
    excluded: Option<InstanceId>,
}

struct Unsupported;

impl Body<'_> {
    fn sequence(&mut self, statements: &[Statement]) -> Result<Vec<Statement>, Unsupported> {
        statements.iter().map(|s| self.statement(s)).collect()
    }

    fn statement(&mut self, statement: &Statement) -> Result<Statement, Unsupported> {
        match statement {
            Statement::Assignment { comp, value, span } => {
                let value = self.rewrite_expression(value)?;
                let comp = self.assignment_target(comp)?;
                Ok(Statement::Assignment {
                    comp,
                    value,
                    span: *span,
                })
            }
            Statement::Break { .. } if self.binder.is_some() => Ok(statement.clone()),
            Statement::For {
                indices,
                equations,
                span,
            } => {
                let [index] = indices.as_slice() else {
                    return Err(Unsupported);
                };
                self.for_loop(index, equations, *span)
            }
            Statement::If {
                cond_blocks,
                else_block,
                span,
            } => self.conditional(cond_blocks, else_block.as_deref(), *span),
            _ => Err(Unsupported),
        }
    }

    fn assignment_target(
        &mut self,
        component: &ComponentReference,
    ) -> Result<ComponentReference, Unsupported> {
        let (leaf, prefix) = component.parts().split_last().ok_or(Unsupported)?;
        if prefix.iter().any(|part| !part.subs.is_empty()) {
            return Err(Unsupported);
        }
        let receiver = component_ref_to_base_reference(component);
        let variable = self
            .flat
            .variables
            .get(receiver.var_name())
            .ok_or(Unsupported)?;
        let index = self.target(variable.instance_id).ok_or(Unsupported)?;
        let subs = self.rewrite_subscripts(&leaf.subs)?;
        if subs.is_empty() {
            self.defined[index] = true;
        } else if !self.defined[index] {
            self.needs_entry[index] = true;
        }
        ComponentReference::construct(
            true,
            component.span(),
            vec![ComponentRefPart {
                ident: self.targets[index].output.name.clone(),
                span: leaf.span,
                def_id: leaf.def_id,
                subs,
            }],
        )
        .map_err(|_| Unsupported)
    }

    fn for_loop(
        &mut self,
        index: &ForIndex,
        equations: &[Statement],
        span: Span,
    ) -> Result<Statement, Unsupported> {
        let IndexBinderProvenance::Source(id) = index.binder else {
            return Err(Unsupported);
        };
        if self.binder.is_some()
            || !matches!(index.range, Expression::Range { .. })
            || index.ident.starts_with("__result_")
            || index.ident.starts_with("__input_")
        {
            return Err(Unsupported);
        }
        let range = self.rewrite_expression(&index.range)?;
        let incoming = self.defined.clone();
        self.binder = Some(id);
        let body = self.sequence(equations)?;
        self.binder = None;
        // A loop may be empty or exit before any assignment.
        self.defined = incoming;
        Ok(Statement::For {
            indices: vec![ForIndex {
                range,
                ..index.clone()
            }],
            equations: body,
            span,
        })
    }

    fn conditional(
        &mut self,
        blocks: &[StatementBlock],
        fallback: Option<&[Statement]>,
        span: Span,
    ) -> Result<Statement, Unsupported> {
        let incoming = self.defined.clone();
        let mut definite = vec![true; incoming.len()];
        let mut rewritten = Vec::new();
        for block in blocks {
            self.defined.clone_from(&incoming);
            let cond = self.rewrite_expression(&block.cond)?;
            let stmts = self.sequence(&block.stmts)?;
            rewritten.push(StatementBlock { cond, stmts });
            for (result, assigned) in definite.iter_mut().zip(&self.defined) {
                *result &= *assigned;
            }
        }
        self.defined = incoming;
        let else_block = fallback
            .map(|statements| self.sequence(statements))
            .transpose()?;
        for (assigned, definite) in self.defined.iter_mut().zip(definite) {
            *assigned &= definite;
        }
        Ok(Statement::If {
            cond_blocks: rewritten,
            else_block,
            span,
        })
    }

    fn target(&self, id: InstanceId) -> Option<usize> {
        self.targets
            .iter()
            .position(|t| t.variable.instance_id == id)
    }

    fn input(
        &mut self,
        key: Input,
        variable: &flat::Variable,
        value: Expression,
    ) -> Result<Reference, Unsupported> {
        if let Some((_, param, _)) = self.inputs.iter().find(|(known, _, _)| *known == key) {
            return Ok(Reference::generated(&param.name));
        }
        let name = format!("__input_{}", self.inputs.len());
        let formal = parameter(self.flat, variable, &name).ok_or(Unsupported)?;
        self.inputs.push((key, formal, value));
        Ok(Reference::generated(name))
    }

    fn local_read(&mut self, name: &Reference, span: Span) -> Result<Reference, Unsupported> {
        if self.binder.is_some()
            && name.component_ref().is_some_and(
                |component| matches!(component.parts(), [part] if Some(part.def_id) == self.binder),
            )
        {
            return Ok(name.clone());
        }
        let Some(variable) = self.flat.variables.get(name.var_name()) else {
            let declaration = name.target_def_id().ok_or(Unsupported)?;
            let ty = self
                .flat
                .type_ids_by_def_id
                .get(&declaration)
                .ok_or(Unsupported)?;
            return (self.flat.enumeration_type_roots.contains(ty)
                && self.flat.enum_literal_ordinals.contains_key(name.as_str()))
            .then(|| name.clone())
            .ok_or(Unsupported);
        };
        let id = variable.instance_id;
        if self.excluded == Some(id) || name.instance_id().is_some_and(|resolved| resolved != id) {
            return Err(Unsupported);
        }
        if let Some(index) = self.target(id) {
            if !self.defined[index] {
                self.needs_entry[index] = true;
            }
            return Ok(Reference::generated(&self.targets[index].output.name));
        }
        let reference = Reference::with_component_reference(
            variable.name.as_str(),
            variable.component_ref.clone().ok_or(Unsupported)?,
        )
        .with_instance_id(id);
        self.input(Input::Current(id), variable, read(reference, span))
    }

    fn observation(
        &mut self,
        value: &Expression,
        function: BuiltinFunction,
        args: &[Expression],
        span: Span,
    ) -> Result<Expression, Unsupported> {
        match (function, args) {
            (BuiltinFunction::Initial, []) => {}
            (
                BuiltinFunction::Pre | BuiltinFunction::Edge | BuiltinFunction::Change,
                [
                    Expression::VarRef {
                        name, subscripts, ..
                    },
                ],
            ) if subscripts.is_empty() => {
                let variable = self
                    .flat
                    .variables
                    .get(name.var_name())
                    .ok_or(Unsupported)?;
                let id = variable.instance_id;
                if self.excluded == Some(id)
                    || name.instance_id().is_some_and(|resolved| resolved != id)
                    || !variable.dims.is_empty()
                    || discrete_type(self.flat, variable).is_none()
                {
                    return Err(Unsupported);
                }
                if function == BuiltinFunction::Pre {
                    let input = self.input(Input::Previous(id), variable, value.clone())?;
                    return Ok(read(input, span));
                }
                if self.target(id).is_some() {
                    return Err(Unsupported);
                }
            }
            _ => return Err(Unsupported),
        }
        let name = format!("__input_{}", self.inputs.len());
        let boolean = self.flat.predefined_types.boolean;
        let ty = EffectiveType::new(boolean, boolean, []).map_err(|_| Unsupported)?;
        let param = FunctionParam::new(&name, "Boolean", ty, span);
        self.inputs.push((Input::Observation, param, value.clone()));
        Ok(read(Reference::generated(name), span))
    }
}

impl FallibleExpressionRewriter for Body<'_> {
    type Error = Unsupported;

    fn rewrite_expression(&mut self, expression: &Expression) -> Result<Expression, Unsupported> {
        match expression {
            Expression::VarRef {
                name,
                subscripts,
                span,
            } => Ok(Expression::VarRef {
                name: self.local_read(name, *span)?,
                subscripts: self.rewrite_subscripts(subscripts)?,
                span: *span,
            }),
            Expression::BuiltinCall {
                function,
                args,
                span,
            } => self.observation(expression, *function, args, *span),
            Expression::Literal {
                value: Literal::Integer(_) | Literal::Boolean(_),
                ..
            }
            | Expression::Binary { .. }
            | Expression::Unary { .. }
            | Expression::If { .. }
            | Expression::Array { .. }
            | Expression::Range { .. }
            | Expression::Index { .. } => self.walk_expression(expression),
            _ => Err(Unsupported),
        }
    }

    fn rewrite_call_result(&mut self, _: CallResultId, _: Span) -> Result<Expression, Unsupported> {
        Err(Unsupported)
    }
}
