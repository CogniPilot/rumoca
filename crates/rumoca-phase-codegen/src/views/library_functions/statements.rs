//! Source-ordered statements. The assigned set at a join is the intersection
//! of the incoming sets. A finite loop may execute zero times.

use crate::CodegenError;
use rumoca_core::{
    BuiltinFunction, Expression as Expr, ForIndex, IndexBinderProvenance, Literal, OpUnary, Span,
    Statement, StatementBlock, Subscript,
};
use serde::Serialize;

use super::{Checked, Role, Scalar, Scope, Value, calls::Invocation, unsupported};

#[derive(Serialize)]
#[serde(tag = "kind")]
pub(super) enum Step {
    Invoke {
        invocation: Box<Invocation>,
    },
    Update {
        slot: usize,
        indices: Vec<Value>,
        value: Value,
    },
    Fill {
        slot: usize,
        value: Value,
        extents: Vec<Value>,
    },
    Copy {
        slot: usize,
        source: usize,
    },
    Reuse,
    Break,
    For {
        binder: usize,
        start: Value,
        end: Value,
        descending: bool,
        low_has_predecessor: bool,
        body: Vec<Self>,
    },
    If {
        branches: Vec<Branch>,
        otherwise: Vec<Self>,
    },
}

#[derive(Serialize)]
pub(super) struct Branch {
    condition: Value,
    body: Vec<Step>,
}

impl Scope<'_, '_> {
    pub(super) fn block(&mut self, body: &[Statement], outer: bool) -> Checked<Vec<Step>> {
        body.iter()
            .map(|statement| self.statement(statement, outer))
            .collect()
    }

    fn statement(&mut self, statement: &Statement, outer: bool) -> Checked<Step> {
        let at = statement.source_span().ok_or_else(|| {
            CodegenError::template("unsupported-feature:library-function.missing-provenance")
        })?;
        match statement {
            Statement::Assignment { comp, value, .. } => {
                let [part] = comp.parts() else {
                    return Err(unsupported(at, "compound-target"));
                };
                let id = self.find(Some(part.def_id), at)?;
                self.assign(id, &part.subs, value, at, outer)
            }
            Statement::FunctionCall {
                comp,
                args,
                outputs,
                ..
            } => {
                let targets = outputs
                    .iter()
                    .map(|output| {
                        output
                            .as_ref()
                            .map(|target| self.destination(target, at))
                            .transpose()
                    })
                    .collect::<Checked<Vec<_>>>()?;
                self.invoke(comp, args, &targets, at)
            }
            Statement::For {
                indices, equations, ..
            } => {
                let [index] = indices.as_slice() else {
                    return Err(unsupported(at, "binder-count"));
                };
                self.iteration(index, equations, at)
            }
            Statement::If {
                cond_blocks,
                else_block,
                ..
            } if !cond_blocks.is_empty() => {
                self.branch(cond_blocks, else_block.as_deref().unwrap_or_default(), at)
            }
            Statement::Break { .. }
                if self
                    .ids
                    .values()
                    .any(|&id| self.slots[id].role == Role::Binder) =>
            {
                Ok(Step::Break)
            }
            _ => Err(unsupported(at, "statement")),
        }
    }

    pub(super) fn assign(
        &mut self,
        id: usize,
        subs: &[Subscript],
        expr: &Expr,
        at: Span,
        outer: bool,
    ) -> Checked<Step> {
        if !matches!(self.slots[id].role, Role::Output | Role::Local) {
            return Err(unsupported(at, "read-only-target"));
        }
        self.slots[id].literal_table = false;
        if subs.is_empty() && !self.slots[id].shape.is_empty() {
            return self.initialize_array(id, expr, at, outer);
        }
        if !subs.is_empty() {
            self.read(id, at)?;
        }
        let indices = self.indices(id, subs, at)?;
        let value = self.expr(expr)?.expect(self.slots[id].scalar, at)?;
        self.assigned.insert(id);
        Ok(Step::Update {
            slot: self.slots[id].storage,
            indices,
            value,
        })
    }

    fn initialize_array(&mut self, id: usize, expr: &Expr, at: Span, outer: bool) -> Checked<Step> {
        match expr {
            Expr::FunctionCall {
                name,
                args,
                is_constructor: false,
                ..
            } if !self.slots[id].by_value => self.invoke(name, args, &[Some(id)], at),
            Expr::VarRef {
                name, subscripts, ..
            } if outer && !self.assigned.contains(&id) && !self.slots[id].by_value => {
                let source = self.reference(name, subscripts, at)?;
                let input = self.read(source, at)?;
                let output = &self.slots[id];
                if input.role != Role::Input
                    || input.shape != output.shape
                    || input.scalar != output.scalar
                {
                    return Err(unsupported(at, "array-transfer"));
                }
                self.assigned.insert(id);
                if self.slots[id].role == Role::Local {
                    return Ok(Step::Copy { slot: id, source });
                }
                self.slots[source].reused = true;
                self.slots[id].storage = source;
                Ok(Step::Reuse)
            }
            Expr::BuiltinCall {
                function: BuiltinFunction::Fill,
                args,
                ..
            } => {
                let Some((element, shape)) = args.split_first() else {
                    return Err(unsupported(at, "empty-fill"));
                };
                if shape.len() != self.slots[id].shape.len() {
                    return Err(unsupported(at, "fill-rank"));
                }
                let value = self.expr(element)?.expect(self.slots[id].scalar, at)?;
                let extents = shape
                    .iter()
                    .map(|x| self.expr(x)?.expect(Scalar::Integer, at))
                    .collect::<Checked<_>>()?;
                self.assigned.insert(id);
                Ok(Step::Fill {
                    slot: self.slots[id].storage,
                    value,
                    extents,
                })
            }
            _ if self.slots[id].by_value => {
                let value = self.expr(expr)?;
                let result = &self.slots[id];
                if value.scalar != result.scalar || value.shape != result.shape {
                    return Err(unsupported(at, "assignment-shape"));
                }
                self.assigned.insert(id);
                Ok(Step::Update {
                    slot: id,
                    indices: Vec::new(),
                    value,
                })
            }
            _ => Err(unsupported(at, "array-initializer")),
        }
    }

    fn branch(
        &mut self,
        blocks: &[StatementBlock],
        otherwise: &[Statement],
        at: Span,
    ) -> Checked<Step> {
        let incoming = self.assigned.clone();
        let mut exits = Vec::with_capacity(blocks.len());
        let mut branches = Vec::with_capacity(blocks.len());
        for branch in blocks {
            let condition = self.expr(&branch.cond)?.expect(Scalar::Boolean, at)?;
            let body = self.block(&branch.stmts, false)?;
            branches.push(Branch { condition, body });
            exits.push(std::mem::replace(&mut self.assigned, incoming.clone()));
        }
        let otherwise = self.block(otherwise, false)?;
        self.assigned
            .retain(|id| exits.iter().all(|exit| exit.contains(id)));
        Ok(Step::If {
            branches,
            otherwise,
        })
    }

    fn iteration(&mut self, index: &ForIndex, body: &[Statement], at: Span) -> Checked<Step> {
        let IndexBinderProvenance::Source(id) = index.binder else {
            return Err(unsupported(at, "generated-index"));
        };
        let Expr::Range {
            start, end, step, ..
        } = &index.range
        else {
            return Err(unsupported(at, "range"));
        };
        let start = self.expr(start)?.expect(Scalar::Integer, at)?;
        let end = self.expr(end)?.expect(Scalar::Integer, at)?;
        let descending = direction(step.as_deref(), at)?;
        let low = if descending { &end } else { &start };
        let low_has_predecessor = low.has_predecessor();
        let binder = self.bind(Some(id), Scalar::Integer, Role::Binder, at)?;
        let incoming = self.assigned.clone();
        self.assigned.insert(binder);
        let body = self.block(body, false)?;
        self.assigned = incoming;
        self.ids.shift_remove(&id);
        Ok(Step::For {
            binder,
            start,
            end,
            descending,
            low_has_predecessor,
            body,
        })
    }
}

fn direction(step: Option<&Expr>, at: Span) -> Checked<bool> {
    match step {
        None
        | Some(Expr::Literal {
            value: Literal::Integer(1),
            ..
        }) => Ok(false),
        Some(Expr::Literal {
            value: Literal::Integer(-1),
            ..
        }) => Ok(true),
        Some(Expr::Unary {
            op: OpUnary::Minus,
            rhs,
            ..
        }) if matches!(
            &**rhs,
            Expr::Literal {
                value: Literal::Integer(1),
                ..
            }
        ) =>
        {
            Ok(true)
        }
        _ => Err(unsupported(at, "range-step")),
    }
}
