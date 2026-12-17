//! Symbolically evaluate the same scalar regions the native renderer prints.

use std::collections::BTreeMap;

use rumoca_ir_solve::{SolveBinaryOperator, SolveRealFormat, SolveScalarType};

use super::super::expression::{Cell, Expressions, Value};
use super::{Index, LoopProgram, Predicate, Real, Step};

const REAL: SolveScalarType = SolveScalarType::Real {
    format: SolveRealFormat::Binary64,
};

pub(in crate::packed_substitution) struct Completed {
    pub(in crate::packed_substitution) outputs: Vec<Value>,
    pub(in crate::packed_substitution) guards: Vec<(Cell, bool)>,
}

#[derive(Clone)]
struct Locals {
    indices: BTreeMap<&'static str, usize>,
    reals: BTreeMap<&'static str, Cell>,
    buffers: BTreeMap<&'static str, Value>,
}

pub(in crate::packed_substitution) fn evaluate(
    program: &LoopProgram,
    inputs: &[Value],
    failure: Option<usize>,
    arena: &mut Expressions,
) -> Option<Completed> {
    let mut frame = Locals {
        indices: BTreeMap::new(),
        reals: BTreeMap::new(),
        buffers: BTreeMap::new(),
    };
    for buffer in &program.buffers {
        let values = match buffer.input {
            Some(input) => inputs.get(input)?.clone(),
            None => vec![arena.real(0); buffer.length],
        };
        if values.len() != buffer.length || frame.buffers.insert(buffer.name, values).is_some() {
            return None;
        }
    }
    let mut evaluation = Evaluation {
        program,
        failure,
        arena,
        guards: Vec::new(),
    };
    let completed = evaluation.steps(&mut frame, &program.body)?;
    if completed != failure.is_none() {
        return None;
    }
    let mut outputs = Vec::new();
    for buffer in &program.buffers {
        if let Some(index) = buffer.output {
            assign_output(&mut outputs, index, frame.buffers.remove(buffer.name)?)?;
        }
    }
    if let Some(index) = program.status_output {
        assign_output(
            &mut outputs,
            index,
            vec![evaluation.arena.boolean(completed)],
        )?;
    }
    Some(Completed {
        outputs,
        guards: evaluation.guards,
    })
}

fn assign_output(outputs: &mut Vec<Value>, index: usize, value: Value) -> Option<()> {
    if index != outputs.len() {
        return None;
    }
    outputs.push(value);
    Some(())
}

fn restore_binding<T>(
    bindings: &mut BTreeMap<&'static str, T>,
    name: &'static str,
    old: Option<T>,
) {
    if let Some(old) = old {
        bindings.insert(name, old);
    } else {
        bindings.remove(name);
    }
}

struct Evaluation<'a> {
    program: &'a LoopProgram,
    failure: Option<usize>,
    arena: &'a mut Expressions,
    guards: Vec<(Cell, bool)>,
}

impl Evaluation<'_> {
    fn steps(&mut self, frame: &mut Locals, steps: &[Step]) -> Option<bool> {
        for step in steps {
            self.arena.debit(1)?;
            match step {
                Step::Scope { body } => {
                    if !self.scope(frame, body)? {
                        return Some(false);
                    }
                }
                Step::LetIndex { name, value } => {
                    frame.indices.insert(name, self.index(frame, value)?);
                }
                Step::LetReal { name, value } => {
                    frame.reals.insert(name, self.real(frame, value)?);
                }
                Step::SetReal { name, value } => {
                    let cell = self.real(frame, value)?;
                    *frame.reals.get_mut(name)? = cell;
                }
                Step::Store {
                    buffer,
                    index,
                    value,
                } => {
                    let offset = self.index(frame, index)?;
                    let cell = self.real(frame, value)?;
                    *frame.buffers.get_mut(buffer)?.get_mut(offset)? = cell;
                }
                Step::Range {
                    name,
                    first,
                    end,
                    reverse,
                    stride,
                    body,
                    ..
                } => {
                    let domain = self.index(frame, first)?..self.index(frame, end)?;
                    if *stride == 0 || *reverse && domain.len() % stride != 0 {
                        return None;
                    }
                    let ran = if *reverse {
                        self.range(frame, name, domain.step_by(*stride).rev(), body)?
                    } else {
                        self.range(frame, name, domain.step_by(*stride), body)?
                    };
                    if !ran {
                        return Some(false);
                    }
                }
                Step::If { test, body } => self.conditional(frame, test, body)?,
                Step::IfIndexLess {
                    left,
                    right,
                    body,
                    otherwise,
                } => {
                    let taken = self.index(frame, left)? < self.index(frame, right)?;
                    if !self.scope(frame, if taken { body } else { otherwise })? {
                        return Some(false);
                    }
                }
                Step::Require { test, rejected } => {
                    let predicate = self.predicate(frame, test)?;
                    let accepted = self.failure != Some(self.guards.len());
                    self.guards.push((predicate, accepted));
                    if !accepted {
                        if !self.scope(frame, rejected)? {
                            return None;
                        }
                        return Some(false);
                    }
                }
            }
        }
        Some(true)
    }

    fn scope(&mut self, frame: &mut Locals, body: &[Step]) -> Option<bool> {
        let mut shadowed_indices = Vec::new();
        let mut shadowed_reals = Vec::new();
        for step in body {
            match step {
                Step::LetIndex { name, .. } => {
                    shadowed_indices.push((*name, frame.indices.get(name).copied()));
                }
                Step::LetReal { name, .. } => {
                    shadowed_reals.push((*name, frame.reals.get(name).copied()));
                }
                _ => (),
            }
        }
        let result = self.steps(frame, body);
        for (name, old) in shadowed_indices {
            restore_binding(&mut frame.indices, name, old);
        }
        for (name, old) in shadowed_reals {
            restore_binding(&mut frame.reals, name, old);
        }
        result
    }

    fn range(
        &mut self,
        frame: &mut Locals,
        name: &'static str,
        points: impl Iterator<Item = usize>,
        body: &[Step],
    ) -> Option<bool> {
        let before = frame.indices.get(name).copied();
        for point in points {
            self.arena.debit(1)?;
            frame.indices.insert(name, point);
            if !self.scope(frame, body)? {
                restore_binding(&mut frame.indices, name, before);
                return Some(false);
            }
        }
        restore_binding(&mut frame.indices, name, before);
        Some(true)
    }

    fn conditional(&mut self, frame: &mut Locals, test: &Predicate, body: &[Step]) -> Option<()> {
        let test = self.predicate(frame, test)?;
        let mut taken = frame.clone();
        let guards = self.guards.len();
        if !self.scope(&mut taken, body)? || guards != self.guards.len() {
            return None;
        }
        for (&name, old) in &mut frame.reals {
            *old = self.arena.select(test, *taken.reals.get(name)?, *old)?;
        }
        for (&buffer, unchanged) in &mut frame.buffers {
            for (old, &new) in unchanged.iter_mut().zip(taken.buffers.get(buffer)?) {
                *old = self.arena.select(test, new, *old)?;
            }
        }
        Some(())
    }

    fn index(&self, frame: &Locals, expr: &Index) -> Option<usize> {
        expr.resolve(&self.program.tables, &frame.indices)
    }

    fn real(&mut self, frame: &Locals, expr: &Real) -> Option<Cell> {
        match expr {
            Real::Literal(value) => Some(self.arena.real(value.to_bits())),
            Real::Local(name) => frame.reals.get(name).copied(),
            Real::Read(buffer, index) => frame
                .buffers
                .get(buffer)?
                .get(self.index(frame, index)?)
                .copied(),
            Real::Binary(op, lhs, rhs) => {
                let lhs = self.real(frame, lhs)?;
                let rhs = self.real(frame, rhs)?;
                self.arena.real_binary(*op, lhs, rhs)
            }
        }
    }

    fn predicate(&mut self, frame: &Locals, expr: &Predicate) -> Option<Cell> {
        match expr {
            Predicate::Compare(op, lhs, rhs) => {
                let lhs = self.real(frame, lhs)?;
                let rhs = self.real(frame, rhs)?;
                self.arena.compare(REAL, *op, lhs, rhs)
            }
            Predicate::And(lhs, rhs) => {
                let lhs = self.predicate(frame, lhs)?;
                let rhs = self.predicate(frame, rhs)?;
                self.arena
                    .binary(SolveScalarType::Boolean, SolveBinaryOperator::And, lhs, rhs)
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::packed_substitution::loop_program::Buffer;
    use rumoca_ir_solve::SolveCompareOperator;

    #[test]
    fn conditional_updates_an_outer_local_and_restores_a_shadowed_local() {
        let i = Index::Literal(0);
        let zero = Real::Literal(0.0);
        let test = i
            .clone()
            .read("input")
            .compare(SolveCompareOperator::NotEqual, zero.clone());
        let program = LoopProgram {
            symbol_hint: "conditional",
            direct_result: false,
            tables: Vec::new(),
            buffers: vec![
                Buffer {
                    name: "input",
                    length: 1,
                    input: Some(0),
                    output: None,
                },
                Buffer {
                    name: "result",
                    length: 2,
                    input: None,
                    output: Some(0),
                },
            ],
            status_output: None,
            body: vec![
                Step::LetReal {
                    name: "updated",
                    value: zero.clone(),
                },
                Step::LetReal {
                    name: "shadowed",
                    value: zero,
                },
                Step::If {
                    test,
                    body: vec![
                        Step::SetReal {
                            name: "updated",
                            value: Real::Literal(1.0),
                        },
                        Step::LetReal {
                            name: "shadowed",
                            value: Real::Literal(2.0),
                        },
                    ],
                },
                i.store("result", Real::Local("updated")),
                Index::Literal(1).store("result", Real::Local("shadowed")),
            ],
        };
        let mut arena = Expressions::new(100);
        let inputs = arena.real_inputs(0, 1);
        let zero = arena.real(0);
        let one = arena.real(1.0_f64.to_bits());
        let test = arena
            .compare(REAL, SolveCompareOperator::NotEqual, inputs[0], zero)
            .unwrap();
        let expected = arena.select(test, one, zero).unwrap();
        let completed = evaluate(&program, &[inputs], None, &mut arena).unwrap();
        assert_eq!(completed.outputs, vec![vec![expected, zero]]);
    }
}
