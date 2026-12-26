//! Symbolically evaluate the same scalar regions the native renderer prints.

use std::collections::{BTreeMap, BTreeSet};

use rumoca_ir_solve::{SolveBinaryOperator, SolveRealFormat, SolveScalarType, SolveUnaryOperator};

use super::super::expression::{Cell, Expressions, Value};
use super::{Index, LoopProgram, Predicate, Real, Step};

const REAL: SolveScalarType = SolveScalarType::Real {
    format: SolveRealFormat::Binary64,
};

/// A positive zero in the program's Real format.
fn zero(program: &LoopProgram, arena: &mut Expressions) -> Cell {
    match program.real_format {
        SolveRealFormat::Binary32 => arena.real32(0),
        SolveRealFormat::Binary64 => arena.real(0),
    }
}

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
            None => vec![zero(program, arena); buffer.length],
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
        passes: Vec::new(),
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
    /// The cells touched by the current pass of each enclosing independent
    /// range, innermost last.
    passes: Vec<Access>,
}

type Location = (&'static str, usize);

/// The buffer cells one pass of an independent range read and wrote.
#[derive(Default)]
struct Access {
    reads: BTreeSet<Location>,
    writes: BTreeSet<Location>,
}

impl Access {
    /// Whether `self` and `other` may run in either order: neither writes a
    /// cell the other reads or writes.
    fn commutes_with(&self, other: &Self) -> bool {
        self.writes.is_disjoint(&other.writes)
            && self.writes.is_disjoint(&other.reads)
            && self.reads.is_disjoint(&other.writes)
    }

    fn absorb(&mut self, other: Self) {
        self.reads.extend(other.reads);
        self.writes.extend(other.writes);
    }
}

impl Evaluation<'_> {
    fn steps(&mut self, frame: &mut Locals, steps: &[Step]) -> Option<bool> {
        for step in steps {
            self.arena.debit(1)?;
            if !self.step(frame, step)? {
                return Some(false);
            }
        }
        Some(true)
    }

    fn step(&mut self, frame: &mut Locals, step: &Step) -> Option<bool> {
        match step {
            Step::Scope { body } => return self.scope(frame, body),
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
                if let Some(pass) = self.passes.last_mut() {
                    pass.writes.insert((buffer, offset));
                }
                *frame.buffers.get_mut(buffer)?.get_mut(offset)? = cell;
            }
            Step::Range {
                name,
                first,
                end,
                reverse,
                stride,
                independent,
                body,
                ..
            } => {
                let domain = self.index(frame, first)?..self.index(frame, end)?;
                if *stride == 0 || *reverse && domain.len() % stride != 0 {
                    return None;
                }
                let points = domain.step_by(*stride);
                let points: Vec<usize> = if *reverse {
                    points.rev().collect()
                } else {
                    points.collect()
                };
                return if *independent {
                    self.independent_range(frame, name, points, body)
                } else {
                    self.range(frame, name, points.into_iter(), body)
                };
            }
            Step::If { test, body } => self.conditional(frame, test, body)?,
            Step::IfIndexLess {
                left,
                right,
                body,
                otherwise,
            } => {
                let taken = self.index(frame, left)? < self.index(frame, right)?;
                return self.scope(frame, if taken { body } else { otherwise });
            }
            Step::Require { test, rejected } => {
                let predicate = self.predicate(frame, test)?;
                let accepted = self.failure != Some(self.guards.len());
                self.guards.push((predicate, accepted));
                if !accepted {
                    // A rejected path ends the program. A renderer that runs
                    // independent passes at once reruns the program in serial
                    // order to take it, so it is not one of the passes.
                    let passes = std::mem::take(&mut self.passes);
                    let finished = self.scope(frame, rejected);
                    self.passes = passes;
                    return finished?.then_some(false);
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

    /// A range whose passes the renderer may run in any order or at once.
    /// Each pass must commute with every other: no pass writes a cell
    /// another reads or writes, and none changes a local bound outside it.
    fn independent_range(
        &mut self,
        frame: &mut Locals,
        name: &'static str,
        points: Vec<usize>,
        body: &[Step],
    ) -> Option<bool> {
        let before = frame.indices.get(name).copied();
        let outer = frame.reals.clone();
        let mut seen = Access::default();
        let mut completed = true;
        for point in points {
            self.arena.debit(1)?;
            frame.indices.insert(name, point);
            self.passes.push(Access::default());
            let finished = self.scope(frame, body);
            let pass = self.passes.pop()?;
            if !finished? {
                completed = false;
            }
            if frame.reals != outer || !pass.commutes_with(&seen) {
                return None;
            }
            seen.absorb(pass);
            if !completed {
                break;
            }
        }
        restore_binding(&mut frame.indices, name, before);
        if let Some(enclosing) = self.passes.last_mut() {
            enclosing.absorb(seen);
        }
        Some(completed)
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
            Real::Literal(value) if self.program.real_format == SolveRealFormat::Binary64 => {
                Some(self.arena.real(value.to_bits()))
            }
            Real::Literal32(bits) if self.program.real_format == SolveRealFormat::Binary32 => {
                Some(self.arena.real32(*bits))
            }
            Real::Literal(_) | Real::Literal32(_) => None,
            Real::Local(name) => frame.reals.get(name).copied(),
            Real::Read(buffer, index) => {
                let offset = self.index(frame, index)?;
                if let Some(pass) = self.passes.last_mut() {
                    pass.reads.insert((buffer, offset));
                }
                frame.buffers.get(buffer)?.get(offset).copied()
            }
            Real::Fma32(x, y, z) => {
                if self.program.real_format != SolveRealFormat::Binary32 {
                    return None;
                }
                let (a, b, c) = (
                    self.real(frame, x)?,
                    self.real(frame, y)?,
                    self.real(frame, z)?,
                );
                Some(self.arena.fused_multiply_add32(a, b, c))
            }
            Real::ReciprocalSqrt32(x) => {
                if self.program.real_format != SolveRealFormat::Binary32 {
                    return None;
                }
                let arg = self.real(frame, x)?;
                Some(self.arena.reciprocal_sqrt32(arg))
            }
            Real::Negate(operand) => {
                let operand = self.real(frame, operand)?;
                let ty = SolveScalarType::Real {
                    format: self.program.real_format,
                };
                self.arena.unary(ty, SolveUnaryOperator::Negate, operand)
            }
            Real::Binary(op, lhs, rhs) => {
                let lhs = self.real(frame, lhs)?;
                let rhs = self.real(frame, rhs)?;
                if *op == SolveBinaryOperator::Max
                    && self.program.real_format == SolveRealFormat::Binary32
                {
                    self.arena.real_extremum(*op, lhs, rhs)
                } else {
                    self.arena.real_binary(*op, lhs, rhs)
                }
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
            Predicate::Or(lhs, rhs) => {
                let lhs = self.predicate(frame, lhs)?;
                let rhs = self.predicate(frame, rhs)?;
                let yes = self.arena.boolean(true);
                self.arena.select(lhs, yes, rhs)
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
            real_format: SolveRealFormat::Binary64,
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
            tile: Vec::new(),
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

    fn shift_program(write: Index, read: Index) -> LoopProgram {
        LoopProgram {
            symbol_hint: "shift",
            real_format: SolveRealFormat::Binary64,
            direct_result: false,
            tables: Vec::new(),
            buffers: vec![Buffer {
                name: "x",
                length: 3,
                input: Some(0),
                output: Some(0),
            }],
            status_output: None,
            tile: Vec::new(),
            body: vec![super::super::independent_range(
                "cell",
                Index::Literal(2),
                vec![
                    write.store(
                        "x",
                        read.read("x")
                            .binary(SolveBinaryOperator::Add, Real::Literal(1.0)),
                    ),
                ],
            )],
        }
    }

    #[test]
    fn tile_storage_takes_the_widest_in_place_working_buffers_that_fit() {
        let buffer = |name, length, input, output| Buffer {
            name,
            length,
            input,
            output,
        };
        let i = || Index::Literal(0);
        let program = || LoopProgram {
            symbol_hint: "tile",
            real_format: SolveRealFormat::Binary64,
            direct_result: false,
            tables: Vec::new(),
            buffers: vec![
                // An input read in place owns no storage.
                buffer("view", 100, Some(0), None),
                buffer("matrix", 40, Some(1), Some(0)),
                buffer("scratch", 10, None, None),
                // Stored but never read: nothing works in it.
                buffer("result", 50, None, Some(1)),
            ],
            status_output: None,
            tile: Vec::new(),
            body: vec![
                i().store("matrix", i().read("view")),
                i().store("scratch", i().read("matrix")),
                i().store("matrix", i().read("scratch")),
                i().store("result", i().read("matrix")),
            ],
        };
        // Binary64 cells: matrix is 320 bytes, scratch 80.
        assert_eq!(program().with_tile(400, 64).tile, ["matrix", "scratch"]);
        assert_eq!(program().with_tile(399, 64).tile, ["matrix"]);
        assert_eq!(program().with_tile(400, 80).tile, ["matrix"]);
        assert!(program().with_tile(0, 0).tile.is_empty());
    }

    #[test]
    fn an_independent_range_admits_disjoint_passes_and_refuses_a_carried_cell() {
        let cell = || Index::Local("cell");
        let mut arena = Expressions::new(100);
        let inputs = arena.real_inputs(0, 3);
        let disjoint = shift_program(cell(), cell());
        assert!(evaluate(&disjoint, std::slice::from_ref(&inputs), None, &mut arena).is_some());
        // Pass 1 reads the cell pass 0 wrote: the order is observable.
        let carried = shift_program(cell().plus(1), cell());
        assert!(evaluate(&carried, &[inputs], None, &mut arena).is_none());
    }

    #[test]
    fn a_range_of_bindings_and_one_store_is_staged() {
        let staged = |range: &Step| matches!(range, Step::Range { staged: true, .. });
        let cell = || Index::Local("cell");
        assert!(staged(&shift_program(cell(), cell()).body[0]));
        // A second store, or an ordered range, leaves the passes in order.
        let store = || cell().store("x", Real::Literal(1.0));
        assert!(!staged(&super::super::independent_range(
            "cell",
            Index::Literal(2),
            vec![store(), store()],
        )));
        assert!(!staged(&super::super::range(
            "cell",
            Index::Literal(0),
            Index::Literal(2),
            false,
            1,
            vec![store()],
        )));
    }

    #[test]
    fn an_independent_pass_may_not_update_an_outer_local() {
        let mut program = shift_program(Index::Local("cell"), Index::Local("cell"));
        let Step::Range { body, .. } = &mut program.body[0] else {
            unreachable!()
        };
        body.push(Step::SetReal {
            name: "sum",
            value: Real::Read("x", Index::Local("cell")),
        });
        program.body.insert(
            0,
            Step::LetReal {
                name: "sum",
                value: Real::Literal(0.0),
            },
        );
        let mut arena = Expressions::new(100);
        let inputs = arena.real_inputs(0, 3);
        assert!(evaluate(&program, &[inputs], None, &mut arena).is_none());
    }
}
