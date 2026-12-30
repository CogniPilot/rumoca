//! Helper calls instantiate formal axes from actual operands. A scalar
//! expression returns by value. Statement calls can also fill caller buffers.

use std::collections::BTreeSet;

use rumoca_core::{ComponentReference, Expression as Expr, Reference, Span};
use serde::Serialize;

use super::{
    Axis, Checked, Procedure, Role, Scope, Slot, Step, Value, by_value, expressions::Operation,
    unsupported,
};

#[derive(Serialize)]
pub(super) struct Argument {
    value: Value,
    borrow: bool,
}

impl Axis {
    fn substitute(&self, dimensions: &[Option<Self>]) -> Option<Self> {
        match self {
            Self::Parameter(id) => dimensions[*id].clone(),
            Self::Fixed(_) => Some(self.clone()),
            Self::Binary(op, pair) => Some(Self::Binary(
                *op,
                Box::new([
                    pair[0].substitute(dimensions)?,
                    pair[1].substitute(dimensions)?,
                ]),
            )),
        }
    }
}

impl Argument {
    fn bind(
        formal: &Slot,
        value: Value,
        dimensions: &mut [Option<Axis>],
        at: Span,
    ) -> Checked<Self> {
        if formal.shape.is_empty() {
            return Ok(Self {
                value: value.expect(formal.scalar, at)?,
                borrow: false,
            });
        }
        if value.scalar != formal.scalar || value.shape.len() != formal.shape.len() {
            return Err(unsupported(at, "argument-shape"));
        }
        for (expected, actual) in formal.shape.iter().zip(&value.shape) {
            if let Axis::Parameter(id) = expected {
                dimensions[*id].get_or_insert_with(|| actual.clone());
            }
            if expected.substitute(dimensions).as_ref() != Some(actual) {
                return Err(unsupported(at, "argument-extent"));
            }
        }
        let borrow = !formal.by_value && by_value(&value.shape);
        Ok(Self { value, borrow })
    }
}

struct Bound {
    index: usize,
    dimensions: Vec<Option<Axis>>,
    args: Vec<Argument>,
}

impl Bound {
    fn dimensions(&self, at: Span) -> Checked<Vec<Axis>> {
        self.dimensions
            .iter()
            .cloned()
            .collect::<Option<_>>()
            .ok_or_else(|| unsupported(at, "unbound-call-extent"))
    }
}

impl Scope<'_, '_> {
    fn bind_inputs(&mut self, name: &Reference, args: &[Expr], at: Span) -> Checked<Bound> {
        let function = name
            .resolved_function()
            .and_then(|r| self.library.model.get_function_instance(r.instance_id))
            .ok_or_else(|| unsupported(at, "unresolved-callee"))?;
        let index = self.library.add(function, None)?;
        if args.len() != function.inputs.len() {
            return Err(unsupported(at, "call-arity"));
        }
        let actuals = args
            .iter()
            .map(|arg| self.expr(arg))
            .collect::<Checked<Vec<_>>>()?;
        let callee = &self.library.functions[index];
        self.scalar_only &= callee.scalar_only;
        let mut dimensions = vec![None; callee.dimensions];
        let args = callee
            .slots
            .iter()
            .zip(actuals)
            .map(|(param, arg)| Argument::bind(param, arg, &mut dimensions, at))
            .collect::<Checked<_>>()?;
        Ok(Bound {
            index,
            dimensions,
            args,
        })
    }

    pub(super) fn call(&mut self, name: &Reference, args: &[Expr], at: Span) -> Checked<Value> {
        let bound = self.bind_inputs(name, args, at)?;
        let callee = &self.library.functions[bound.index];
        let mut outputs = callee.slots.iter().filter(|slot| slot.role == Role::Output);
        let result = outputs.next().ok_or_else(|| unsupported(at, "no-output"))?;
        if outputs.next().is_some() || !result.by_value {
            return Err(unsupported(at, "call-result"));
        }
        Ok(Value {
            scalar: result.scalar,
            shape: result.shape.clone(),
            op: Operation::Call {
                index: bound.index,
                dimensions: bound.dimensions(at)?,
                args: bound.args,
            },
        })
    }

    pub(super) fn destination(&self, target: &ComponentReference, at: Span) -> Checked<usize> {
        let [part] = target.parts() else {
            return Err(unsupported(at, "compound-target"));
        };
        if !part.subs.is_empty() {
            return Err(unsupported(at, "whole-output"));
        }
        self.find(Some(part.def_id), at)
    }

    pub(super) fn invoke(
        &mut self,
        name: &Reference,
        args: &[Expr],
        targets: &[Option<usize>],
        at: Span,
    ) -> Checked<Step> {
        let bound = self.bind_inputs(name, args, at)?;
        let callee = &self.library.functions[bound.index];
        let outputs = Destinations::check(callee, &bound, &self.slots, targets, at)?;
        let dimensions = bound.dimensions(at)?;
        let operands = bound
            .args
            .into_iter()
            .enumerate()
            .map(|(i, arg)| outputs.operand(i, arg, at))
            .collect::<Checked<_>>()?;
        for &id in targets.iter().flatten() {
            self.slots[id].literal_table = false;
            self.assigned.insert(id);
        }
        Ok(Step::Invoke {
            invocation: Box::new(Invocation {
                index: bound.index,
                dimensions,
                operands,
                buffers: outputs.buffers,
                returns: outputs.returns,
            }),
        })
    }
}

#[derive(Serialize)]
pub(super) struct Invocation {
    index: usize,
    dimensions: Vec<Axis>,
    operands: Vec<Operand>,
    buffers: Vec<usize>,
    returns: Vec<Option<usize>>,
}

#[derive(Serialize)]
#[serde(tag = "kind")]
enum Operand {
    Pass(Argument),
    Update {
        slot: usize,
        source: Option<Argument>,
    },
}

/// Every dynamic result is either a separate output argument or the final
/// contents of exactly one donated input. Each storage location has one writer.
struct Destinations {
    writes: BTreeSet<usize>,
    donated: Vec<Option<usize>>,
    buffers: Vec<usize>,
    returns: Vec<Option<usize>>,
}

impl Destinations {
    fn skip(&mut self, formal: &Slot, at: Span) -> Checked<()> {
        if !formal.by_value {
            return Err(unsupported(at, "skipped-buffer"));
        }
        self.returns.push(None);
        Ok(())
    }

    fn check(
        callee: &Procedure,
        bound: &Bound,
        slots: &[Slot],
        targets: &[Option<usize>],
        at: Span,
    ) -> Checked<Self> {
        let outputs = callee.slots.iter().filter(|slot| slot.role == Role::Output);
        let mut targets = targets.iter();
        let mut result = Self {
            writes: BTreeSet::new(),
            donated: vec![None; bound.args.len()],
            buffers: Vec::new(),
            returns: Vec::new(),
        };
        for formal in outputs {
            let Some(&Some(target)) = targets.next() else {
                result.skip(formal, at)?;
                continue;
            };
            let actual = &slots[target];
            let shape = formal
                .shape
                .iter()
                .map(|axis| axis.substitute(&bound.dimensions))
                .collect::<Option<Vec<_>>>();
            if !matches!(actual.role, Role::Output | Role::Local) {
                return Err(unsupported(at, "read-only-target"));
            }
            if actual.scalar != formal.scalar
                || actual.by_value != formal.by_value
                || shape.as_ref() != Some(&actual.shape)
            {
                return Err(unsupported(at, "result-shape"));
            }
            if !result.writes.insert(actual.storage) {
                return Err(unsupported(at, "call-alias"));
            }
            if formal.by_value {
                result.returns.push(Some(actual.storage));
            } else if let Some(donated) = result.donated.get_mut(formal.storage) {
                *donated = Some(actual.storage);
            } else {
                result.buffers.push(actual.storage);
            }
        }
        if targets.next().is_some() {
            return Err(unsupported(at, "output-arity"));
        }
        Ok(result)
    }

    /// Capture scalar reads before any mutation. A slice may overlap a
    /// destination only if it is the entire corresponding donated array.
    fn operand(&self, index: usize, arg: Argument, at: Span) -> Checked<Operand> {
        let target = self.donated[index];
        if !by_value(&arg.value.shape) {
            let root = match &arg.value.op {
                Operation::Read { slot, .. } if Some(*slot) == target => {
                    return Ok(Operand::Update {
                        slot: *slot,
                        source: None,
                    });
                }
                Operation::Read { slot, .. } | Operation::Column { slot, .. } => slot,
                _ => return Err(unsupported(at, "borrowed-argument")),
            };
            if self.writes.contains(root) {
                return Err(unsupported(at, "call-alias"));
            }
        }
        Ok(match target {
            Some(slot) => Operand::Update {
                slot,
                source: Some(arg),
            },
            None => Operand::Pass(arg),
        })
    }
}
