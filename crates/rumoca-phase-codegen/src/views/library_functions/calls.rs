//! Library helper calls borrow input arrays. Each colon introduces a shape
//! parameter and every reuse via size(...) must agree at the call site.

use rumoca_core::{Expression as Expr, Reference, Span};
use serde::Serialize;

use super::{
    Axis, Checked, Role, Scope, Slot, Value, by_value, expressions::Operation, unsupported,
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
            Self::Minimum(pair) => Some(Self::Minimum(Box::new([
                pair[0].substitute(dimensions)?,
                pair[1].substitute(dimensions)?,
            ]))),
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
        if formal.reused {
            return Err(unsupported(at, "nested-storage-transfer"));
        }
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

impl Scope<'_, '_> {
    pub(super) fn call(&mut self, name: &Reference, args: &[Expr], at: Span) -> Checked<Value> {
        let function = name
            .resolved_function()
            .and_then(|r| self.library.model.get_function_instance(r.instance_id))
            .ok_or_else(|| unsupported(at, "unresolved-callee"))?;
        let index = self.library.add(function, None)?;
        if function.outputs.len() != 1 || args.len() != function.inputs.len() {
            return Err(unsupported(at, "call-arity"));
        }
        let actuals = args
            .iter()
            .map(|arg| self.expr(arg))
            .collect::<Checked<Vec<_>>>()?;
        let callee = &self.library.functions[index];
        let result = &callee.slots[function.inputs.len()];
        if !result.by_value {
            return Err(unsupported(at, "nested-array-output"));
        }
        let mut bindings = vec![None; callee.dimensions];
        let args = callee
            .slots
            .iter()
            .filter(|s| s.role == Role::Input)
            .zip(actuals)
            .map(|(param, arg)| Argument::bind(param, arg, &mut bindings, at))
            .collect::<Checked<_>>()?;
        let dimensions = bindings
            .into_iter()
            .collect::<Option<_>>()
            .ok_or_else(|| unsupported(at, "unbound-call-extent"))?;
        Ok(Value {
            scalar: result.scalar,
            shape: result.shape.clone(),
            op: Operation::Call {
                index,
                dimensions,
                args,
            },
        })
    }
}
