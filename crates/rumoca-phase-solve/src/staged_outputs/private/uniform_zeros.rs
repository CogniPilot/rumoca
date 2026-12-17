//! Place immutable, uniformly positive-zero Real tensors in host static storage.

use std::collections::BTreeSet;

use rumoca_ir_solve::{
    SolveConversionOperator, SolveOperation as Op, SolveRegisterHome as Home, SolveScalarType,
    SolveValueKind, TypedProgram,
};
use serde::Serialize;

#[derive(Default, Serialize)]
pub struct UniformZeroStorage {
    registers: BTreeSet<usize>,
    omitted_registers: BTreeSet<usize>,
}

#[derive(Default)]
struct Register {
    zero: Option<Zero>,
    readers: usize,
    writes: usize,
    other_reader: bool,
    shared_home: bool,
}

#[derive(Clone, Copy)]
enum Zero {
    Scalar,
    Fill,
    Widened { fill: usize },
}

impl Register {
    fn private_definition(&self) -> bool {
        self.writes == 1 && !self.shared_home
    }
}

/// The source is a checked tensor producer and its readers only borrow its
/// address. In particular, no fold initial value can become writable storage.
pub(super) fn prepare(body: &TypedProgram) -> Option<UniformZeroStorage> {
    if !body.operations().iter().any(|operation| {
        matches!(
            operation.operation(),
            Op::Fill { destination, .. }
                if body.register_types()[destination.index()].scalar_count() >= 16
        )
    }) {
        return None;
    }
    let mut facts: Vec<_> = (0..body.register_types().len())
        .map(|_| Register::default())
        .collect();
    for (index, home) in body.storage_plan().aliases().registers().iter().enumerate() {
        facts[index].shared_home |= *home != Home::Own;
        if let Home::Register { register } = *home {
            facts[register].shared_home = true;
        }
    }
    for operation in body.operations() {
        let op = operation.operation();
        let borrows = matches!(
            op,
            Op::Call { .. } | Op::Conditional { .. } | Op::AssignedConditional { .. }
        );
        op.visit_input_registers(|register| {
            let fact = &mut facts[register.index()];
            fact.readers += 1;
            fact.other_reader |= !borrows;
        });
        op.visit_output_registers(|register| {
            let fact = &mut facts[register.index()];
            fact.writes += 1;
            fact.zero = None;
        });
        record_zero(op, &mut facts);
    }

    let mut plan = UniformZeroStorage::default();
    for (id, ty) in body.register_types().iter().enumerate() {
        let fact = &facts[id];
        if !fact.private_definition()
            || fact.readers == 0
            || fact.other_reader
            || ty.scalar_count() < 16
            || !matches!(ty.element_type(), SolveScalarType::Real { .. })
        {
            continue;
        }
        match fact.zero {
            Some(Zero::Fill) => {}
            Some(Zero::Widened { fill }) if facts[fill].private_definition() => {
                if facts[fill].readers == 1 {
                    plan.omitted_registers.insert(fill);
                }
            }
            _ => continue,
        }
        plan.registers.insert(id);
    }
    (!plan.registers.is_empty()).then_some(plan)
}

fn record_zero(op: &Op, facts: &mut [Register]) {
    match *op {
        Op::Constant {
            destination,
            ref value,
        } if matches!(
            value.kind(),
            SolveValueKind::Integer(0) | SolveValueKind::Real32(0) | SolveValueKind::Real64(0)
        ) =>
        {
            facts[destination.index()].zero = Some(Zero::Scalar);
        }
        Op::Fill { destination, value }
            if matches!(facts[value.index()].zero, Some(Zero::Scalar)) =>
        {
            facts[destination.index()].zero = Some(Zero::Fill);
        }
        Op::Convert {
            destination,
            operator: SolveConversionOperator::IntegerToReal,
            operand,
        } if matches!(facts[operand.index()].zero, Some(Zero::Fill)) => {
            facts[destination.index()].zero = Some(Zero::Widened {
                fill: operand.index(),
            });
        }
        _ => {}
    }
}
