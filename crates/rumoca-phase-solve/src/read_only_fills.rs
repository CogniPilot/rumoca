//! Prove which uniform literal tensors can use read-only storage.

use std::collections::{BTreeMap, BTreeSet};
use std::convert::Infallible;
use std::marker::PhantomData;

use rumoca_ir_solve::{
    SolveConversionOperator, SolveOperation as Op, SolvePureCallTable, SolveRegisterHome as Home,
    SolveRegisterId, SolveValueKind, SolveVisitor, TypedProgram, walk_typed_program,
};
use serde::Serialize;

/// Uniform fills proved shareable for exact checked programs and their regions.
#[derive(Default)]
pub struct PreparedReadOnlyFills<'source> {
    programs: BTreeMap<usize, ReadOnlyFills>,
    source: PhantomData<&'source TypedProgram>,
}

impl<'source> PreparedReadOnlyFills<'source> {
    pub fn for_table(table: &'source SolvePureCallTable) -> Self {
        let mut plans = Self::default();
        let Ok(()) = FillCollector(&mut plans).visit_pure_call_table(table);
        plans
    }

    pub fn for_body(body: &'source TypedProgram) -> Self {
        let mut plans = Self::default();
        let Ok(()) = FillCollector(&mut plans).visit_typed_program(body);
        plans
    }

    pub fn get(&self, body: &TypedProgram) -> Option<&ReadOnlyFills> {
        self.programs.get(&std::ptr::from_ref(body).addr())
    }
}

struct FillCollector<'plans, 'source>(&'plans mut PreparedReadOnlyFills<'source>);

impl SolveVisitor for FillCollector<'_, '_> {
    type Error = Infallible;

    fn visit_typed_program(&mut self, body: &TypedProgram) -> Result<(), Infallible> {
        if let Some(fills) = prepare(body) {
            self.0
                .programs
                .insert(std::ptr::from_ref(body).addr(), fills);
        }
        walk_typed_program(self, body)
    }
}

/// The immutable declarations and unneeded source registers for one body.
#[derive(Default, Serialize)]
pub struct ReadOnlyFills {
    values: BTreeMap<usize, StaticInitializer>,
    omitted_registers: BTreeSet<usize>,
}

#[derive(Clone, Copy, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum StaticInitializer {
    Zero,
    RepeatedInteger { value: i64 },
}

#[derive(Default)]
struct Register {
    constant: Option<Uniform>,
    writes: usize,
    other_reader: bool,
    shared_home: bool,
}

#[derive(Clone, Copy)]
enum Uniform {
    Scalar(StaticInitializer),
    Fill(StaticInitializer),
    Widened { fill: SolveRegisterId },
}

impl Register {
    fn private_definition(&self) -> bool {
        self.writes == 1 && !self.shared_home
    }
}

/// The source is a checked tensor producer and its readers only borrow its
/// address. In particular, no fold initial value can become writable storage.
fn prepare(body: &TypedProgram) -> Option<ReadOnlyFills> {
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
        if !borrows {
            op.visit_input_registers(|register| facts[register.index()].other_reader = true);
        }
        op.visit_output_registers(|register| {
            let fact = &mut facts[register.index()];
            fact.writes += 1;
            fact.constant = None;
        });
        record_uniform(op, &mut facts);
    }

    let mut plan = ReadOnlyFills::default();
    for (id, ty) in body.register_types().iter().enumerate() {
        let fact = &facts[id];
        if !fact.private_definition()
            || body.register_last_reads()[id].is_none()
            || fact.other_reader
            || ty.scalar_count() < 16
        {
            continue;
        }
        let initializer = match fact.constant {
            Some(Uniform::Fill(StaticInitializer::Zero)) => StaticInitializer::Zero,
            // Zero has a compact aggregate initializer at any size. Bound the
            // explicit initializer's size for a nonzero uniform tensor.
            Some(Uniform::Fill(repeated @ StaticInitializer::RepeatedInteger { .. }))
                if ty.scalar_count() <= 64 =>
            {
                repeated
            }
            Some(Uniform::Widened { fill }) if facts[fill.index()].private_definition() => {
                if body.register_sole_read(fill).is_some() {
                    plan.omitted_registers.insert(fill.index());
                }
                StaticInitializer::Zero
            }
            _ => continue,
        };
        plan.values.insert(id, initializer);
    }
    (!plan.values.is_empty()).then_some(plan)
}

fn record_uniform(op: &Op, facts: &mut [Register]) {
    match *op {
        Op::Constant {
            destination,
            ref value,
        } => {
            facts[destination.index()].constant = match value.kind() {
                SolveValueKind::Integer(0)
                | SolveValueKind::Real32(0)
                | SolveValueKind::Real64(0) => Some(Uniform::Scalar(StaticInitializer::Zero)),
                SolveValueKind::Integer(value) => {
                    Some(Uniform::Scalar(StaticInitializer::RepeatedInteger {
                        value,
                    }))
                }
                _ => None,
            };
        }
        Op::Fill { destination, value } => {
            if let Some(Uniform::Scalar(initializer)) = facts[value.index()].constant {
                facts[destination.index()].constant = Some(Uniform::Fill(initializer));
            }
        }
        Op::Convert {
            destination,
            operator: SolveConversionOperator::IntegerToReal,
            operand,
        } if matches!(
            facts[operand.index()].constant,
            Some(Uniform::Fill(StaticInitializer::Zero))
        ) =>
        {
            facts[destination.index()].constant = Some(Uniform::Widened { fill: operand });
        }
        _ => {}
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_core::{SourceId, Span};
    use rumoca_ir_solve::{
        ProgramSlot, SolveArithmeticProfile, SolveProgramConstructionError, SolvePureCallIdentity,
        SolvePureCallOutput, SolvePureCallOwnerId, SolveValue, SolveValueType, TypedProgramBuilder,
    };
    use std::num::NonZeroU64;

    type Built = Result<(), SolveProgramConstructionError>;

    /// Store the first element of the tensor input.
    fn read_first<'p>(
        b: &mut TypedProgramBuilder<'p>,
        inputs: &[ProgramSlot<'p>],
        outputs: &[ProgramSlot<'p>],
        at: Span,
    ) -> Built {
        let values = b.load(inputs[0], at)?;
        let value = b.project_element(values, vec![0], at)?;
        b.store(outputs[0], value, at)
    }

    /// Pass a 16-element zero fill to `reader`, optionally widened from
    /// Integer or edited before the result is read back.
    fn read_zero_fill<'p>(
        b: &mut TypedProgramBuilder<'p>,
        output: ProgramSlot<'p>,
        reader: SolvePureCallOwnerId,
        (value, update, widen): (f64, bool, bool),
        (profile, at): (SolveArithmeticProfile, Span),
    ) -> Built {
        let fill = if widen {
            let zero = SolveValue::integer(profile, 0).unwrap();
            let zero = b.constant(zero, at)?;
            let integers = b.fill(zero, vec![16], at)?;
            b.convert(SolveConversionOperator::IntegerToReal, integers, at)?
        } else {
            let value = b.constant(SolveValue::real(profile, value), at)?;
            b.fill(value, vec![16], at)?
        };
        let result = b.call(reader, &[fill], at)?[0];
        let result = if update {
            let one = SolveValue::integer(profile, 1).unwrap();
            let index = b.constant(one, at)?;
            let edited = b.update_element(fill, result, &[index], at)?;
            b.project_element(edited, vec![0], at)?
        } else {
            result
        };
        b.store(output, result, at)
    }

    /// Pass an `extent`-element fill of -7 to `reader`.
    fn read_integer_fill<'p>(
        b: &mut TypedProgramBuilder<'p>,
        output: ProgramSlot<'p>,
        reader: SolvePureCallOwnerId,
        (profile, extent, at): (SolveArithmeticProfile, u32, Span),
    ) -> Built {
        let value = SolveValue::integer(profile, -7).unwrap();
        let value = b.constant(value, at)?;
        let fill = b.fill(value, vec![extent], at)?;
        let result = b.call(reader, &[fill], at)?[0];
        b.store(output, result, at)
    }

    #[test]
    fn a_borrowed_positive_zero_fill_can_share_storage() {
        let profile = SolveArithmeticProfile::BINARY64;
        let real = rumoca_ir_solve::SolveScalarType::real(profile);
        let scalar = SolveValueType::scalar(real);
        let tensor = SolveValueType::tensor(real, vec![16]).unwrap();
        let at = Span::from_offsets(SourceId::from_source_name("fill.mo"), 1, 2);
        let identity = |index| SolvePureCallIdentity::issued(NonZeroU64::new(index).unwrap());
        let table = SolvePureCallTable::construct(profile, |table| {
            let reader = table.add_owner(
                identity(1),
                vec![tensor.clone()],
                vec![SolvePureCallOutput::result(scalar.clone())],
                at,
                |b, inputs, outputs| read_first(b, inputs, outputs, at),
            )?;
            for (i, case) in [
                (0.0, false, false),
                (-0.0, false, false),
                (0.0, true, false),
                (0.0, false, true),
            ]
            .into_iter()
            .enumerate()
            {
                table.add_owner(
                    identity(i as u64 + 2),
                    vec![],
                    vec![SolvePureCallOutput::result(scalar.clone())],
                    at,
                    |b, _, outputs| read_zero_fill(b, outputs[0], reader, case, (profile, at)),
                )?;
            }
            Ok(())
        })
        .unwrap();
        let proof = PreparedReadOnlyFills::for_table(&table);
        assert!(proof.get(table.owners()[1].body()).is_some());
        assert!(proof.get(table.owners()[2].body()).is_none());
        assert!(proof.get(table.owners()[3].body()).is_none());
        let widened = proof.get(table.owners()[4].body()).unwrap();
        assert_eq!(widened.values.len(), 1);
        assert_eq!(widened.omitted_registers.len(), 1);
    }

    #[test]
    fn repeated_integer_initializers_are_exact_and_bounded() {
        let profile = SolveArithmeticProfile::BINARY64;
        let integer = rumoca_ir_solve::SolveScalarType::integer(profile);
        let scalar = SolveValueType::scalar(integer);
        let at = Span::from_offsets(SourceId::from_source_name("integer-fill.mo"), 1, 2);
        let identity = |index| SolvePureCallIdentity::issued(NonZeroU64::new(index).unwrap());
        let table = SolvePureCallTable::construct(profile, |table| {
            for (i, extent) in [(0, 16), (2, 65)] {
                let tensor = SolveValueType::tensor(integer, vec![extent]).unwrap();
                let reader = table.add_owner(
                    identity(i + 1),
                    vec![tensor],
                    vec![SolvePureCallOutput::result(scalar.clone())],
                    at,
                    |b, inputs, outputs| read_first(b, inputs, outputs, at),
                )?;
                table.add_owner(
                    identity(i + 2),
                    vec![],
                    vec![SolvePureCallOutput::result(scalar.clone())],
                    at,
                    |b, _, outputs| read_integer_fill(b, outputs[0], reader, (profile, extent, at)),
                )?;
            }
            Ok(())
        })
        .unwrap();
        let proof = PreparedReadOnlyFills::for_table(&table);
        let plan = proof.get(table.owners()[1].body()).unwrap();
        assert!(matches!(
            plan.values.values().next(),
            Some(StaticInitializer::RepeatedInteger { value: -7 })
        ));
        assert!(proof.get(table.owners()[3].body()).is_none());
    }
}
