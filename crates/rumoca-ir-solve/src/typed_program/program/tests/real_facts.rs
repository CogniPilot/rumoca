use std::rc::Rc;

use super::*;
use crate::{ProgramRegister, SolveBinaryOperator, SolveRealFact, SolveRealFormat};
use rumoca_core::IndexBinderProvenance;

const F32: SolveRealFormat = SolveRealFormat::Binary32;

fn domain(name: &str, upper: i64) -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: IndexBinderProvenance::Generated,
            id: 0,
            display_name: name.to_owned(),
            lower: 1,
            upper,
            step: 1,
        }],
    }
}

fn input<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    value_type: SolveValueType,
) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
    let slot = builder.declare_slot(
        value_type,
        SolveStorageClass::Input,
        SolveSlotAccess::ReadOnly,
        span(0),
    )?;
    builder.load(slot, span(1))
}

fn output<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    value: ProgramRegister<'program>,
    value_type: SolveValueType,
) -> Result<(), SolveProgramConstructionError> {
    let slot = builder.declare_slot(
        value_type,
        SolveStorageClass::Output,
        SolveSlotAccess::ReadWrite,
        span(30),
    )?;
    builder.store(slot, value, span(31))
}

fn real() -> SolveScalarType {
    SolveScalarType::real(profile())
}

fn tensor(dimensions: Vec<u32>) -> SolveValueType {
    SolveValueType::tensor(real(), dimensions).unwrap()
}

fn facts(values: impl IntoIterator<Item = SolveRealFact>) -> Option<Rc<[SolveRealFact]>> {
    Some(values.into_iter().collect())
}

/// Deterministic xorshift, so the soundness check is repeatable.
struct Draw(u64);

impl Draw {
    fn next(&mut self) -> u64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0
    }

    fn special(&mut self) -> f32 {
        const SPECIAL: [f32; 9] = [
            0.0,
            -0.0,
            1.0,
            -1.0,
            f32::INFINITY,
            f32::NEG_INFINITY,
            f32::MAX,
            f32::MIN_POSITIVE,
            3e19,
        ];
        match self.next() % 4 {
            0 => SPECIAL[(self.next() % SPECIAL.len() as u64) as usize],
            1 => f32::from_bits(self.next() as u32),
            _ => ((self.next() % 20_001) as f32 - 10_000.0) / 97.0,
        }
    }

    /// A fact holding `value`, and maybe more.
    fn around(&mut self, value: f32) -> SolveRealFact {
        if value.is_nan() {
            return SolveRealFact::ANY;
        }
        let low = f64::from(value) - f64::from(self.special()).abs() * (self.next() % 2) as f64;
        let high = f64::from(value) + f64::from(self.special()).abs() * (self.next() % 2) as f64;
        let fact = SolveRealFact::between(low.min(f64::from(value)), high.max(f64::from(value)));
        if self.next().is_multiple_of(3) {
            fact.hull(SolveRealFact::exact(f64::NAN))
        } else {
            fact
        }
    }
}

fn holds(fact: SolveRealFact, value: f32) -> bool {
    if value.is_nan() {
        return fact.may_be_nan();
    }
    fact.low() <= f64::from(value) && f64::from(value) <= fact.high()
}

#[test]
fn every_binary32_result_lies_inside_its_fact() {
    let mut draw = Draw(0x9e37_79b9_7f4a_7c15);
    for _ in 0..200_000 {
        let (a, b) = (draw.special(), draw.special());
        let (fa, fb) = (draw.around(a), draw.around(b));
        let cases = [
            (a + b, fa.add(fb, F32), "add"),
            (a - b, fa.subtract(fb, F32), "subtract"),
            (a * b, fa.multiply(fb, F32), "multiply"),
            (a / b, fa.divide(fb, F32), "divide"),
            (a.sqrt(), fa.sqrt(F32), "sqrt"),
            (-a, fa.negate(), "negate"),
            (a.abs(), fa.abs(), "abs"),
        ];
        for (value, fact, name) in cases {
            assert!(
                holds(fact, value),
                "{name} {a:e} {b:e} = {value:e} outside {fact:?} from {fa:?} {fb:?}"
            );
        }
    }
}

#[test]
fn a_zero_times_a_finite_value_is_exactly_zero_and_otherwise_may_be_nan() {
    let zero = SolveRealFact::exact(0.0);
    let finite = SolveRealFact::between(-3.0, 5.0);
    assert!(zero.multiply(finite, F32).is_zero());
    let unknown = zero.multiply(SolveRealFact::ANY, F32);
    assert!(!unknown.is_zero() && unknown.may_be_nan());
    let checked = SolveRealFact::ANY.checked_finite(F32);
    assert!(checked.is_finite());
    assert!(zero.multiply(checked, F32).is_zero());
    assert!(
        SolveRealFact::between(f64::from(f32::MAX), f64::from(f32::MAX))
            .add(
                SolveRealFact::between(f64::from(f32::MAX), f64::from(f32::MAX)),
                F32
            )
            .high()
            .is_infinite()
    );
}

/// `cat(2, identity(3), zeros(3, 3))`, a 3 by 6 block with literal zeros.
#[test]
fn assembled_blocks_keep_their_literal_zeros() {
    let program = TypedProgram::construct(profile(), |builder| {
        let one = builder.identity(real(), 3, span(2))?;
        let zero = builder.constant(SolveValue::real(profile(), 0.0), span(3))?;
        let zeros = builder.fill(zero, vec![3, 3], span(4))?;
        let block = builder.concatenate(1, &[one, zeros], span(5))?;
        output(builder, block, tensor(vec![3, 6]))
    })
    .unwrap();
    let flow = program.real_facts(&[], &[]);
    let [Some(block)] = flow.outputs() else {
        panic!("one known output")
    };
    for (index, fact) in block.iter().enumerate() {
        let (row, column) = (index / 6, index % 6);
        let expected = if row == column { 1.0 } else { 0.0 };
        assert_eq!(*fact, SolveRealFact::exact(expected), "element {index}");
    }
}

/// The GALEC spelling of `L * R` for a 2 by 3 `L` and a 3 by 2 `R`: a fold
/// over output cells, each seeded with +0 and reduced over `k` by a nested fold.
fn folded_product() -> TypedProgram {
    let arithmetic = profile();
    TypedProgram::construct(arithmetic, |builder| {
        let left = input(builder, tensor(vec![2, 3]))?;
        let right = input(builder, tensor(vec![3, 2]))?;
        let start = builder.constant(SolveValue::real(arithmetic, 0.0), span(2))?;
        let initial = builder.fill(start, vec![2, 2], span(3))?;
        let mut cells = StructuredIndexDomain {
            binders: domain("i", 2).binders,
        };
        let mut column = domain("j", 2).binders.remove(0);
        column.id = 1;
        cells.binders.push(column);
        let product = builder.fold(
            cells,
            &[initial],
            &[left, right],
            span(4),
            |region, carried, captures, binders, outputs| {
                let current = region.load(carried[0], span(5))?;
                let left = region.load(captures[0], span(6))?;
                let right = region.load(captures[1], span(7))?;
                let row = region.load(binders[0], span(8))?;
                let column = region.load(binders[1], span(9))?;
                let seed = region.constant(SolveValue::real(arithmetic, 0.0), span(10))?;
                let sum = region.fold(
                    domain("k", 3),
                    &[seed],
                    &[left, right, row, column],
                    span(11),
                    |region, carried, captures, binders, outputs| {
                        let sum = region.load(carried[0], span(12))?;
                        let left = region.load(captures[0], span(13))?;
                        let right = region.load(captures[1], span(14))?;
                        let row = region.load(captures[2], span(15))?;
                        let column = region.load(captures[3], span(16))?;
                        let k = region.load(binders[0], span(17))?;
                        let a = region.project_element_dynamic(left, &[row, k], span(18))?;
                        let b = region.project_element_dynamic(right, &[k, column], span(19))?;
                        let term = region.binary(SolveBinaryOperator::Multiply, a, b, span(20))?;
                        let next = region.binary(SolveBinaryOperator::Add, sum, term, span(21))?;
                        region.store(outputs[0], next, span(22))
                    },
                )?;
                let updated = region.update_element(current, sum[0], &[row, column], span(23))?;
                region.store(outputs[0], updated, span(24))
            },
        )?;
        output(builder, product[0], tensor(vec![2, 2]))
    })
    .unwrap()
}

#[test]
fn a_folded_product_with_a_zero_row_is_exactly_zero_only_for_a_finite_partner() {
    let program = folded_product();
    // Row 0 of L is literal zeros; row 1 is in [-2, 2].
    let left = facts((0..6).map(|index| {
        if index < 3 {
            SolveRealFact::exact(0.0)
        } else {
            SolveRealFact::between(-2.0, 2.0)
        }
    }));
    let finite = facts((0..6).map(|_| SolveRealFact::between(-1.0, 1.0)));
    let flow = program.real_facts(&[left.clone(), finite], &[]);
    let [Some(product)] = flow.outputs() else {
        panic!("the folded product is known")
    };
    assert!(product[0].is_zero() && product[1].is_zero());
    for fact in &product[2..] {
        assert!(
            fact.is_finite() && fact.low() <= -6.0 && fact.high() >= 6.0,
            "{fact:?}"
        );
    }
    // An unknown partner can be infinite, and `0 * inf` is NaN.
    let flow = program.real_facts(&[left, None], &[]);
    let [Some(product)] = flow.outputs() else {
        panic!("the folded product is known")
    };
    assert!(
        product
            .iter()
            .all(|fact| !fact.is_zero() && fact.may_be_nan())
    );
}

#[test]
fn a_finite_check_proves_its_operand_finite_after_it() {
    let program = TypedProgram::construct(profile(), |builder| {
        let value = input(builder, tensor(vec![2]))?;
        builder.check_finite(value, SolveFiniteCheck::Input { coordinate: 0 }, span(2))?;
        let zero = builder.constant(SolveValue::real(profile(), 0.0), span(3))?;
        let scaled = builder.scale(value, zero, span(4))?;
        output(builder, scaled, tensor(vec![2]))
    })
    .unwrap();
    let flow = program.real_facts(&[None], &[]);
    let [Some(scaled)] = flow.outputs() else {
        panic!("known output")
    };
    assert!(scaled.iter().all(|fact| fact.is_zero()));
}

/// The GALEC spelling of `cat(1, zeros(1, 2), x)` for a 1 by 2 `x`: a fold
/// over cells whose element is `if i <= 1 then 0 else x[i - 1, j]`, decided
/// per pass because the binders are exact.
#[test]
fn a_selected_block_keeps_its_zeros_when_the_binder_decides_it() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |builder| {
        let x = input(builder, tensor(vec![1, 2]))?;
        let start = builder.constant(SolveValue::real(arithmetic, 7.0), span(2))?;
        let initial = builder.fill(start, vec![2, 2], span(3))?;
        let mut cells = domain("i", 2);
        let mut column = domain("j", 2).binders.remove(0);
        column.id = 1;
        cells.binders.push(column);
        let block = builder.fold(
            cells,
            &[initial],
            &[x],
            span(4),
            |region, carried, captures, binders, outputs| {
                let current = region.load(carried[0], span(5))?;
                let x = region.load(captures[0], span(6))?;
                let row = region.load(binders[0], span(7))?;
                let column = region.load(binders[1], span(8))?;
                let one = region.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(9))?;
                let top = region.compare(SolveCompareOperator::LessEqual, row, one, span(10))?;
                let below = region.project_element_dynamic(x, &[one, column], span(12))?;
                let zero = region.constant(SolveValue::real(arithmetic, 0.0), span(13))?;
                let value = region.select(top, zero, below, span(14))?;
                let updated = region.update_element(current, value, &[row, column], span(15))?;
                region.store(outputs[0], updated, span(16))
            },
        )?;
        output(builder, block[0], tensor(vec![2, 2]))
    })
    .unwrap();
    let flow = program.real_facts(&[None], &[]);
    let [Some(block)] = flow.outputs() else {
        panic!("known output")
    };
    assert!(block[0].is_zero() && block[1].is_zero());
    assert!(!block[2].is_zero() && !block[3].is_zero());
}

/// Each reshaping rule moves element facts where its operation moves values,
/// a product and a magnitude bound their results, and an operation the walk
/// does not model (a cross product) leaves its result unknown.
#[test]
fn reshaping_rules_move_each_element_fact_with_its_value() {
    let arithmetic = profile();
    let mut ids = Vec::new();
    let program = TypedProgram::construct(arithmetic, |builder| {
        let x = input(builder, tensor(vec![2, 3]))?;
        let v = input(builder, tensor(vec![3]))?;
        let transposed = builder.transpose(x, span(2))?;
        let diagonal = builder.diagonal(v, span(3))?;
        let row = builder.project_slice(x, vec![1, 0], vec![1, 3], span(4))?;
        let first = builder.project_element(v, vec![0], span(5))?;
        let size = builder.unary(SolveUnaryOperator::Abs, first, span(6))?;
        let negated = builder.unary(SolveUnaryOperator::Negate, first, span(7))?;
        let pair = builder.construct_aggregate(&[size, negated], vec![2], span(8))?;
        let product = builder.matrix_multiply(x, v, span(9))?;
        let crossed = builder.cross(v, v, span(10))?;
        ids.extend([transposed, diagonal, row, pair, product, crossed].map(|r| r.id));
        output(builder, product, tensor(vec![2]))
    })
    .unwrap();
    let x = facts([1.0, 2.0, 3.0, 4.0, 5.0, 6.0].map(SolveRealFact::exact));
    let v = facts([-1.0, 0.0, 2.0].map(SolveRealFact::exact));
    let flow = program.real_facts(&[x, v], &[]);
    let [transposed, diagonal, row, pair, product, crossed] = ids[..] else {
        panic!("six registers")
    };
    let value = |register, element| {
        let fact = flow.element(register, element);
        assert!(!fact.may_be_nan() && fact.low() == fact.high(), "{fact:?}");
        fact.low()
    };
    // transpose(x)[1, 2] is x[2, 1] and transpose(x)[2, 1] is x[1, 2].
    assert_eq!((value(transposed, 1), value(transposed, 2)), (4.0, 2.0));
    let on_diagonal = [0, 4, 8].map(|element| value(diagonal, element));
    assert_eq!(on_diagonal, [-1.0, 0.0, 2.0]);
    assert!(flow.register(diagonal).unwrap()[1].is_zero());
    assert_eq!(
        [0, 1, 2].map(|element| value(row, element)),
        [4.0, 5.0, 6.0]
    );
    assert_eq!((value(pair, 0), value(pair, 1)), (1.0, 1.0));
    let sums = flow.register(product).unwrap();
    assert!(sums.iter().all(|fact| fact.is_finite()));
    assert!(sums[0].low() <= 5.0 && 5.0 <= sums[0].high());
    assert!(sums[1].low() <= 8.0 && 8.0 <= sums[1].high());
    assert!(flow.register(crossed).is_none());
    assert_eq!(flow.element(crossed, 0), SolveRealFact::ANY);
}

/// The guard of an `elseif`: the Boolean capture at position 1.
fn second_capture_decides<'r>(
    region: &mut TypedProgramBuilder<'r>,
    inputs: &[ProgramSlot<'r>],
    outputs: &mut crate::SolveGuardOutputs<'r>,
) -> Result<(), SolveProgramConstructionError> {
    let decision = region.load(inputs[1], span(40))?;
    outputs.decide(region, decision, span(41))
}

fn constant_arm<'r>(
    arm: &mut TypedProgramBuilder<'r>,
    outputs: &[ProgramSlot<'r>],
    value: f64,
) -> Result<(), SolveProgramConstructionError> {
    let value = arm.constant(SolveValue::real(profile(), value), span(42))?;
    arm.store(outputs[0], value, span(43))
}

fn arm_one<'r>(
    arm: &mut TypedProgramBuilder<'r>,
    _: &[ProgramSlot<'r>],
    outputs: &[ProgramSlot<'r>],
) -> Result<(), SolveProgramConstructionError> {
    constant_arm(arm, outputs, 1.0)
}

fn arm_two<'r>(
    arm: &mut TypedProgramBuilder<'r>,
    _: &[ProgramSlot<'r>],
    outputs: &[ProgramSlot<'r>],
) -> Result<(), SolveProgramConstructionError> {
    constant_arm(arm, outputs, 2.0)
}

fn arm_three<'r>(
    arm: &mut TypedProgramBuilder<'r>,
    _: &[ProgramSlot<'r>],
    outputs: &[ProgramSlot<'r>],
) -> Result<(), SolveProgramConstructionError> {
    constant_arm(arm, outputs, 3.0)
}

/// `2 * v[i]`, one element of a map over `i`.
fn doubled_element<'r>(
    region: &mut TypedProgramBuilder<'r>,
    captures: &[ProgramSlot<'r>],
    binders: &[ProgramSlot<'r>],
    output: ProgramSlot<'r>,
) -> Result<(), SolveProgramConstructionError> {
    let v = region.load(captures[0], span(44))?;
    let i = region.load(binders[0], span(45))?;
    let element = region.project_element_dynamic(v, &[i], span(46))?;
    let two = region.constant(SolveValue::real(profile(), 2.0), span(47))?;
    let doubled = region.binary(SolveBinaryOperator::Multiply, element, two, span(48))?;
    region.store(output, doubled, span(49))
}

/// `y = if c then 1 elseif d then 2 else 3` with `c` and `d` unknown joins
/// all three arms, and `z = {2 * v[i] for i in 1:3}` walks each element.
#[test]
fn undecided_arms_join_and_a_map_walks_each_element() {
    let arithmetic = profile();
    let scalar = SolveValueType::scalar(real());
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let program = TypedProgram::construct(arithmetic, |builder| {
        let c = input(builder, boolean.clone())?;
        let d = input(builder, boolean.clone())?;
        let v = input(builder, tensor(vec![3]))?;
        let types = vec![scalar.clone()];
        let middle = builder.conditional_arm(
            &[c, d],
            &[],
            types.clone(),
            span(3),
            second_capture_decides,
            arm_two,
        )?;
        let y = builder.conditional_chain(
            c,
            &[c, d],
            (vec![middle], types),
            span(3),
            arm_one,
            arm_three,
        )?;
        let z = builder.map(
            domain("i", 3),
            &[v],
            scalar.clone(),
            span(4),
            doubled_element,
        )?;
        output(builder, y[0], scalar.clone())?;
        output(builder, z, tensor(vec![3]))
    })
    .unwrap();
    let v = facts([1.0, 2.0, 3.0].map(SolveRealFact::exact));
    let flow = program.real_facts(&[None, None, v], &[]);
    let [Some(y), Some(z)] = flow.outputs() else {
        panic!("both outputs known")
    };
    assert_eq!(
        (y[0].low(), y[0].high(), y[0].may_be_nan()),
        (1.0, 3.0, false)
    );
    for (fact, doubled) in z.iter().zip([2.0, 4.0, 6.0]) {
        assert!(
            fact.is_finite() && fact.low() <= doubled && doubled <= fact.high(),
            "{fact:?}"
        );
    }
}
/// Owner 0 returns `x * x` for a vector `x` of two; owner 1 calls it on its
/// input and on a zero vector, and returns both results.
fn squaring_table() -> crate::SolvePureCallTable {
    let identity =
        |id| crate::SolvePureCallIdentity::issued(std::num::NonZeroU64::new(id).unwrap());
    let pair = tensor(vec![2]);
    let result = || crate::SolvePureCallOutput::result(tensor(vec![2]));
    crate::SolvePureCallTable::construct(profile(), |table| {
        let square = table.add_owner(
            identity(901),
            vec![pair.clone()],
            vec![result()],
            span(1),
            |b, inputs, outputs| {
                let x = b.load(inputs[0], span(2))?;
                let product = b.binary(SolveBinaryOperator::Multiply, x, x, span(3))?;
                b.store(outputs[0], product, span(4))
            },
        )?;
        table.add_owner(
            identity(902),
            vec![pair.clone()],
            vec![result(), result()],
            span(5),
            |b, inputs, outputs| {
                let x = b.load(inputs[0], span(6))?;
                let zero = b.constant(SolveValue::real(profile(), 0.0), span(7))?;
                let zeros = b.fill(zero, vec![2], span(8))?;
                let squared = b.call(square, &[x], span(9))?;
                let squared_zeros = b.call(square, &[zeros], span(10))?;
                b.store(outputs[0], squared[0], span(11))?;
                b.store(outputs[1], squared_zeros[0], span(12))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn a_call_carries_its_argument_facts_through_its_owner() {
    let table = squaring_table();
    let caller = table.owners()[1].body();
    let argument = facts([
        SolveRealFact::between(1.0, 2.0),
        SolveRealFact::between(-3.0, 0.5),
    ]);
    let flow = caller.real_facts(&[argument], table.owners());
    let [Some(squared), Some(zeros)] = flow.outputs() else {
        panic!("both results known")
    };
    assert!(squared[0].low() <= 1.0 && squared[0].high() >= 4.0 && squared[0].is_finite());
    assert!(squared[1].low() <= -1.5 && squared[1].high() >= 9.0 && squared[1].is_finite());
    assert!(zeros.iter().all(|fact| fact.is_zero()));
    // Without the owners the calls are not walked, and nothing is known.
    let blind = caller.real_facts(&[None], &[]);
    assert!(blind.outputs().iter().all(Option::is_none));
}

/// `f(n) = if n > 0 then g(n - 1) + 1 else 0` and `g` likewise calling `f`,
/// then an owner that returns `f(2)`.
fn counting_table() -> crate::SolvePureCallTable {
    let identity =
        |id| crate::SolvePureCallIdentity::issued(std::num::NonZeroU64::new(id).unwrap());
    let integer = SolveValueType::scalar(SolveScalarType::integer(profile()));
    let scalar = SolveValueType::scalar(real());
    let member = |id, inputs| {
        crate::SolveRecursiveMember::new(
            identity(id),
            inputs,
            vec![crate::SolvePureCallOutput::result(SolveValueType::scalar(
                real(),
            ))],
            span(id as usize),
        )
    };
    crate::SolvePureCallTable::construct(profile(), |table| {
        let group = table.add_recursive_group(
            vec![
                member(911, vec![integer.clone()]),
                member(912, vec![integer.clone()]),
            ],
            |ordinal, ids, b, inputs, outputs| {
                let next = ids[1 - ordinal];
                let n = b.load(inputs[0], span(20))?;
                let zero = b.constant(SolveValue::integer(profile(), 0).unwrap(), span(21))?;
                let positive = b.compare(SolveCompareOperator::Greater, n, zero, span(22))?;
                let result = b.conditional(
                    positive,
                    &[n],
                    vec![SolveValueType::scalar(real())],
                    span(23),
                    |region, inputs, outputs| {
                        let n = region.load(inputs[0], span(24))?;
                        let one = region
                            .constant(SolveValue::integer(profile(), 1).unwrap(), span(25))?;
                        let previous =
                            region.binary(SolveBinaryOperator::Subtract, n, one, span(26))?;
                        let rest = region.call(next, &[previous], span(27))?;
                        let step = region.constant(SolveValue::real(profile(), 1.0), span(28))?;
                        let value =
                            region.binary(SolveBinaryOperator::Add, rest[0], step, span(29))?;
                        region.store(outputs[0], value, span(30))
                    },
                    |region, _, outputs| {
                        let zero = region.constant(SolveValue::real(profile(), 0.0), span(31))?;
                        region.store(outputs[0], zero, span(32))
                    },
                )?;
                b.store(outputs[0], result[0], span(33))
            },
        )?;
        table.add_owner(
            identity(913),
            vec![scalar.clone()],
            vec![crate::SolvePureCallOutput::result(scalar.clone())],
            span(40),
            |b, _, outputs| {
                let two = b.constant(SolveValue::integer(profile(), 2).unwrap(), span(41))?;
                let counted = b.call(group[0], &[two], span(42))?;
                b.store(outputs[0], counted[0], span(43))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

/// A recursive call is walked while its argument facts change, so a known
/// count resolves; with an unknown count the recursion stops, unknown.
#[test]
fn a_recursive_call_resolves_a_known_count_and_stops_on_an_unknown_one() {
    let table = counting_table();
    let flow = table.owners()[2].body().real_facts(&[None], table.owners());
    let [Some(counted)] = flow.outputs() else {
        panic!("f(2) is known")
    };
    assert!(counted[0].low() <= 2.0 && counted[0].high() >= 2.0 && counted[0].is_finite());
    assert!(counted[0].high() - counted[0].low() < 1e-3);
    let open = table.owners()[0].body().real_facts(&[None], table.owners());
    let unknown = open.outputs()[0]
        .as_deref()
        .is_none_or(|facts| facts.iter().all(|fact| *fact == SolveRealFact::ANY));
    assert!(unknown);
}

fn scalar_real() -> SolveValueType {
    SolveValueType::scalar(real())
}

/// The guard of an `elseif`: whether the Integer capture at position 1
/// equals `value`.
fn equals_guard(
    value: i64,
) -> impl for<'r> FnOnce(
    &mut TypedProgramBuilder<'r>,
    &[ProgramSlot<'r>],
    &mut crate::SolveGuardOutputs<'r>,
) -> Result<(), SolveProgramConstructionError> {
    move |region, inputs, outputs| {
        let row = region.load(inputs[1], span(40))?;
        let value = region.constant(SolveValue::integer(profile(), value).unwrap(), span(41))?;
        let taken = region.compare(SolveCompareOperator::Equal, row, value, span(42))?;
        outputs.decide(region, taken, span(43))
    }
}

/// `y[i] = if i == 1 then 0 elseif i == 2 then x[i] else 5` over a fold: each
/// pass decides the chain, so only the taken arm's facts reach its element.
#[test]
fn an_elseif_chain_decided_by_the_binder_takes_one_arm_per_pass() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |builder| {
        let x = input(builder, tensor(vec![3]))?;
        let start = builder.constant(SolveValue::real(arithmetic, 7.0), span(2))?;
        let initial = builder.fill(start, vec![3], span(3))?;
        let chain = builder.fold(
            domain("i", 3),
            &[initial],
            &[x],
            span(4),
            |region, carried, captures, binders, outputs| {
                let current = region.load(carried[0], span(5))?;
                let x = region.load(captures[0], span(6))?;
                let row = region.load(binders[0], span(7))?;
                let one = region.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(8))?;
                let first = region.compare(SolveCompareOperator::Equal, row, one, span(9))?;
                let middle = region.conditional_arm(
                    &[x, row],
                    &[],
                    vec![scalar_real()],
                    span(15),
                    equals_guard(2),
                    |arm, inputs, outputs| {
                        let x = arm.load(inputs[0], span(11))?;
                        let row = arm.load(inputs[1], span(12))?;
                        let element = arm.project_element_dynamic(x, &[row], span(13))?;
                        arm.store(outputs[0], element, span(14))
                    },
                )?;
                let value = region.conditional_chain(
                    first,
                    &[x, row],
                    (vec![middle], vec![scalar_real()]),
                    span(15),
                    |arm, _, outputs| {
                        let zero = arm.constant(SolveValue::real(arithmetic, 0.0), span(16))?;
                        arm.store(outputs[0], zero, span(17))
                    },
                    |arm, _, outputs| {
                        let five = arm.constant(SolveValue::real(arithmetic, 5.0), span(18))?;
                        arm.store(outputs[0], five, span(19))
                    },
                )?;
                let updated = region.update_element(current, value[0], &[row], span(20))?;
                region.store(outputs[0], updated, span(21))
            },
        )?;
        output(builder, chain[0], tensor(vec![3]))
    })
    .unwrap();
    let flow = program.real_facts(&[None], &[]);
    let [Some(y)] = flow.outputs() else {
        panic!("known output")
    };
    assert!(y[0].is_zero());
    assert_eq!(y[1], SolveRealFact::ANY);
    assert_eq!(
        (y[2].low(), y[2].high(), y[2].may_be_nan()),
        (5.0, 5.0, false)
    );
}

/// `y = {if i <= 1 then 0 else x[i] for i in 1:3}`: a map is walked per
/// element with its binder exact.
#[test]
fn a_map_walks_each_element_with_its_binder_exact() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |builder| {
        let x = input(builder, tensor(vec![3]))?;
        let mapped = builder.map(
            domain("i", 3),
            &[x],
            scalar_real(),
            span(2),
            |region, captures, binders, output| {
                let x = region.load(captures[0], span(3))?;
                let row = region.load(binders[0], span(4))?;
                let one = region.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(5))?;
                let first = region.compare(SolveCompareOperator::LessEqual, row, one, span(6))?;
                let element = region.project_element_dynamic(x, &[row], span(7))?;
                let zero = region.constant(SolveValue::real(arithmetic, 0.0), span(8))?;
                let value = region.select(first, zero, element, span(9))?;
                region.store(output, value, span(10))
            },
        )?;
        output(builder, mapped, tensor(vec![3]))
    })
    .unwrap();
    let flow = program.real_facts(&[None], &[]);
    let [Some(y)] = flow.outputs() else {
        panic!("known output")
    };
    assert!(y[0].is_zero());
    assert!(!y[1].is_zero() && !y[2].is_zero());
}

/// `s = 0; for i in 1:n loop s := s + 0; end for`: exactly zero when the
/// walk fits the budget, unknown when its passes would not.
#[test]
fn a_fold_past_the_work_budget_leaves_its_result_unknown() {
    let arithmetic = profile();
    let sum = |passes: i64| {
        TypedProgram::construct(arithmetic, |builder| {
            let zero = builder.constant(SolveValue::real(arithmetic, 0.0), span(2))?;
            let total = builder.fold(
                domain("i", passes),
                &[zero],
                &[],
                span(3),
                |region, carried, _, _, outputs| {
                    let current = region.load(carried[0], span(4))?;
                    let zero = region.constant(SolveValue::real(arithmetic, 0.0), span(5))?;
                    let next = region.binary(SolveBinaryOperator::Add, current, zero, span(6))?;
                    region.store(outputs[0], next, span(7))
                },
            )?;
            output(builder, total[0], scalar_real())
        })
        .unwrap()
    };
    let small = sum(10).real_facts(&[], &[]);
    assert!(
        small.outputs()[0]
            .as_deref()
            .is_some_and(|facts| facts[0].is_zero())
    );
    let large = sum(10_000_000).real_facts(&[], &[]);
    assert!(
        large.outputs()[0]
            .as_deref()
            .is_none_or(|facts| !facts[0].is_zero())
    );
}

/// `f(n) = if n < 2^30 then f(2n) + f(2n + 1) else 0`, called as `f(1)`:
/// every node of its call tree has new argument facts, so only the work
/// budget stops it, about a billion walks short of the tree. Its result is
/// unknown, and the analysis returns at once.
#[test]
fn a_branching_recursion_stops_at_the_work_budget() {
    let identity =
        |id| crate::SolvePureCallIdentity::issued(std::num::NonZeroU64::new(id).unwrap());
    let integer = SolveValueType::scalar(SolveScalarType::integer(profile()));
    let table = crate::SolvePureCallTable::construct(profile(), |table| {
        let group = table.add_recursive_group(
            vec![crate::SolveRecursiveMember::new(
                identity(921),
                vec![integer.clone()],
                vec![crate::SolvePureCallOutput::result(SolveValueType::scalar(
                    real(),
                ))],
                span(921),
            )],
            |_, ids, b, inputs, outputs| {
                let me = ids[0];
                let n = b.load(inputs[0], span(50))?;
                let limit =
                    b.constant(SolveValue::integer(profile(), 1 << 30).unwrap(), span(51))?;
                let small = b.compare(SolveCompareOperator::Less, n, limit, span(52))?;
                let result = b.conditional(
                    small,
                    &[n],
                    vec![SolveValueType::scalar(real())],
                    span(53),
                    |region, inputs, outputs| {
                        let n = region.load(inputs[0], span(54))?;
                        let two = region
                            .constant(SolveValue::integer(profile(), 2).unwrap(), span(55))?;
                        let one = region
                            .constant(SolveValue::integer(profile(), 1).unwrap(), span(56))?;
                        let left =
                            region.binary(SolveBinaryOperator::Multiply, n, two, span(57))?;
                        let right = region.binary(SolveBinaryOperator::Add, left, one, span(58))?;
                        let a = region.call(me, &[left], span(59))?;
                        let b2 = region.call(me, &[right], span(60))?;
                        let value =
                            region.binary(SolveBinaryOperator::Add, a[0], b2[0], span(61))?;
                        region.store(outputs[0], value, span(62))
                    },
                    |region, _, outputs| {
                        let zero = region.constant(SolveValue::real(profile(), 0.0), span(63))?;
                        region.store(outputs[0], zero, span(64))
                    },
                )?;
                b.store(outputs[0], result[0], span(65))
            },
        )?;
        table.add_owner(
            identity(922),
            vec![SolveValueType::scalar(real())],
            vec![crate::SolvePureCallOutput::result(SolveValueType::scalar(
                real(),
            ))],
            span(66),
            |b, _, outputs| {
                let one = b.constant(SolveValue::integer(profile(), 1).unwrap(), span(67))?;
                let r = b.call(group[0], &[one], span(68))?;
                b.store(outputs[0], r[0], span(69))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let flow = table.owners()[1].body().real_facts(&[None], table.owners());
    let [result] = flow.outputs() else {
        panic!("one output")
    };
    assert!(
        result
            .as_ref()
            .is_none_or(|facts| facts[0] == SolveRealFact::ANY)
    );
}

/// GALEC's saturation of a `min = -2, max = 3` variable, `x` unknown:
/// `y = if x < -2 then -2 else x; z = if y > 3 then 3 else y`, optionally
/// with the bound on the left (`-2 > x`), then optionally a finite check.
fn saturated(mirrored: bool, checked: bool) -> TypedProgram {
    let arithmetic = profile();
    TypedProgram::construct(arithmetic, |builder| {
        let x = input(builder, scalar_real())?;
        let low = builder.constant(SolveValue::real(arithmetic, -2.0), span(2))?;
        let high = builder.constant(SolveValue::real(arithmetic, 3.0), span(3))?;
        let below = if mirrored {
            builder.compare(SolveCompareOperator::Greater, low, x, span(4))?
        } else {
            builder.compare(SolveCompareOperator::Less, x, low, span(4))?
        };
        let y = builder.select(below, low, x, span(5))?;
        let above = builder.compare(SolveCompareOperator::Greater, y, high, span(6))?;
        let z = builder.select(above, high, y, span(7))?;
        if checked {
            builder.check_finite(z, crate::SolveFiniteCheck::Input { coordinate: 0 }, span(8))?;
        }
        output(builder, z, scalar_real())
    })
    .unwrap()
}

/// Saturation bounds the value but lets NaN through (every ordering with NaN
/// is false); a finite check after it leaves exactly the declared range.
#[test]
fn saturation_bounds_a_value_and_a_finite_check_removes_nan() {
    for mirrored in [false, true] {
        let flow = saturated(mirrored, false).real_facts(&[None], &[]);
        let fact = flow.outputs()[0].as_deref().unwrap()[0];
        assert_eq!(
            (fact.low(), fact.high(), fact.may_be_nan()),
            (-2.0, 3.0, true)
        );
        let flow = saturated(mirrored, true).real_facts(&[None], &[]);
        let fact = flow.outputs()[0].as_deref().unwrap()[0];
        assert_eq!(
            (fact.low(), fact.high(), fact.may_be_nan()),
            (-2.0, 3.0, false)
        );
    }
}

/// `if x < b then b else x` does not bound `x` by `b` when `b` may be NaN:
/// then the comparison is false for every `x`. The taken `b` is not NaN
/// (a true ordering rules NaN out) and lies above `x`.
#[test]
fn a_comparison_with_a_possible_nan_bounds_nothing_when_false() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |builder| {
        let x = input(builder, scalar_real())?;
        let b = input(builder, scalar_real())?;
        let below = builder.compare(SolveCompareOperator::Less, x, b, span(4))?;
        let y = builder.select(below, b, x, span(5))?;
        output(builder, y, scalar_real())
    })
    .unwrap();
    let x = facts([SolveRealFact::between(-10.0, 10.0)]);
    let maybe_nan = facts([SolveRealFact::ANY]);
    let flow = program.real_facts(&[x.clone(), maybe_nan], &[]);
    let fact = flow.outputs()[0].as_deref().unwrap()[0];
    assert_eq!(
        (fact.low(), fact.high(), fact.may_be_nan()),
        (-10.0, f64::INFINITY, false)
    );
    let flow = program.real_facts(&[x, facts([SolveRealFact::between(0.0, 1.0)])], &[]);
    let fact = flow.outputs()[0].as_deref().unwrap()[0];
    assert_eq!(
        (fact.low(), fact.high(), fact.may_be_nan()),
        (0.0, 10.0, false)
    );
}

/// Every refinement holds on random binary32 values: where `x op b` is
/// `holds`, `x` lies inside its refined fact.
#[test]
fn every_refinement_holds_on_the_values_that_take_its_branch() {
    let operators = [
        SolveCompareOperator::Less,
        SolveCompareOperator::LessEqual,
        SolveCompareOperator::Greater,
        SolveCompareOperator::GreaterEqual,
        SolveCompareOperator::Equal,
        SolveCompareOperator::NotEqual,
    ];
    let mut state = 0x2545_f491_4f6c_dd1d_u64;
    let mut next = || {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        state
    };
    let specials = [
        0.0,
        -0.0,
        1.0,
        -1.0,
        f32::INFINITY,
        f32::NEG_INFINITY,
        f32::NAN,
        f32::MAX,
    ];
    let draw = |next: &mut dyn FnMut() -> u64| {
        let bits = next();
        if bits.is_multiple_of(4) {
            specials[(bits >> 8) as usize % specials.len()]
        } else {
            ((bits >> 16) as i32 as f32) / 65536.0
        }
    };
    for _ in 0..200_000 {
        let (x, b) = (draw(&mut next), draw(&mut next));
        let mut fact = |v: f32| {
            let other = draw(&mut next);
            if v.is_nan() {
                SolveRealFact::ANY
            } else {
                SolveRealFact::between(
                    f64::from(v.min(other).min(v)),
                    f64::from(v.max(other).max(v)),
                )
            }
        };
        let (fx, fb) = (fact(x), fact(b));
        for operator in operators {
            let holds = match operator {
                SolveCompareOperator::Less => x < b,
                SolveCompareOperator::LessEqual => x <= b,
                SolveCompareOperator::Greater => x > b,
                SolveCompareOperator::GreaterEqual => x >= b,
                SolveCompareOperator::Equal => x == b,
                SolveCompareOperator::NotEqual => x != b,
            };
            let refined = fx.refined(operator, fb, holds);
            assert!(
                holds_value(refined, x),
                "{x} {operator:?} {b} = {holds}: {refined:?} from {fx:?}, {fb:?}"
            );
        }
    }
}

fn holds_value(fact: SolveRealFact, value: f32) -> bool {
    if value.is_nan() {
        fact.may_be_nan()
    } else {
        fact.low() <= f64::from(value) && f64::from(value) <= fact.high()
    }
}

/// `Real(0)`, the spelling of an Integer literal in a Real context, is an
/// exact zero; an Integer of unknown value converts to an unknown Real.
#[test]
fn a_converted_integer_literal_keeps_its_value() {
    let arithmetic = profile();
    let integer = SolveValueType::scalar(SolveScalarType::integer(arithmetic));
    let program = TypedProgram::construct(arithmetic, |builder| {
        let unknown = input(builder, integer.clone())?;
        let zero = builder.constant(SolveValue::integer(arithmetic, 0).unwrap(), span(2))?;
        let converted = builder.convert(SolveConversionOperator::IntegerToReal, zero, span(3))?;
        output(builder, converted, scalar_real())?;
        let other = builder.convert(SolveConversionOperator::IntegerToReal, unknown, span(4))?;
        output(builder, other, scalar_real())
    })
    .unwrap();
    let flow = program.real_facts(&[None], &[]);
    let [Some(zero), other] = flow.outputs() else {
        panic!("two outputs, the first known")
    };
    assert!(zero[0].is_zero());
    assert!(other.as_ref().is_none_or(|other| !other[0].is_zero()));
}

/// A fold whose continuation `i <= limit` the binder decides runs exactly
/// the passes it allows; one whose continuation is unknown may stop before
/// any pass, so its result is the hull of every possible exit.
fn writes_one_while(decided: bool) -> TypedProgram {
    let arithmetic = profile();
    TypedProgram::construct(arithmetic, |builder| {
        let flag = input(builder, SolveValueType::scalar(SolveScalarType::Boolean))?;
        let zero = builder.constant(SolveValue::real(arithmetic, 0.0), span(2))?;
        let initial = builder.fill(zero, vec![3], span(3))?;
        let ones = builder.fold_while(
            domain("i", 3),
            &[initial],
            &[flag],
            span(4),
            |region, _carried, captures, binders, outputs| {
                let go = if decided {
                    let row = region.load(binders[0], span(5))?;
                    let two =
                        region.constant(SolveValue::integer(arithmetic, 2).unwrap(), span(6))?;
                    region.compare(SolveCompareOperator::LessEqual, row, two, span(7))?
                } else {
                    region.load(captures[0], span(8))?
                };
                region.store(outputs[0], go, span(9))
            },
            |region, carried, _captures, binders, outputs| {
                let current = region.load(carried[0], span(10))?;
                let row = region.load(binders[0], span(11))?;
                let one = region.constant(SolveValue::real(arithmetic, 1.0), span(12))?;
                let updated = region.update_element(current, one, &[row], span(13))?;
                region.store(outputs[0], updated, span(14))
            },
        )?;
        output(builder, ones[0], tensor(vec![3]))
    })
    .unwrap()
}

#[test]
fn a_continuation_ends_the_walk_where_it_ends_the_loop() {
    let decided = writes_one_while(true).real_facts(&[None], &[]);
    let [Some(cells)] = decided.outputs() else {
        panic!("known output")
    };
    assert_eq!(cells[0], SolveRealFact::exact(1.0));
    assert_eq!(cells[1], SolveRealFact::exact(1.0));
    assert!(cells[2].is_zero());
    let undecided = writes_one_while(false).real_facts(&[None], &[]);
    let [Some(cells)] = undecided.outputs() else {
        panic!("known output")
    };
    for cell in cells.iter() {
        assert_eq!(*cell, SolveRealFact::between(0.0, 1.0));
    }
}

/// `identity(2)` as GALEC spells it: a fold over cells whose element is the
/// Integer `if i == j then 1 else 0` converted to Real. The binders decide
/// each select, so the off-diagonal cells are exact zeros.
#[test]
fn a_decided_integer_select_keeps_the_taken_arm() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |builder| {
        let start = builder.constant(SolveValue::real(arithmetic, 7.0), span(2))?;
        let initial = builder.fill(start, vec![2, 2], span(3))?;
        let mut cells = domain("i", 2);
        let mut column = domain("j", 2).binders.remove(0);
        column.id = 1;
        cells.binders.push(column);
        let identity = builder.fold(
            cells,
            &[initial],
            &[],
            span(4),
            |region, carried, _captures, binders, outputs| {
                let current = region.load(carried[0], span(5))?;
                let row = region.load(binders[0], span(6))?;
                let column = region.load(binders[1], span(7))?;
                let diagonal = region.compare(SolveCompareOperator::Equal, row, column, span(8))?;
                let one = region.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(9))?;
                let zero =
                    region.constant(SolveValue::integer(arithmetic, 0).unwrap(), span(10))?;
                let chosen = region.select(diagonal, one, zero, span(11))?;
                let value =
                    region.convert(SolveConversionOperator::IntegerToReal, chosen, span(12))?;
                let updated = region.update_element(current, value, &[row, column], span(13))?;
                region.store(outputs[0], updated, span(14))
            },
        )?;
        output(builder, identity[0], tensor(vec![2, 2]))
    })
    .unwrap();
    let flow = program.real_facts(&[], &[]);
    let [Some(cells)] = flow.outputs() else {
        panic!("known output")
    };
    assert_eq!(cells[0], SolveRealFact::exact(1.0));
    assert!(cells[1].is_zero() && cells[2].is_zero());
    assert_eq!(cells[3], SolveRealFact::exact(1.0));
}
