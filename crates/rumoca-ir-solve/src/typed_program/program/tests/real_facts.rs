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
    let flow = program.real_facts(&[]);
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
    let flow = program.real_facts(&[left.clone(), finite]);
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
    let flow = program.real_facts(&[left, None]);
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
    let flow = program.real_facts(&[None]);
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
    let flow = program.real_facts(&[None]);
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
    let flow = program.real_facts(&[x, v]);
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
    let flow = program.real_facts(&[None, None, v]);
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
