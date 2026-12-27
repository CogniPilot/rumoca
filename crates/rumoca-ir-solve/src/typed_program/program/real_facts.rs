//! Per-element Real value facts of one typed program body: an interval and
//! whether the element may be NaN (see [`SolveRealFact`]).
//!
//! The facts are what a printer needs to leave exact zero terms out of a
//! product: a term whose fact [`SolveRealFact::is_zero`] holds adds a zero to
//! an ordered sum seeded with +0, which changes no bit of the sum. They are
//! computed on demand from the body and the facts of its inputs; nothing is
//! stored with the program.
//!
//! Folds and maps over a constant domain are walked pass by pass, so their
//! binders are exact and an element update lands on one element. A select or
//! conditional whose decision those binders fix takes one arm. A pure call is
//! walked into its owner's body with the facts of its arguments, once per
//! owner and argument facts; a recursive call is not. A walk that would exceed
//! [`WORK_BUDGET`] element steps (callee walks included), and every operation
//! not modelled here (native bodies, calls carrying state or runtime tensors),
//! leaves its results unknown, which is always sound.

mod calls;
mod fact;
pub(super) mod shape;

use calls::Calls;
pub use fact::SolveRealFact;
use shape::{Source, row_major_offset};

use std::rc::Rc;

use super::{
    SolveBinaryOperator, SolveCompareOperator, SolveConditionalArm, SolveConversionOperator,
    SolveOperation, SolveProgramRegion, SolveRegisterId, SolveScalarType, SolveSlot,
    SolveStorageClass, SolveUnaryOperator, SolveValueType, TypedProgram,
};
use crate::typed_program::SolvePureCallOwner;
use crate::typed_program::integer_interval::{
    SolveIntegerInterval, scalar_integer_domain, transfer_integer_intervals,
};
use crate::{SolveRealFormat, SolveValueKind};
use rumoca_core::StructuredIndexDomain;

/// Element steps one analysis may take before it stops refining.
const WORK_BUDGET: u64 = 500_000;
/// A value with more elements than this is not tracked element by element.
const ELEMENT_LIMIT: u32 = 4096;

/// The facts of one value, element by element in row-major order; `None`
/// when nothing is known (or the value is not Real).
pub(crate) type SolveValueFacts = Option<Rc<[SolveRealFact]>>;

/// The facts the analysis proved for one body's registers.
#[derive(Debug, Clone)]
pub struct SolveRealFlow {
    registers: Vec<SolveValueFacts>,
    outputs: Vec<SolveValueFacts>,
}

impl SolveRealFlow {
    /// The fact of element `element` of `register`.
    #[must_use]
    pub fn element(&self, register: SolveRegisterId, element: usize) -> SolveRealFact {
        element_of(
            self.registers
                .get(register.index())
                .cloned()
                .flatten()
                .as_ref(),
            element,
        )
    }

    /// The facts of `register`, when known.
    #[must_use]
    pub fn register(&self, register: SolveRegisterId) -> Option<&[SolveRealFact]> {
        self.registers.get(register.index())?.as_deref()
    }

    /// The facts of the body's outputs, in Output slot order.
    #[must_use]
    pub fn outputs(&self) -> &[SolveValueFacts] {
        &self.outputs
    }
}

impl TypedProgram {
    /// The Real facts of this body when its `n`-th Input slot holds a value
    /// with facts `inputs[n]` (unknown when absent). Its calls are walked into
    /// `owners`, the owners of the table it was built against; a call to an
    /// owner not among them leaves its results unknown.
    #[must_use]
    pub fn real_facts(
        &self,
        inputs: &[SolveValueFacts],
        owners: &[SolvePureCallOwner],
    ) -> SolveRealFlow {
        let mut work = Work {
            spent: 0,
            calls: Calls::new(owners),
        };
        let seeds = inputs.iter().cloned().map(Seed::real).collect::<Vec<_>>();
        let walk = Walk::run(self, &seeds, &mut work);
        SolveRealFlow {
            registers: walk.registers,
            outputs: walk.outputs.into_iter().map(|seed| seed.real).collect(),
        }
    }
}

fn element_of(facts: Option<&Rc<[SolveRealFact]>>, element: usize) -> SolveRealFact {
    facts
        .and_then(|facts| facts.get(element).copied())
        .unwrap_or(SolveRealFact::ANY)
}

/// What is known of one region input or output: its Real facts, its
/// Integer interval (a binder is a point) and its Boolean value.
#[derive(Clone, Default)]
struct Seed {
    real: SolveValueFacts,
    integer: Option<SolveIntegerInterval>,
    point: Option<i64>,
    boolean: Option<bool>,
}

impl Seed {
    fn real(real: SolveValueFacts) -> Self {
        Self {
            real,
            ..Self::default()
        }
    }

    fn point(point: i64) -> Self {
        Self {
            point: Some(point),
            ..Self::default()
        }
    }

    /// What holds on either of two paths.
    fn hull(&self, other: &Self) -> Self {
        let real = match (&self.real, &other.real) {
            (Some(lhs), Some(rhs)) if lhs.len() == rhs.len() => Some(
                lhs.iter()
                    .zip(rhs.iter())
                    .map(|(l, r)| l.hull(*r))
                    .collect(),
            ),
            _ => None,
        };
        let integer = self.integer.zip(other.integer).map(|(l, r)| l.hull(r));
        let boolean = self.boolean.filter(|value| other.boolean == Some(*value));
        Self {
            real,
            integer,
            point: None,
            boolean,
        }
    }
}

/// A conditional's first arm, its else-if arms and its last arm.
type Arms<'a> = (
    &'a SolveProgramRegion,
    &'a [SolveConditionalArm],
    &'a SolveProgramRegion,
);

struct Work<'t> {
    spent: u64,
    calls: Calls<'t>,
}

impl Work<'_> {
    /// Spend `steps`; false once the budget is gone.
    fn spend(&mut self, steps: u64) -> bool {
        self.spent = self.spent.saturating_add(steps);
        self.spent <= WORK_BUDGET
    }
}

struct Walk<'p> {
    types: &'p [SolveValueType],
    registers: Vec<SolveValueFacts>,
    integers: Vec<Option<SolveIntegerInterval>>,
    slots: Vec<SolveValueFacts>,
    slot_integers: Vec<Option<SolveIntegerInterval>>,
    booleans: Vec<Option<bool>>,
    slot_booleans: Vec<Option<bool>>,
    /// The scalar Real comparison each Boolean register holds, if any.
    comparisons: Vec<Option<Comparison>>,
    outputs: Vec<Seed>,
}

/// `lhs operator rhs` over scalar Reals.
#[derive(Clone, Copy)]
struct Comparison {
    operator: SolveCompareOperator,
    lhs: SolveRegisterId,
    rhs: SolveRegisterId,
}

impl<'p> Walk<'p> {
    /// Walk `body` with `seeds` in its Input slots, in slot order.
    fn run(body: &'p TypedProgram, seeds: &[Seed], work: &mut Work<'_>) -> Self {
        let slots = body.slots();
        let (slot_facts, slot_integers, slot_booleans) = seed_slots(slots, seeds);
        let mut walk = Self {
            types: body.register_types(),
            registers: vec![None; body.register_types().len()],
            integers: vec![None; body.register_types().len()],
            slots: slot_facts,
            slot_integers,
            booleans: vec![None; body.register_types().len()],
            slot_booleans,
            comparisons: vec![None; body.register_types().len()],
            outputs: Vec::new(),
        };
        for issued in body.operations() {
            let operation = issued.operation();
            transfer_integer_intervals(
                operation,
                walk.types,
                &mut walk.integers,
                &mut walk.slot_integers,
            );
            walk.transfer(operation, work);
        }
        walk.outputs = slots
            .iter()
            .enumerate()
            .filter(|(_, slot)| slot.storage() == SolveStorageClass::Output)
            .map(|(index, _)| Seed {
                real: walk.slots[index].clone(),
                integer: walk.slot_integers[index],
                point: None,
                boolean: walk.slot_booleans[index],
            })
            .collect();
        walk
    }

    fn format(&self, register: SolveRegisterId) -> Option<SolveRealFormat> {
        match self.types.get(register.index())?.element_type() {
            SolveScalarType::Real { format, .. } => Some(format),
            _ => None,
        }
    }

    fn seed(&self, register: SolveRegisterId) -> Seed {
        Seed {
            real: self.facts(register),
            integer: self.integers.get(register.index()).copied().flatten(),
            point: None,
            boolean: self.boolean(register),
        }
    }

    fn boolean(&self, register: SolveRegisterId) -> Option<bool> {
        self.booleans.get(register.index()).copied().flatten()
    }

    fn facts(&self, register: SolveRegisterId) -> Option<Rc<[SolveRealFact]>> {
        self.registers.get(register.index()).cloned().flatten()
    }

    fn element(&self, register: SolveRegisterId, element: usize) -> SolveRealFact {
        element_of(self.facts(register).as_ref(), element)
    }

    fn count(&self, register: SolveRegisterId) -> usize {
        self.types
            .get(register.index())
            .map_or(0, |value_type| value_type.scalar_count() as usize)
    }

    fn dimensions(&self, register: SolveRegisterId) -> &'p [u32] {
        self.types
            .get(register.index())
            .map_or(&[], |value_type| value_type.dimensions())
    }

    fn point(&self, register: SolveRegisterId) -> Option<i64> {
        let interval = self.integers.get(register.index()).copied().flatten()?;
        (interval.low() == interval.high()).then_some(interval.low())
    }

    /// Set `destination` from one fact per element; unknown when it is not a
    /// tracked Real value or `work` is spent.
    fn set(
        &mut self,
        destination: SolveRegisterId,
        work: &mut Work<'_>,
        element: impl Fn(&Self, usize) -> SolveRealFact,
    ) {
        let count = self.count(destination);
        let facts = (self.format(destination).is_some()
            && count as u64 <= u64::from(ELEMENT_LIMIT)
            && work.spend(count as u64))
        .then(|| (0..count).map(|index| element(self, index)).collect());
        if let Some(slot) = self.registers.get_mut(destination.index()) {
            *slot = facts;
        }
    }

    fn clear(&mut self, destination: SolveRegisterId) {
        if let Some(slot) = self.registers.get_mut(destination.index()) {
            *slot = None;
        }
    }

    fn forget(&mut self, operation: &SolveOperation) {
        operation.visit_output_registers(|register| {
            if let Some(slot) = self.registers.get_mut(register.index()) {
                *slot = None;
            }
        });
    }

    fn transfer(&mut self, operation: &SolveOperation, work: &mut Work<'_>) {
        use SolveOperation as O;
        match operation {
            O::Constant { destination, value } => self.constant(*destination, value.kind(), work),
            O::Convert {
                destination,
                operator: SolveConversionOperator::IntegerToReal,
                operand,
            } => self.integer_to_real(*destination, *operand, work),
            O::Load { destination, slot } => self.load(*destination, slot.index()),
            O::Store { slot, source } => self.store(slot.index(), *source),
            O::Compare {
                destination,
                operator,
                lhs,
                rhs,
            } => self.comparison(*destination, *operator, *lhs, *rhs),
            O::Conditional {
                condition,
                captures,
                destinations,
                if_true,
                else_ifs,
                otherwise,
            } => {
                let arms = (if_true.as_ref(), &else_ifs[..], otherwise.as_ref());
                self.conditional(*condition, captures, destinations, arms, work);
            }
            O::Call { .. } => self.call(operation, work),
            O::Unary {
                destination,
                operator,
                operand,
            } => self.unary(*destination, *operator, *operand, work),
            O::Binary {
                destination,
                operator,
                lhs,
                rhs,
            } => self.elementwise(*destination, *operator, (*lhs, *rhs), work),
            O::Scale {
                destination,
                aggregate,
                scalar,
            } => self.broadcast(
                *destination,
                SolveBinaryOperator::Multiply,
                (*aggregate, *scalar),
                false,
                work,
            ),
            O::BroadcastBinary {
                destination,
                operator,
                aggregate,
                scalar,
                scalar_on_lhs,
            } => self.broadcast(
                *destination,
                *operator,
                (*aggregate, *scalar),
                *scalar_on_lhs,
                work,
            ),
            O::MatrixMultiply {
                destination,
                lhs,
                rhs,
            } => self.matrix_multiply(*destination, *lhs, *rhs, work),
            O::UpdateElement {
                destination,
                aggregate,
                value,
                indices,
            } => self.update_element(*destination, *aggregate, *value, indices, work),
            O::Select {
                destination,
                condition,
                if_true,
                if_false,
            } => self.select(*destination, *condition, (*if_true, *if_false), work),
            O::CheckFinite { operand, .. } => self.check_finite(*operand, work),
            O::Map {
                domain,
                captures,
                destination,
                body,
            } => self.map(domain, captures, *destination, body, work),
            O::Fold { state_captures, .. } if state_captures.is_empty() => {
                self.fold(operation, work);
            }
            _ => match self.sources(operation) {
                Some((destination, sources)) => self.copy(destination, &sources, work),
                None => self.forget(operation),
            },
        }
    }

    fn load(&mut self, destination: SolveRegisterId, slot: usize) {
        self.registers[destination.index()] = self.slots[slot].clone();
        self.booleans[destination.index()] = self.slot_booleans[slot];
    }

    fn store(&mut self, slot: usize, source: SolveRegisterId) {
        self.slots[slot] = self.facts(source);
        self.slot_booleans[slot] = self.boolean(source);
    }

    /// The element sources of a reshaping or assembling operation.
    fn sources(&self, operation: &SolveOperation) -> Option<(SolveRegisterId, Vec<Source>)> {
        use SolveOperation as O;
        let parts = |operands: &[SolveRegisterId], axis| self.parts(operands, axis);
        let (destination, sources) = match operation {
            O::Transpose {
                destination,
                operand,
            } => (
                *destination,
                shape::transpose(*operand, self.dimensions(*operand))?,
            ),
            O::Identity { destination } => {
                (*destination, shape::identity(self.dimensions(*destination)))
            }
            O::Diagonal {
                destination,
                operand,
            } => (
                *destination,
                shape::diagonal(*operand, self.count(*operand)),
            ),
            O::Fill { destination, value } => {
                (*destination, shape::fill(*value, self.count(*destination)))
            }
            O::ConstructAggregate {
                destination,
                elements,
            } => (*destination, shape::aggregate(parts(elements, None))),
            O::Concatenate {
                destination,
                axis,
                operands,
            } => {
                let axis = *axis as usize;
                let parts = parts(operands, Some(axis));
                (
                    *destination,
                    shape::concatenate(self.dimensions(*destination), axis, &parts)?,
                )
            }
            O::ProjectElement {
                destination,
                aggregate,
                indices,
            } => {
                let offset = row_major_offset(
                    self.dimensions(*aggregate),
                    indices.iter().map(|&i| i64::from(i)),
                );
                (
                    *destination,
                    vec![offset.map_or(Source::Unknown, |offset| {
                        Source::Element(*aggregate, offset)
                    })],
                )
            }
            O::ProjectElementDynamic {
                destination,
                aggregate,
                indices,
            } => {
                let offset = self.modelica_offset(*aggregate, indices);
                (
                    *destination,
                    vec![offset.map_or(Source::Unknown, |offset| {
                        Source::Element(*aggregate, offset)
                    })],
                )
            }
            O::ProjectSlice {
                destination,
                aggregate,
                origin,
            } => {
                let (source, target) = (self.dimensions(*aggregate), self.dimensions(*destination));
                (
                    *destination,
                    shape::slice(*aggregate, source, target, origin),
                )
            }
            _ => return None,
        };
        Some((destination, sources))
    }

    /// Each operand with its extent along `axis`, or its element count.
    fn parts(
        &self,
        operands: &[SolveRegisterId],
        axis: Option<usize>,
    ) -> Vec<(SolveRegisterId, usize)> {
        let extent = |operand: SolveRegisterId| match axis {
            Some(axis) => self.dimensions(operand).get(axis).copied().unwrap_or(1) as usize,
            None => self.count(operand),
        };
        operands
            .iter()
            .map(|&operand| (operand, extent(operand)))
            .collect()
    }

    fn source(&self, source: Option<&Source>) -> SolveRealFact {
        match source {
            Some(Source::Element(register, element)) => self.element(*register, *element),
            Some(Source::Exact(value)) => SolveRealFact::exact(*value),
            Some(Source::Unknown) | None => SolveRealFact::ANY,
        }
    }

    fn copy(&mut self, destination: SolveRegisterId, sources: &[Source], work: &mut Work<'_>) {
        self.set(destination, work, |walk, index| {
            walk.source(sources.get(index))
        });
    }

    fn constant(
        &mut self,
        destination: SolveRegisterId,
        value: SolveValueKind,
        work: &mut Work<'_>,
    ) {
        let fact = match value {
            SolveValueKind::Real32(bits) => SolveRealFact::exact(f64::from(f32::from_bits(bits))),
            SolveValueKind::Real64(bits) => SolveRealFact::exact(f64::from_bits(bits)),
            SolveValueKind::Boolean(value) => {
                self.booleans[destination.index()] = Some(value);
                return self.clear(destination);
            }
            SolveValueKind::Integer(_) => return self.clear(destination),
        };
        self.set(destination, work, |_, _| fact);
    }

    /// An Integer converted to Real: its interval, when every Integer in it
    /// converts exactly (at most 2^24 in magnitude, exact in binary32 and
    /// binary64), so a converted `0` is an exact zero.
    fn integer_to_real(
        &mut self,
        destination: SolveRegisterId,
        operand: SolveRegisterId,
        work: &mut Work<'_>,
    ) {
        const EXACT: i64 = 1 << 24;
        let interval = self
            .integers
            .get(operand.index())
            .copied()
            .flatten()
            .filter(|interval| interval.low() >= -EXACT && interval.high() <= EXACT);
        match interval {
            Some(interval) => {
                #[allow(clippy::cast_precision_loss)] // exact: at most 2^24 in magnitude
                let fact = SolveRealFact::between(interval.low() as f64, interval.high() as f64);
                self.set(destination, work, |_, _| fact);
            }
            None => self.clear(destination),
        }
    }

    fn update_element(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        value: SolveRegisterId,
        indices: &[SolveRegisterId],
        work: &mut Work<'_>,
    ) {
        let offset = self.modelica_offset(aggregate, indices);
        let fact = self.element(value, 0);
        self.set(destination, work, |walk, index| match offset {
            Some(offset) if offset == index => fact,
            Some(_) => walk.element(aggregate, index),
            None => walk.element(aggregate, index).hull(fact),
        });
    }

    fn select(
        &mut self,
        destination: SolveRegisterId,
        condition: SolveRegisterId,
        (if_true, if_false): (SolveRegisterId, SolveRegisterId),
        work: &mut Work<'_>,
    ) {
        let chosen = self.boolean(condition);
        // The shared Integer transfer hulls both arms; a decided select takes one.
        if let Some(taken) = chosen {
            let source = if taken { if_true } else { if_false };
            self.integers[destination.index()] = self.integers[source.index()];
        }
        self.booleans[destination.index()] = match chosen {
            Some(true) => self.boolean(if_true),
            Some(false) => self.boolean(if_false),
            None => self
                .boolean(if_true)
                .filter(|v| self.boolean(if_false) == Some(*v)),
        };
        let comparison = self.comparisons.get(condition.index()).copied().flatten();
        self.set(destination, work, |walk, index| {
            let taken = walk.where_compared(comparison, if_true, index, true);
            let other = walk.where_compared(comparison, if_false, index, false);
            match chosen {
                Some(true) => taken,
                Some(false) => other,
                None => taken.hull(other),
            }
        });
    }

    /// Element `index` of `register` where `comparison` evaluated to
    /// `holds`: refined when the register is one of its operands.
    fn where_compared(
        &self,
        comparison: Option<Comparison>,
        register: SolveRegisterId,
        index: usize,
        holds: bool,
    ) -> SolveRealFact {
        let fact = self.element(register, index);
        let Some(Comparison { operator, lhs, rhs }) = comparison else {
            return fact;
        };
        if register == lhs {
            fact.refined(operator, self.element(rhs, 0), holds)
        } else if register == rhs {
            fact.refined(mirrored(operator), self.element(lhs, 0), holds)
        } else {
            fact
        }
    }

    /// A comparison's Boolean value when its Integer intervals decide it,
    /// and, between scalar Reals, the comparison a select may refine by.
    fn comparison(
        &mut self,
        destination: SolveRegisterId,
        operator: SolveCompareOperator,
        lhs: SolveRegisterId,
        rhs: SolveRegisterId,
    ) {
        self.booleans[destination.index()] = self.compare(operator, lhs, rhs);
        let real = |register| self.format(register).is_some() && self.count(register) == 1;
        self.comparisons[destination.index()] =
            (real(lhs) && real(rhs)).then_some(Comparison { operator, lhs, rhs });
    }

    /// The Boolean value of an Integer comparison its intervals decide.
    fn compare(
        &self,
        operator: SolveCompareOperator,
        lhs: SolveRegisterId,
        rhs: SolveRegisterId,
    ) -> Option<bool> {
        let lhs = self.integers.get(lhs.index()).copied().flatten()?;
        let rhs = self.integers.get(rhs.index()).copied().flatten()?;
        let (below, above) = (lhs.high() < rhs.low(), lhs.low() > rhs.high());
        let equal = lhs.low() == lhs.high() && rhs.low() == rhs.high() && lhs.low() == rhs.low();
        let (at_most, at_least) = (lhs.high() <= rhs.low(), lhs.low() >= rhs.high());
        match operator {
            SolveCompareOperator::Less if below => Some(true),
            SolveCompareOperator::Less if at_least => Some(false),
            SolveCompareOperator::LessEqual if at_most => Some(true),
            SolveCompareOperator::LessEqual if above => Some(false),
            SolveCompareOperator::Greater if above => Some(true),
            SolveCompareOperator::Greater if at_most => Some(false),
            SolveCompareOperator::GreaterEqual if at_least => Some(true),
            SolveCompareOperator::GreaterEqual if below => Some(false),
            SolveCompareOperator::Equal | SolveCompareOperator::NotEqual if equal => {
                Some(operator == SolveCompareOperator::Equal)
            }
            SolveCompareOperator::Equal | SolveCompareOperator::NotEqual if below || above => {
                Some(operator == SolveCompareOperator::NotEqual)
            }
            _ => None,
        }
    }

    /// What holds after the arm taken: each arm whose decision is not
    /// proven false contributes, and a proven-true decision ends the chain.
    fn conditional(
        &mut self,
        condition: SolveRegisterId,
        captures: &[SolveRegisterId],
        destinations: &[SolveRegisterId],
        (if_true, else_ifs, otherwise): Arms<'_>,
        work: &mut Work<'_>,
    ) {
        let mut tuple = captures
            .iter()
            .map(|&capture| self.seed(capture))
            .collect::<Vec<_>>();
        let mut taken: Option<Vec<Seed>> = None;
        let mut join = |outputs: Vec<Seed>| {
            taken = Some(match taken.take() {
                Some(other) => other.iter().zip(&outputs).map(|(l, r)| l.hull(r)).collect(),
                None => outputs,
            });
        };
        let mut decision = self.boolean(condition);
        let mut body = if_true;
        let mut rest = else_ifs.iter();
        let finished = loop {
            if decision != Some(false) {
                join(Walk::run(body.body(), &tuple, work).outputs);
            }
            if decision == Some(true) {
                break true;
            }
            let Some(arm) = rest.next() else {
                join(Walk::run(otherwise.body(), &tuple, work).outputs);
                break true;
            };
            let guard = Walk::run(arm.guard().body(), &tuple, work).outputs;
            let Some((decided, rebound)) = guard.split_first() else {
                break false;
            };
            rebind(&mut tuple, arm.rebinds(), rebound);
            decision = decided.boolean;
            body = arm.body();
        };
        let outputs = taken
            .filter(|_| finished && work.spent <= WORK_BUDGET)
            .unwrap_or_default();
        self.assign(destinations, &outputs);
    }

    /// A call's results: its owner's outputs walked with its arguments' facts.
    /// A call that carries assigned states or runtime tensors is not walked.
    fn call(&mut self, operation: &SolveOperation, work: &mut Work<'_>) {
        let SolveOperation::Call {
            owner,
            arguments,
            destinations,
            state_arguments,
            state_destinations,
            runtime_arguments,
            runtime_destinations,
            ..
        } = operation
        else {
            return;
        };
        let plain = state_arguments.is_empty()
            && state_destinations.is_empty()
            && runtime_arguments.is_empty()
            && runtime_destinations.is_empty();
        let arguments = arguments
            .iter()
            .map(|&argument| self.seed(argument))
            .collect::<Vec<_>>();
        let outputs = plain.then(|| work.call(*owner, &arguments)).flatten();
        self.assign(destinations, outputs.as_deref().unwrap_or_default());
    }

    /// Give `destinations` the facts of `outputs`, in order; unknown past them.
    fn assign(&mut self, destinations: &[SolveRegisterId], outputs: &[Seed]) {
        for (index, &destination) in destinations.iter().enumerate() {
            let seed = outputs.get(index).cloned().unwrap_or_default();
            self.registers[destination.index()] = seed.real;
            self.integers[destination.index()] = seed.integer;
            self.booleans[destination.index()] = seed.boolean;
        }
    }

    fn check_finite(&mut self, operand: SolveRegisterId, work: &mut Work<'_>) {
        if let Some(format) = self.format(operand) {
            self.set(operand, work, |walk, index| {
                walk.element(operand, index).checked_finite(format)
            });
        }
    }

    fn elementwise(
        &mut self,
        destination: SolveRegisterId,
        operator: SolveBinaryOperator,
        (lhs, rhs): (SolveRegisterId, SolveRegisterId),
        work: &mut Work<'_>,
    ) {
        let lhs_scalar = self.count(lhs) == 1;
        let rhs_scalar = self.count(rhs) == 1;
        self.binary(destination, operator, work, |walk, index| {
            let lhs = walk.element(lhs, if lhs_scalar { 0 } else { index });
            let rhs = walk.element(rhs, if rhs_scalar { 0 } else { index });
            (lhs, rhs)
        });
    }

    fn broadcast(
        &mut self,
        destination: SolveRegisterId,
        operator: SolveBinaryOperator,
        (aggregate, scalar): (SolveRegisterId, SolveRegisterId),
        scalar_on_lhs: bool,
        work: &mut Work<'_>,
    ) {
        self.binary(destination, operator, work, |walk, index| {
            let (element, scalar) = (walk.element(aggregate, index), walk.element(scalar, 0));
            if scalar_on_lhs {
                (scalar, element)
            } else {
                (element, scalar)
            }
        });
    }

    fn unary(
        &mut self,
        destination: SolveRegisterId,
        operator: SolveUnaryOperator,
        operand: SolveRegisterId,
        work: &mut Work<'_>,
    ) {
        let Some(format) = self.format(destination) else {
            return self.clear(destination);
        };
        let count = self.count(operand);
        self.set(destination, work, |walk, index| {
            let fact = walk.element(operand, if count == 1 { 0 } else { index });
            match operator {
                SolveUnaryOperator::Negate => fact.negate(),
                SolveUnaryOperator::Abs => fact.abs(),
                SolveUnaryOperator::Sqrt => fact.sqrt(format),
                _ => SolveRealFact::ANY,
            }
        });
    }

    fn binary(
        &mut self,
        destination: SolveRegisterId,
        operator: SolveBinaryOperator,
        work: &mut Work<'_>,
        operands: impl Fn(&Self, usize) -> (SolveRealFact, SolveRealFact),
    ) {
        let Some(format) = self.format(destination) else {
            return self.clear(destination);
        };
        self.set(destination, work, |walk, index| {
            let (lhs, rhs) = operands(walk, index);
            match operator {
                SolveBinaryOperator::Add => lhs.add(rhs, format),
                SolveBinaryOperator::Subtract => lhs.subtract(rhs, format),
                SolveBinaryOperator::Multiply => lhs.multiply(rhs, format),
                SolveBinaryOperator::Divide => lhs.divide(rhs, format),
                _ => SolveRealFact::ANY,
            }
        });
    }

    /// Each element adds its terms first to last, the order the scalar
    /// printers issue. Finiteness depends on that order (`1e308 - 1e308 +
    /// 1e308` is finite, `(1e308 + 1e308) - 1e308` is not), so a target that
    /// prints the product natively, in an order of its own, must not rely on
    /// these facts for it. An exactly-zero element does not depend on order.
    fn matrix_multiply(
        &mut self,
        destination: SolveRegisterId,
        lhs: SolveRegisterId,
        rhs: SolveRegisterId,
        work: &mut Work<'_>,
    ) {
        let (a, b) = (self.dimensions(lhs), self.dimensions(rhs));
        let rows = if a.len() == 1 {
            1
        } else {
            a.first().copied().unwrap_or(0)
        } as usize;
        let inner = if a.len() == 1 {
            a[0]
        } else {
            a.get(1).copied().unwrap_or(0)
        } as usize;
        let columns = if b.len() == 1 {
            1
        } else {
            b.get(1).copied().unwrap_or(0)
        } as usize;
        let Some(format) = self.format(destination) else {
            return self.clear(destination);
        };
        if inner == 0 || !work.spend((rows * inner * columns) as u64) {
            return self.clear(destination);
        }
        self.set(destination, work, |walk, index| {
            let (row, column) = (index / columns.max(1), index % columns.max(1));
            let term = |k: usize| {
                walk.element(lhs, row * inner + k)
                    .multiply(walk.element(rhs, k * columns + column), format)
            };
            (1..inner).fold(term(0), |sum, k| sum.add(term(k), format))
        });
    }

    /// The row-major offset of one-based dynamic `indices` into `aggregate`,
    /// when every index is a known point inside its axis.
    fn modelica_offset(
        &self,
        aggregate: SolveRegisterId,
        indices: &[SolveRegisterId],
    ) -> Option<usize> {
        let coordinates = indices
            .iter()
            .map(|&index| self.point(index).map(|point| point - 1))
            .collect::<Option<Vec<_>>>()?;
        row_major_offset(self.dimensions(aggregate), coordinates)
    }

    fn map(
        &mut self,
        domain: &StructuredIndexDomain,
        captures: &[SolveRegisterId],
        destination: SolveRegisterId,
        body: &SolveProgramRegion,
        work: &mut Work<'_>,
    ) {
        let captured = captures
            .iter()
            .map(|&capture| self.seed(capture))
            .collect::<Vec<_>>();
        let Some(tuples) = passes(domain, body, None, work) else {
            return self.clear(destination);
        };
        let count = body
            .outputs()
            .first()
            .map_or(0, |t| t.scalar_count() as usize);
        let mut elements = Vec::with_capacity(tuples.len() * count);
        for tuple in tuples {
            let walk = Walk::run(body.body(), &with_points(&captured, tuple), work);
            let [output] = walk.outputs.as_slice() else {
                return self.clear(destination);
            };
            elements.extend((0..count).map(|index| element_of(output.real.as_ref(), index)));
        }
        self.set(destination, work, |_, index| {
            elements.get(index).copied().unwrap_or(SolveRealFact::ANY)
        });
    }

    /// A fold's results. With a continuation, the walk evaluates the
    /// predicate before each pass: a known true runs the pass, a known false
    /// ends the loop, and an unknown value makes the current tuple a possible
    /// result, so the results are the hull of every possible exit.
    fn fold(&mut self, operation: &SolveOperation, work: &mut Work<'_>) {
        let SolveOperation::Fold {
            domain,
            initial,
            captures,
            destinations,
            transition,
            continuation,
            ..
        } = operation
        else {
            return;
        };
        let continuation = continuation.as_deref();
        let captured = captures
            .iter()
            .map(|&capture| self.seed(capture))
            .collect::<Vec<_>>();
        let mut carried = initial
            .iter()
            .map(|&value| self.seed(value))
            .collect::<Vec<_>>();
        let tuples = passes(domain, transition, continuation, work);
        let mut finished = tuples.is_some();
        let mut exits: Option<Vec<Seed>> = None;
        for tuple in tuples.into_iter().flatten() {
            let mut seeds = carried.clone();
            seeds.extend(captured.iter().cloned());
            let seeds = with_points(&seeds, tuple);
            let proceeds = continuation.map(|predicate| {
                let walk = Walk::run(predicate.body(), &seeds, work);
                walk.outputs.first().and_then(|output| output.boolean)
            });
            match proceeds {
                Some(Some(false)) => break,
                Some(None) => exits = Some(hull_tuples(exits.as_deref(), &carried)),
                None | Some(Some(true)) => {}
            }
            let walk = Walk::run(transition.body(), &seeds, work);
            finished &= walk.outputs.len() == carried.len();
            carried = walk.outputs;
        }
        let carried = hull_tuples(exits.as_deref(), &carried);
        for (index, &destination) in destinations.iter().enumerate() {
            let seed = carried.get(index).filter(|_| finished);
            if let Some(slot) = self.registers.get_mut(destination.index()) {
                *slot = seed.and_then(|seed| seed.real.clone());
            }
            if let Some(slot) = self.integers.get_mut(destination.index()) {
                *slot = seed.and_then(|seed| seed.integer);
            }
            if let Some(slot) = self.booleans.get_mut(destination.index()) {
                *slot = seed.and_then(|seed| seed.boolean);
            }
        }
    }
}

/// The hull of two tuples of seeds, element by element; `tuple` alone when
/// there is no `other`.
fn hull_tuples(other: Option<&[Seed]>, tuple: &[Seed]) -> Vec<Seed> {
    match other {
        Some(other) if other.len() == tuple.len() => {
            other.iter().zip(tuple).map(|(l, r)| l.hull(r)).collect()
        }
        Some(_) => Vec::new(),
        None => tuple.to_vec(),
    }
}

/// The operator with its operands swapped: `a < b` is `b > a`.
const fn mirrored(operator: SolveCompareOperator) -> SolveCompareOperator {
    use SolveCompareOperator as C;
    match operator {
        C::Less => C::Greater,
        C::LessEqual => C::GreaterEqual,
        C::Greater => C::Less,
        C::GreaterEqual => C::LessEqual,
        C::Equal => C::Equal,
        C::NotEqual => C::NotEqual,
    }
}

/// Replace the capture seeds at `positions` with `values`, in order.
fn rebind(tuple: &mut [Seed], positions: &[usize], values: &[Seed]) {
    for (&position, value) in positions.iter().zip(values) {
        if let Some(entry) = tuple.get_mut(position) {
            *entry = value.clone();
        }
    }
}

/// `seeds` followed by one point seed per binder of `tuple`.
fn with_points(seeds: &[Seed], tuple: Vec<i64>) -> Vec<Seed> {
    seeds
        .iter()
        .cloned()
        .chain(tuple.into_iter().map(Seed::point))
        .collect()
}

/// The binder tuples of a constant domain, when walking every pass of
/// `region` fits the remaining budget.
fn passes(
    domain: &StructuredIndexDomain,
    region: &SolveProgramRegion,
    continuation: Option<&SolveProgramRegion>,
    work: &mut Work<'_>,
) -> Option<Vec<Vec<i64>>> {
    if region.broadcast_input().is_some() {
        return None;
    }
    // Count before listing: a domain past the budget is never enumerated.
    let count = domain.scalar_count().ok()? as u64;
    let per_pass = region.body().operations().len()
        + continuation.map_or(0, |predicate| predicate.body().operations().len());
    let steps = count.saturating_mul(per_pass as u64);
    work.spend(steps)
        .then(|| domain.index_tuples().ok())
        .flatten()
}

/// Real facts, Integer intervals and Boolean values of each slot on entry:
/// Input slots hold `seeds` in order.
type SlotSeeds = (
    Vec<SolveValueFacts>,
    Vec<Option<SolveIntegerInterval>>,
    Vec<Option<bool>>,
);

fn seed_slots(slots: &[SolveSlot], seeds: &[Seed]) -> SlotSeeds {
    let mut seeds = seeds.iter();
    let mut entry: SlotSeeds = (Vec::new(), Vec::new(), Vec::new());
    for slot in slots {
        let seed = (slot.storage() == SolveStorageClass::Input)
            .then(|| seeds.next())
            .flatten()
            .cloned()
            .unwrap_or_default();
        let point = seed.point.and_then(|point| {
            scalar_integer_domain(slot.value_type())
                .and_then(|domain| SolveIntegerInterval::point(domain, point))
        });
        entry.0.push(seed.real);
        entry.1.push(point.or(seed.integer));
        entry.2.push(seed.boolean);
    }
    entry
}
