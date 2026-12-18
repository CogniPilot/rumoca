//! Prove when a complete tensor result is an existing caller value.

use std::cell::RefCell;
use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;

use rumoca_ir_solve::{
    SolveBinaryOperator as Binary, SolveBooleanInput, SolveOperation as Op,
    SolvePureCallOutputKind, SolvePureCallTable, SolveRegisterHome as Home, SolveRegisterId as Reg,
    SolveRegisterPlacement, SolveScalarType, SolveSlotAccess, SolveStorageClass as Storage,
    SolveUnaryOperator, SolveValueKind, TypedProgram,
};

type CallKey = (usize, Vec<Option<bool>>);
type BoundKey = (usize, Vec<SolveBooleanInput>);
type BoundProof = (Arc<TypedProgram>, Arc<IdentityResults>);

/// The exact table used to prove nested calls. Each Boolean context shares
/// its completed summary across consumers of the same original owner.
pub struct PreparedIdentityResults<'a>(RefCell<Analyzer<'a>>);

impl<'a> PreparedIdentityResults<'a> {
    pub fn new(table: &'a SolvePureCallTable) -> Self {
        Self(RefCell::new(Analyzer {
            table,
            completed: BTreeMap::new(),
            bound: BTreeMap::new(),
            active: BTreeSet::new(),
        }))
    }

    pub fn for_owner(&self, owner: usize) -> Arc<IdentityResults> {
        self.0
            .borrow_mut()
            .call(owner, Vec::new(), 0)
            .unwrap_or_default()
    }

    /// Bind the inputs once, then prove using the resulting frame layout.
    pub fn bind_owner(
        &self,
        owner: usize,
        booleans: &[SolveBooleanInput],
    ) -> Option<(Arc<TypedProgram>, Arc<IdentityResults>)> {
        let mut analyzer = self.0.borrow_mut();
        let key = (owner, booleans.to_vec());
        if let Some(prepared) = analyzer.bound.get(&key) {
            return Some(prepared.clone());
        }
        let original = analyzer.table.owners().get(owner)?.body();
        let body = Arc::new(original.bind_boolean_inputs(booleans)?);
        let identities = Arc::new(analyzer.body(&body, &[], 0));
        let prepared = (body, identities);
        analyzer.bound.insert(key, prepared.clone());
        Some(prepared)
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
enum Value {
    #[default]
    Unknown,
    Boolean(bool),
    Input(usize),
}

impl Value {
    fn boolean(self) -> Option<bool> {
        match self {
            Self::Boolean(value) => Some(value),
            _ => None,
        }
    }

    fn from_boolean(value: Option<bool>) -> Self {
        value.map_or(Self::Unknown, Self::Boolean)
    }

    fn for_result(self, kind: SolvePureCallOutputKind) -> Self {
        match kind {
            SolvePureCallOutputKind::Result => self,
            _ => Self::Unknown,
        }
    }
}

#[derive(Default)]
pub struct IdentityResults {
    outputs: Vec<Value>,
    borrows: BTreeMap<usize, Vec<IdentityResult>>,
    branches: BTreeMap<usize, [Option<Arc<Self>>; 2]>,
}

impl IdentityResults {
    pub fn borrows(&self) -> &BTreeMap<usize, Vec<IdentityResult>> {
        &self.borrows
    }

    /// True and false arms of the original binary conditional, in that order.
    pub fn branches(&self) -> &BTreeMap<usize, [Option<Arc<Self>>; 2]> {
        &self.branches
    }
}

pub struct IdentityResult {
    pub output: usize,
    pub destination: usize,
    pub source: usize,
}

struct Analyzer<'a> {
    table: &'a SolvePureCallTable,
    completed: BTreeMap<CallKey, Arc<IdentityResults>>,
    bound: BTreeMap<BoundKey, BoundProof>,
    active: BTreeSet<usize>,
}

impl Analyzer<'_> {
    fn call(
        &mut self,
        owner: usize,
        mut booleans: Vec<Option<bool>>,
        depth: usize,
    ) -> Option<Arc<IdentityResults>> {
        while booleans.last() == Some(&None) {
            booleans.pop();
        }
        let key = (owner, booleans);
        let body = self.table.owners().get(owner)?.body();
        if let Some(plan) = self.completed.get(&key) {
            return Some(Arc::clone(plan));
        }
        if depth >= 48 || self.completed.len() >= 4096 || !self.active.insert(owner) {
            return None;
        }
        let results = Arc::new(self.body(body, &key.1, depth));
        self.active.remove(&owner);
        self.completed.insert(key, Arc::clone(&results));
        Some(results)
    }

    fn body(
        &mut self,
        body: &TypedProgram,
        booleans: &[Option<bool>],
        depth: usize,
    ) -> IdentityResults {
        let mut frame = Frame::new(body, booleans);
        let mut results = IdentityResults::default();
        if depth < 48 {
            for (ordinal, issued) in body.operations().iter().enumerate() {
                self.operation(&mut frame, &mut results, ordinal, issued.operation(), depth);
            }
        }
        results.outputs = frame
            .slots
            .into_iter()
            .zip(body.slots())
            .filter(|(_, slot)| slot.storage() == Storage::Output)
            .map(|(slot, _)| slot.value.unwrap_or_default())
            .collect();
        results
    }

    fn operation(
        &mut self,
        frame: &mut Frame<'_>,
        results: &mut IdentityResults,
        ordinal: usize,
        op: &Op,
        depth: usize,
    ) {
        match op {
            Op::Call {
                owner,
                arguments,
                destinations,
                ..
            } => {
                let owner = owner.index() as usize;
                let booleans = frame.booleans(arguments);
                let Some(callee) = self.call(owner, booleans, depth + 1) else {
                    return;
                };
                let outputs = self.table.owners()[owner].outputs();
                let values = callee
                    .outputs
                    .iter()
                    .zip(outputs)
                    .map(|(value, output)| value.for_result(output.kind()));
                frame.results(results, ordinal, arguments, destinations, values);
            }
            Op::Conditional {
                condition,
                captures,
                destinations,
                if_true,
                else_ifs,
                otherwise,
            } if else_ifs.is_empty() => {
                let inputs = frame.booleans(captures);
                let choice = frame.value(*condition).boolean();
                let arms = [if_true.body(), otherwise.body()];
                let plans = std::array::from_fn(|arm| {
                    choice
                        .is_none_or(|yes| (arm == 0) == yes)
                        .then(|| Arc::new(self.body(arms[arm], &inputs, depth + 1)))
                });
                let values = (0..destinations.len()).map(|i| merge_arms(&plans, i));
                frame.results(results, ordinal, captures, destinations, values);
                if plans.iter().flatten().any(|plan| plan.has_borrows()) {
                    results.branches.insert(ordinal, plans);
                }
            }
            _ => frame.scalar(op),
        }
    }
}

impl IdentityResults {
    fn has_borrows(&self) -> bool {
        !self.borrows.is_empty() || !self.branches.is_empty()
    }
}

fn merge_arms(plans: &[Option<Arc<IdentityResults>>; 2], output: usize) -> Value {
    let mut values = plans
        .iter()
        .flatten()
        .map(|plan| plan.outputs.get(output).copied().unwrap_or_default());
    let first = values.next().unwrap_or_default();
    if values.all(|other| other == first) {
        first
    } else {
        Value::Unknown
    }
}

#[derive(Clone, Copy, Default)]
struct Slot {
    value: Option<Value>,
    stored: bool,
}

struct Frame<'a> {
    body: &'a TypedProgram,
    slots: Vec<Slot>,
    registers: Vec<Value>,
    borrowed: BTreeSet<usize>,
}

impl<'a> Frame<'a> {
    fn new(body: &'a TypedProgram, booleans: &[Option<bool>]) -> Self {
        let mut slots = vec![Slot::default(); body.slots().len()];
        for (input, slot) in body
            .slots()
            .iter()
            .filter(|slot| slot.storage() == Storage::Input)
            .enumerate()
        {
            if slot.access() != SolveSlotAccess::ReadOnly {
                continue;
            }
            let ty = slot.value_type();
            let value =
                if ty.element_type() == SolveScalarType::Boolean && ty.dimensions().is_empty() {
                    Value::from_boolean(booleans.get(input).copied().flatten())
                } else if ty.scalar_count() > 2
                    && matches!(ty.element_type(), SolveScalarType::Real { .. })
                {
                    Value::Input(input)
                } else {
                    Value::Unknown
                };
            slots[slot.id().index()].value = Some(value);
        }
        Self {
            body,
            slots,
            registers: vec![Value::Unknown; body.register_types().len()],
            borrowed: BTreeSet::new(),
        }
    }

    fn value(&self, register: Reg) -> Value {
        self.registers[register.index()]
    }

    fn set(&mut self, register: Reg, value: Value) {
        self.registers[register.index()] = value;
    }

    fn booleans(&self, inputs: &[Reg]) -> Vec<Option<bool>> {
        inputs
            .iter()
            .map(|&reg| self.value(reg).boolean())
            .collect()
    }

    fn scalar(&mut self, op: &Op) {
        match *op {
            Op::Load { destination, slot } => {
                self.set(
                    destination,
                    self.slots[slot.index()].value.unwrap_or_default(),
                );
            }
            Op::Store { slot, source } => {
                let value = self.value(source);
                let state = &mut self.slots[slot.index()];
                state.value = (!state.stored).then_some(value);
                state.stored = true;
            }
            Op::Constant {
                destination,
                ref value,
            } => {
                if let SolveValueKind::Boolean(value) = value.kind() {
                    self.set(destination, Value::Boolean(value));
                }
            }
            Op::Unary {
                destination,
                operator: SolveUnaryOperator::Not,
                operand,
            } => {
                self.set(
                    destination,
                    Value::from_boolean(self.value(operand).boolean().map(|v| !v)),
                );
            }
            Op::Binary {
                destination,
                operator,
                lhs,
                rhs,
            } => {
                self.set(
                    destination,
                    Value::from_boolean(boolean_binary(
                        operator,
                        self.value(lhs).boolean(),
                        self.value(rhs).boolean(),
                    )),
                );
            }
            Op::Select {
                destination,
                condition,
                if_true,
                if_false,
            } => {
                let yes = self.value(if_true);
                let no = self.value(if_false);
                let value = match self.value(condition).boolean() {
                    Some(true) => yes,
                    Some(false) => no,
                    None if yes == no => yes,
                    _ => Value::Unknown,
                };
                self.set(destination, value);
            }
            _ => {}
        }
    }

    fn results(
        &mut self,
        plan: &mut IdentityResults,
        operation: usize,
        arguments: &[Reg],
        destinations: &[Reg],
        values: impl Iterator<Item = Value>,
    ) {
        for (output, (&destination, value)) in destinations.iter().zip(values).enumerate() {
            let Value::Input(input) = value else {
                self.set(destination, value);
                continue;
            };
            let Some(&source) = arguments.get(input) else {
                continue;
            };
            self.set(destination, self.value(source));
            let (destination, source) = (destination.index(), source.index());
            if self.borrowed.contains(&source) || !borrowable(self.body, destination, source) {
                continue;
            }
            self.borrowed.insert(destination);
            plan.borrows
                .entry(operation)
                .or_default()
                .push(IdentityResult {
                    output,
                    destination,
                    source,
                });
        }
    }
}

fn boolean_binary(operator: Binary, left: Option<bool>, right: Option<bool>) -> Option<bool> {
    match (operator, left, right) {
        (Binary::And, Some(false), _) | (Binary::And, _, Some(false)) => Some(false),
        (Binary::And, Some(true), value) | (Binary::And, value, Some(true)) => value,
        (Binary::Or, Some(true), _) | (Binary::Or, _, Some(true)) => Some(true),
        (Binary::Or, Some(false), value) | (Binary::Or, value, Some(false)) => value,
        _ => None,
    }
}

fn borrowable(body: &TypedProgram, destination: usize, source: usize) -> bool {
    let storage = body.storage_plan();
    let homes = storage.aliases().registers();
    let reads = storage.fusion().last_reads();
    let same_type = body.register_types()[destination] == body.register_types()[source];
    if !same_type || reads[destination].is_none() || reads[source] <= reads[destination] {
        return false;
    }
    if ![source, destination].into_iter().all(|r| {
        matches!(storage.registers()[r], SolveRegisterPlacement::Frame { .. })
            && private_home(homes, r)
    }) {
        return false;
    }
    match (homes[destination], homes[source]) {
        (Home::Own, _) => true,
        (Home::OutputSlot { slot: earlier }, Home::OutputSlot { slot: later }) => {
            earlier < later && staged_return(body, earlier) && staged_return(body, later)
        }
        _ => false,
    }
}

fn private_home(homes: &[Home], register: usize) -> bool {
    let home = homes[register];
    matches!(home, Home::Own | Home::OutputSlot { .. })
        && homes.iter().enumerate().all(|(i, other)| {
            i == register
                || *other != (Home::Register { register }) && (home == Home::Own || *other != home)
        })
}

fn staged_return(body: &TypedProgram, slot: usize) -> bool {
    let ordinal = body
        .slots()
        .iter()
        .filter(|input| input.storage() == Storage::Output)
        .position(|output| output.id().index() == slot);
    ordinal
        .and_then(|output| body.print_plan().staged_tensor_output_store(output))
        .is_some()
}
