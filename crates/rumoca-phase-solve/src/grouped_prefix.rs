//! Certify host calls that consume only complete groups of four products.
use rayon::prelude::*;
use rumoca_eval_solve::{StraightLineRealResult, project_straight_line_real_result};
use rumoca_ir_solve::{
    BinaryOp, LinearOp, Reg, SolveIntegerIntervals, SolveOperation, SolvePureCallOwner,
    SolvePureCallTable, SolveRealFormat, SolveRegisterId, SolveScalarType, SolveValueKind,
    TypedProgram,
};
use std::collections::{BTreeMap, BTreeSet};
use std::marker::PhantomData;

mod context;

const LANES: u32 = 4;
const MAX_GROUPS: u32 = 8;

/// The exact entered calls for which the original result is a four-lane
/// grouped product and every predicate publishes true.
pub struct GroupedPrefixCalls<'table> {
    sites: BTreeMap<usize, BTreeSet<usize>>,
    contexts: context::Contexts,
    source: PhantomData<&'table SolvePureCallTable>,
}

/// A specialization bound to the exact argument and destination registers.
pub struct GroupedPrefixCall<'body> {
    arguments: &'body [SolveRegisterId],
    destinations: &'body [SolveRegisterId],
}

impl GroupedPrefixCall<'_> {
    pub fn arguments(&self) -> &[SolveRegisterId] {
        self.arguments
    }

    pub fn destinations(&self) -> &[SolveRegisterId] {
        self.destinations
    }

    pub const fn lanes(&self) -> u32 {
        LANES
    }
}

impl GroupedPrefixCalls<'_> {
    /// A call's body must be the original region from the checked table.
    pub fn get<'body>(
        &self,
        body: &'body TypedProgram,
        operation: usize,
    ) -> Option<GroupedPrefixCall<'body>> {
        if !self
            .sites
            .get(&std::ptr::from_ref(body).addr())
            .is_some_and(|ordinals| ordinals.contains(&operation))
        {
            return None;
        }
        Self::call(body, operation)
    }

    /// The specialization of the exact callee justified at this invocation.
    pub fn entered_context(&self, body: &TypedProgram, operation: usize) -> Option<(usize, u32)> {
        self.contexts.entered(body, operation)
    }

    /// A grouped prefix certified by the caller for its callee's root body.
    pub fn in_context<'body>(
        &self,
        context: usize,
        body: &'body TypedProgram,
        operation: usize,
    ) -> Option<GroupedPrefixCall<'body>> {
        self.contexts
            .contains(context, body, operation)
            .then_some(())?;
        Self::call(body, operation)
    }

    fn call(body: &TypedProgram, operation: usize) -> Option<GroupedPrefixCall<'_>> {
        let SolveOperation::Call {
            arguments,
            destinations,
            ..
        } = body.operations().get(operation)?.operation()
        else {
            return None;
        };
        Some(GroupedPrefixCall {
            arguments,
            destinations,
        })
    }
}

/// Discover exact arithmetic owners, then bind their proof to the call sites
/// whose entered intervals fall within the validated prefix domain.
pub fn prepare_grouped_prefix_calls(table: &SolvePureCallTable) -> GroupedPrefixCalls<'_> {
    let mut plan = GroupedPrefixCalls {
        sites: BTreeMap::new(),
        contexts: context::Contexts::default(),
        source: PhantomData,
    };
    if table.arithmetic().real_format() != SolveRealFormat::Binary64 {
        return plan;
    }
    let limits: BTreeMap<_, _> = table
        .owners()
        .par_iter()
        .filter_map(|owner| validate_owner(table, owner).map(|limit| (owner.id().index(), limit)))
        .collect();
    if limits.is_empty() {
        return plan;
    }
    let mut discovery = context::Discovery::new(table, &limits);
    for owner in table.owners() {
        table.with_primal_intervals(owner.id(), |intervals| {
            collect_calls(intervals, &limits, &mut plan.sites, &mut discovery);
        });
    }
    plan.contexts = discovery.finish();
    plan
}

fn collect_calls(
    intervals: SolveIntegerIntervals<'_>,
    limits: &BTreeMap<u32, i64>,
    sites: &mut BTreeMap<usize, BTreeSet<usize>>,
    discovery: &mut context::Discovery<'_>,
) {
    for (ordinal, operation) in intervals.program().operations().iter().enumerate() {
        if let Some((count, limit)) = prefix_count(operation.operation(), limits)
            && intervals
                .register(count)
                .is_some_and(|interval| interval.within(0, limit))
        {
            sites
                .entry(std::ptr::from_ref(intervals.program()).addr())
                .or_default()
                .insert(ordinal);
        }
        discovery.entered_call(intervals, ordinal, operation.operation());
        for region in intervals.regions(ordinal).into_iter().flatten() {
            collect_calls(region, limits, sites, discovery);
        }
    }
}

fn prefix_count(
    operation: &SolveOperation,
    limits: &BTreeMap<u32, i64>,
) -> Option<(SolveRegisterId, i64)> {
    let SolveOperation::Call {
        owner,
        arguments,
        state_arguments,
        state_destinations,
        runtime_arguments,
        runtime_destinations,
        ..
    } = operation
    else {
        return None;
    };
    let [_, _, count, _] = arguments.as_ref() else {
        return None;
    };
    (state_arguments.is_empty()
        && state_destinations.is_empty()
        && runtime_arguments.is_empty()
        && runtime_destinations.is_empty())
    .then_some(())?;
    Some((*count, *limits.get(&owner.index())?))
}

fn validate_owner(table: &SolvePureCallTable, owner: &SolvePureCallOwner) -> Option<i64> {
    let [left, right, count, starts_at_zero] = owner.inputs() else {
        return None;
    };
    let [extent] = *left.dimensions() else {
        return None;
    };
    let limit = extent / LANES;
    if left != right
        || left.element_type() != SolveScalarType::real(table.arithmetic())
        || !count.dimensions().is_empty()
        || !matches!(count.element_type(), SolveScalarType::Integer(_))
        || !starts_at_zero.dimensions().is_empty()
        || starts_at_zero.element_type() != SolveScalarType::Boolean
        || !(1..=MAX_GROUPS).contains(&limit)
    {
        return None;
    }
    for groups in 0..=limit {
        for starts_at_zero in [false, true] {
            let projection = project_straight_line_real_result(
                table,
                owner.id(),
                &[
                    None,
                    None,
                    Some(SolveValueKind::Integer(i64::from(groups))),
                    Some(SolveValueKind::Boolean(starts_at_zero)),
                ],
            )?;
            check_arithmetic(&projection, extent, groups, starts_at_zero)?;
        }
    }
    Some(i64::from(limit))
}

struct Arithmetic {
    definitions: BTreeMap<Reg, Cell>,
    extent: u32,
    starts_at_zero: bool,
}

#[derive(Clone, Copy)]
enum Cell {
    PositiveZero,
    Add(Reg, Reg),
    Multiply(Reg, Reg),
}

fn check_arithmetic(
    projection: &StraightLineRealResult,
    extent: u32,
    groups: u32,
    starts_at_zero: bool,
) -> Option<()> {
    let mut graph = Arithmetic {
        definitions: BTreeMap::new(),
        extent,
        starts_at_zero,
    };
    for operation in &projection.operations {
        match *operation {
            LinearOp::Const { dst, value } if value.to_bits() == 0 => {
                graph.definitions.insert(dst, Cell::PositiveZero);
            }
            LinearOp::Binary {
                dst,
                op: BinaryOp::Add,
                lhs,
                rhs,
            } => {
                graph.definitions.insert(dst, Cell::Add(lhs, rhs));
            }
            LinearOp::Binary {
                dst,
                op: BinaryOp::Mul,
                lhs,
                rhs,
            } => {
                graph.definitions.insert(dst, Cell::Multiply(lhs, rhs));
            }
            // Other constants can be present in dead computations. They
            // cannot match any node of the required result.
            LinearOp::Const { .. } => {}
            _ => return None,
        }
    }
    if groups == 0 {
        return graph.zero(projection.result);
    }
    let (even, odd) = graph.add(projection.result)?;
    let (lane_zero, lane_two) = graph.add(even)?;
    let (lane_one, lane_three) = graph.add(odd)?;
    for (lane, result) in [lane_zero, lane_one, lane_two, lane_three]
        .into_iter()
        .enumerate()
    {
        graph.lane(result, u32::try_from(lane).ok()?, groups)?;
    }
    Some(())
}

impl Arithmetic {
    fn add(&self, register: Reg) -> Option<(Reg, Reg)> {
        match self.definitions.get(&register)? {
            Cell::Add(left, right) => Some((*left, *right)),
            _ => None,
        }
    }

    fn zero(&self, register: Reg) -> Option<()> {
        matches!(self.definitions.get(&register), Some(Cell::PositiveZero)).then_some(())
    }

    fn lane(&self, register: Reg, lane: u32, groups: u32) -> Option<()> {
        let Some(previous) = groups.checked_sub(1) else {
            return self.zero(register);
        };
        let product = if previous == 0 && !self.starts_at_zero {
            register
        } else {
            let (sum, product) = self.add(register)?;
            self.lane(sum, lane, previous)?;
            product
        };
        let left = LANES * previous + lane;
        let right = self.extent + left;
        match self.definitions.get(&product)? {
            Cell::Multiply(a, b) if (*a, *b) == (left, right) => Some(()),
            _ => None,
        }
    }
}
