//! How the array registers of one owner are assigned to shared frame arrays.
//!
//! Every operation of the owner is numbered depth-first. A register's
//! interval spans its definition to its last reference, and every register an
//! operation with nested programs references (captures, carried values,
//! destinations) counts as referenced for that operation's whole span, so a
//! value a region or loop reads stays live throughout it. Intervals are
//! inclusive and only strictly disjoint ones share, so no operation ever
//! reads and writes one storage. Registers already served elsewhere (read in
//! place, forwarded, updated in place, unread constants) get no storage, and
//! scalars are C locals.
//!
//! An operation references exactly the registers its closed visitors name,
//! read or written ([`SolveOperation::visit_input_registers`],
//! [`SolveOperation::visit_output_registers`]); a nested program numbers its
//! own registers.

use super::super::super::{SolveOperation, TypedProgram, conditional_regions};
use super::super::storage::{Homed, ReadState, StorageLayout};
use super::{SolveFramePool, SolvePooledProgram, SolveRegionField, SolveRegionStep};

/// The pools of an owner, and the pool of each register of each of its
/// programs.
pub(super) struct Allocation {
    pub pools: Box<[SolveFramePool]>,
    pub programs: Box<[SolvePooledProgram]>,
}

/// Assign the array registers of `owner` and of every program nested in it
/// to pools.
pub(super) fn allocate(
    owner: &TypedProgram,
    mut compact: Option<&mut super::compact::Compact>,
) -> Result<Allocation, String> {
    let mut walk = Walk::default();
    walk.collect(owner, Vec::new(), &Homed::default(), compact.as_deref())?;
    let Walk {
        mut demands,
        mut programs,
        ..
    } = walk;
    demands.sort_by_key(|demand| (demand.first, demand.last));
    let mut pools: Vec<(SolveFramePool, usize)> = Vec::new();
    for demand in demands {
        if programs[demand.program].path.is_empty()
            && compact.as_ref().is_some_and(|plan| {
                plan.uniform[demand.register].is_some() || plan.result[demand.register].is_some()
            })
        {
            continue;
        }
        let pool = pools
            .iter()
            .position(|(key, end)| {
                // The printer indexes with the logical extent. An expired
                // same-element array may lend its prefix, never its tail.
                *end < demand.first
                    && key.scalar == demand.key.scalar
                    && (key.scalar_count == demand.key.scalar_count
                        || (compact.is_some() && key.scalar_count > demand.key.scalar_count))
            })
            .unwrap_or_else(|| {
                pools.push((demand.key.clone(), 0));
                pools.len() - 1
            });
        if let Some(plan) = compact.as_mut() {
            plan.intervals.push(super::compact::Interval {
                program: demand.program,
                register: demand.register,
                first: demand.first,
                last: demand.last,
                pool,
                elements: demand.key.scalar_count,
                scalar: demand.key.scalar,
            });
        }
        pools[pool].1 = demand.last;
        if let Some(entry) = programs
            .get_mut(demand.program)
            .and_then(|program| program.pool_of.get_mut(demand.register))
        {
            *entry = Some(pool);
        }
    }
    // The previous carry and its successor are one continuous demand.
    if let Some(plan) = compact {
        plan.root_program = programs.len().checked_sub(1).ok_or("missing frame owner")?;
        let owner = &mut programs[plan.root_program];
        for (dest, seed) in plan.handoff.iter().enumerate() {
            if let Some(seed) = seed {
                let pool = owner.pool_of[*seed].ok_or("fold handoff needs a private seed")?;
                owner.pool_of[dest] = Some(pool);
            }
        }
    }
    Ok(Allocation {
        pools: pools.into_iter().map(|(pool, _)| pool).collect(),
        programs: programs.into_boxed_slice(),
    })
}

/// One array register's storage demand within an owner: its program (an
/// index into the walk's programs), its id, its live interval in the owner's
/// depth-first operation order, and the pool it needs: two registers share
/// only with the same scalar type and sufficient capacity. The ordinary
/// layout additionally requires identical element counts.
struct Demand {
    program: usize,
    register: usize,
    first: usize,
    last: usize,
    key: SolveFramePool,
}

#[derive(Default)]
struct Walk {
    clock: usize,
    demands: Vec<Demand>,
    programs: Vec<SolvePooledProgram>,
}

impl Walk {
    /// Number the operations of `program` and of every program nested in it,
    /// and record the demands of its registers after those of the nested
    /// programs. `homed` registers keep an enclosing fold's carry in its own
    /// storage (the fold's issued `fold_homes`) and need none of their own.
    fn collect(
        &mut self,
        program: &TypedProgram,
        path: Vec<SolveRegionStep>,
        homed: &Homed,
        compact: Option<&super::compact::Compact>,
    ) -> Result<(), String> {
        let layout = program.print_layout()?;
        let storage = &layout.storage_layout;
        let register_types = program.register_types();
        let mut pooled = pooled_registers(program, &layout.alias_of, storage);
        for &register in homed.registers() {
            if let Some(entry) = pooled.get_mut(register) {
                *entry = false;
            }
        }
        let mut root = storage_roots(storage.same_as(), register_types.len());
        if let Some(plan) = compact {
            for (dest, seed) in plan.handoff.iter().enumerate() {
                root[dest] = seed.unwrap_or(root[dest]);
            }
        }
        let mut interval: Vec<Option<(usize, usize)>> = vec![None; register_types.len()];
        for (index, issued) in program.operations().iter().enumerate() {
            let start = self.clock;
            self.clock += 1;
            let operation = issued.operation();
            for (region, child) in nested_programs(operation)? {
                let homed = nested_homes(region, index, storage, homed);
                let mut path = path.clone();
                path.push(SolveRegionStep {
                    operation: index,
                    region,
                });
                self.collect(child, path, &homed, None)?;
            }
            let end = self.clock.max(start + 1) - 1;
            let mut referenced = Vec::new();
            operation.visit_input_registers(|register| referenced.push(register.index()));
            operation.visit_output_registers(|register| referenced.push(register.index()));
            for register in referenced.into_iter().filter(|id| *id < root.len()) {
                let slot = &mut interval[resolve(&root, register)];
                *slot = Some(match *slot {
                    None => (start, end),
                    Some((first, last)) => (first.min(start), last.max(end)),
                });
            }
        }
        let program_index = self.programs.len();
        self.programs.push(SolvePooledProgram {
            path: path.into_boxed_slice(),
            pool_of: vec![None; register_types.len()].into_boxed_slice(),
            pass: super::pass_through::analyze(program, homed)?,
        });
        for (register, span) in interval.iter().enumerate() {
            if let (true, Some((first, last))) = (pooled[register], span) {
                let value_type = &register_types[register];
                self.demands.push(Demand {
                    program: program_index,
                    register,
                    first: *first,
                    last: *last,
                    key: SolveFramePool {
                        scalar: value_type.element_type(),
                        scalar_count: value_type.scalar_count(),
                    },
                });
            }
        }
        Ok(())
    }
}

/// Per register of `program`: whether it needs frame storage of its own. An
/// array does, unless it is served elsewhere (read in place, forwarded,
/// updated in place) or is a constant nothing reads.
fn pooled_registers(
    program: &TypedProgram,
    alias_of: &[Option<usize>],
    storage: &super::super::storage::StorageLayout,
) -> Vec<bool> {
    let served =
        |table: &[Option<usize>], register: usize| table.get(register).is_some_and(Option::is_some);
    program
        .register_types()
        .iter()
        .enumerate()
        .map(|(register, value_type)| {
            value_type.scalar_count() > 1
                && ![alias_of, storage.forward_to(), storage.same_as()]
                    .iter()
                    .any(|table| served(table, register))
                && storage.unread().get(register) != Some(&ReadState::Dead)
        })
        .collect()
}

/// The homed registers a nested program in `region` of the operation at
/// `operation` receives: a fold's own transition keeps its carries' homes,
/// and the arms of a conditional link theirs.
fn nested_homes(
    region: SolveRegionField,
    operation: usize,
    storage: &StorageLayout,
    homed: &Homed,
) -> Homed {
    match region {
        SolveRegionField::Transition => storage.fold_homed(operation),
        SolveRegionField::IfTrue => homed.arm(operation, 0),
        SolveRegionField::Otherwise => homed.arm(operation, 1),
        _ => Homed::default(),
    }
}

/// Per register of a program: the register whose storage it names. An
/// in-place update's destination names its aggregate's; every other register
/// names its own.
fn storage_roots(same_as: &[Option<usize>], registers: usize) -> Vec<usize> {
    let mut root: Vec<usize> = (0..registers).collect();
    for (register, aggregate) in same_as.iter().enumerate() {
        if let (Some(aggregate), Some(entry)) = (aggregate, root.get_mut(register)) {
            *entry = *aggregate;
        }
    }
    root
}

/// The end of `register`'s chain of in-place updates.
fn resolve(root: &[usize], mut register: usize) -> usize {
    while root[register] != register {
        register = root[register];
    }
    register
}

/// The programs nested in `operation`, each with its region, in the order the
/// operation lists them. An operation whose regions a frame cannot name
/// (an assigned conditional) is refused.
fn nested_programs(
    operation: &SolveOperation,
) -> Result<Vec<(SolveRegionField, &TypedProgram)>, String> {
    Ok(match operation {
        SolveOperation::Conditional {
            if_true,
            else_ifs,
            otherwise,
            ..
        } => {
            let fields = std::iter::once(SolveRegionField::IfTrue)
                .chain((0u32..).zip(else_ifs.iter()).flat_map(|(arm, _)| {
                    [
                        SolveRegionField::ElseIfGuard(arm),
                        SolveRegionField::ElseIfBody(arm),
                    ]
                }))
                .chain(std::iter::once(SolveRegionField::Otherwise));
            fields
                .zip(conditional_regions(if_true, else_ifs, otherwise))
                .map(|(field, region)| (field, region.body()))
                .collect()
        }
        SolveOperation::Map { body, .. } => vec![(SolveRegionField::Body, body.body())],
        SolveOperation::Fold {
            transition,
            continuation,
            ..
        } => std::iter::once((SolveRegionField::Transition, transition.body()))
            .chain(
                continuation
                    .iter()
                    .map(|region| (SolveRegionField::Continuation, region.body())),
            )
            .collect(),
        SolveOperation::AssignedConditional { .. } => {
            return Err("frame pools: an assigned conditional's regions have no frame".to_owned());
        }
        _ => Vec::new(),
    })
}
