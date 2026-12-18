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
//! References are counted conservatively, as the storage decisions beside
//! this module count them: every number in an operation's serialized form,
//! outside its slot, owner and nested programs, counts as a reference to the
//! register with that index. Over-reporting only lengthens intervals.

use serde_json::Value;

use super::{SolveFramePool, SolvePooledProgram, SolveRegionField, SolveRegionStep};

/// The pools of an owner, and the pool of each register of each of its
/// programs.
pub(super) struct Allocation {
    pub pools: Box<[SolveFramePool]>,
    pub programs: Box<[SolvePooledProgram]>,
}

/// Assign the array registers of the serialized owner `owner` to pools.
pub(super) fn allocate(owner: &Value) -> Result<Allocation, String> {
    let mut walk = Walk::default();
    walk.collect(owner, Vec::new(), &[])?;
    let Walk {
        mut demands,
        mut programs,
        ..
    } = walk;
    demands.sort_by_key(|demand| (demand.first, demand.last));
    let mut pools: Vec<(PoolKey, usize)> = Vec::new();
    for demand in demands {
        let pool = pools
            .iter()
            .position(|(key, end)| *key == demand.key && *end < demand.first)
            .unwrap_or_else(|| {
                pools.push((demand.key.clone(), 0));
                pools.len() - 1
            });
        pools[pool].1 = demand.last;
        if let Some(entry) = programs
            .get_mut(demand.program)
            .and_then(|program| program.pool_of.get_mut(demand.register))
        {
            *entry = Some(pool);
        }
    }
    let pools = pools
        .into_iter()
        .map(|(key, _)| key.pool())
        .collect::<Result<_, _>>()?;
    Ok(Allocation {
        pools,
        programs: programs.into_boxed_slice(),
    })
}

/// What two registers must agree in to share a pool: the serialized scalar
/// type and element count.
#[derive(Clone, PartialEq)]
struct PoolKey {
    scalar: Value,
    scalar_count: Value,
}

impl PoolKey {
    fn pool(self) -> Result<SolveFramePool, String> {
        let scalar =
            serde_json::from_value(self.scalar).map_err(|error| format!("frame pools: {error}"))?;
        let scalar_count = self
            .scalar_count
            .as_u64()
            .and_then(|count| u32::try_from(count).ok())
            .ok_or("frame pools: a pooled register has no element count")?;
        Ok(SolveFramePool {
            scalar,
            scalar_count,
        })
    }
}

/// One array register's storage demand within an owner: its program (an
/// index into the walk's programs), its id, its live interval in the owner's
/// depth-first operation order, and its storage key.
struct Demand {
    program: usize,
    register: usize,
    first: usize,
    last: usize,
    key: PoolKey,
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
        program: &Value,
        path: Vec<SolveRegionStep>,
        homed: &[usize],
    ) -> Result<(), String> {
        let Some(register_types) = program.get("register_types").and_then(Value::as_array) else {
            return Ok(());
        };
        let mut pooled = pooled_registers(program, register_types);
        for &register in homed {
            if let Some(entry) = pooled.get_mut(register) {
                *entry = false;
            }
        }
        let root = storage_roots(program, register_types.len());
        let mut interval: Vec<Option<(usize, usize)>> = vec![None; register_types.len()];
        let operations = program.get("operations").and_then(Value::as_array);
        for (index, issued) in operations.into_iter().flatten().enumerate() {
            let start = self.clock;
            self.clock += 1;
            let operation = &issued["operation"];
            let mut nested = Vec::new();
            nested_programs(operation, &mut Vec::new(), &mut nested);
            let homes = fold_homes(program, index);
            for (place, child) in nested {
                let mut path = path.clone();
                let step = region_step(index, &place)?;
                let homed = transition_homes(&step, &homes);
                path.push(step);
                self.collect(child, path, homed)?;
            }
            let end = self.clock.max(start + 1) - 1;
            let mut referenced = Vec::new();
            operation_registers(operation, &mut referenced);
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
        });
        for (register, span) in interval.iter().enumerate() {
            if let (true, Some((first, last))) = (pooled[register], span) {
                self.demands.push(Demand {
                    program: program_index,
                    register,
                    first: *first,
                    last: *last,
                    key: PoolKey {
                        scalar: register_types[register]["scalar"].clone(),
                        scalar_count: register_types[register]["scalar_count"].clone(),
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
fn pooled_registers(program: &Value, register_types: &[Value]) -> Vec<bool> {
    let layout = &program["storage_layout"];
    let served = |table: &Value, register: usize| {
        table
            .get(register)
            .is_some_and(|entry| !entry.is_null() && *entry != false)
    };
    register_types
        .iter()
        .enumerate()
        .map(|(register, value_type)| {
            value_type["scalar_count"].as_u64().unwrap_or(0) > 1
                && ![
                    &program["alias_of"],
                    &layout["forward_to"],
                    &layout["same_as"],
                ]
                .iter()
                .any(|table| served(table, register))
                && layout["unread"].get(register) != Some(&Value::from("dead"))
        })
        .collect()
}

/// The homed registers a nested program at `step` receives: only a fold's
/// own transition keeps its carries' homes.
fn transition_homes<'h>(step: &SolveRegionStep, homes: &'h [usize]) -> &'h [usize] {
    if step.region == SolveRegionField::Transition {
        homes
    } else {
        &[]
    }
}

/// The transition registers the fold at `operation` of `program` keeps in
/// its carries' own storage (its issued `fold_homes`).
fn fold_homes(program: &Value, operation: usize) -> Vec<usize> {
    program["storage_layout"]["fold_homes"]
        .get(operation)
        .and_then(Value::as_array)
        .into_iter()
        .flatten()
        .filter_map(|home| home.get("registers").and_then(Value::as_array))
        .flatten()
        .filter_map(|register| register.as_u64().and_then(|id| usize::try_from(id).ok()))
        .collect()
}

/// Per register of `program`: the register whose storage it names. An
/// in-place update's destination names its aggregate's; every other register
/// names its own.
fn storage_roots(program: &Value, registers: usize) -> Vec<usize> {
    let mut root: Vec<usize> = (0..registers).collect();
    let shared = program["storage_layout"]
        .get("same_as")
        .and_then(Value::as_array);
    for (register, aggregate) in shared.into_iter().flatten().enumerate() {
        if let Some(aggregate) = aggregate.as_u64().and_then(|id| usize::try_from(id).ok()) {
            root[register] = aggregate;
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

/// The step to a program found at `place` below operation `operation`: the
/// body of one of the regions an operation holds.
fn region_step(operation: usize, place: &[String]) -> Result<SolveRegionStep, String> {
    let region = match place {
        [fields @ .., body] if body == "body" => SolveRegionField::at(fields),
        _ => None,
    };
    region
        .map(|region| SolveRegionStep { operation, region })
        .ok_or_else(|| format!("frame pools: a nested program at an unknown place {place:?}"))
}

/// The programs nested in an operation, each with the fields that lead to it.
fn nested_programs<'v>(
    value: &'v Value,
    place: &mut Vec<String>,
    found: &mut Vec<(Vec<String>, &'v Value)>,
) {
    if value.get("operations").is_some() {
        found.push((place.clone(), value));
        return;
    }
    match value {
        Value::Object(fields) => {
            for (key, field) in fields {
                place.push(key.clone());
                nested_programs(field, place, found);
                place.pop();
            }
        }
        Value::Array(items) => {
            for (index, item) in items.iter().enumerate() {
                place.push(index.to_string());
                nested_programs(item, place, found);
                place.pop();
            }
        }
        _ => {}
    }
}

/// Every number an operation names outside its slot and owner, nested
/// programs excluded: its registers, read or written.
fn operation_registers(value: &Value, registers: &mut Vec<usize>) {
    match value {
        Value::Number(number) => {
            registers.extend(number.as_u64().and_then(|id| usize::try_from(id).ok()));
        }
        Value::Array(items) => items
            .iter()
            .for_each(|item| operation_registers(item, registers)),
        Value::Object(fields) => {
            if fields.contains_key("operations") {
                return;
            }
            for (key, field) in fields {
                if !matches!(key.as_str(), "slot" | "owner") {
                    operation_registers(field, registers);
                }
            }
        }
        _ => {}
    }
}
