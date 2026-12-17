//! Registers a C printer serves without a temporary of their own: computed
//! straight into a slot (`forward_to`), updated in another register's storage
//! (`same_as`), never read (`unread`), or printed at their one use
//! (`inline_of`).
//!
//! These decisions are issued with the program, once, and a printer reads
//! them. They count the registers the C reads: each operation's operands as
//! [`crate::SolveOperation::visit_input_registers`] visits them, once per
//! occurrence, except the indices of an element access placed at a static
//! offset, which the C never prints. A region reads its parent's registers
//! only through its operation's captures.

use serde::Serialize;
use serde_json::Value;

use super::super::register_uses::RegisterUses;
use super::super::{SolveOperation, SolveSlot, SolveSpannedOperation, SolveValueType};

/// Whether the C reads a register.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(in crate::typed_program::program) enum ReadState {
    /// Read at least once.
    Read,
    /// Never read: the C references it with `(void)`.
    Unread,
    /// A constant never read: not printed at all, so not declared.
    Dead,
}

impl Serialize for ReadState {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        match self {
            Self::Read => serializer.serialize_bool(false),
            Self::Unread => serializer.serialize_bool(true),
            Self::Dead => serializer.serialize_str("dead"),
        }
    }
}

/// For one fold, per carried output, the transition store that only writes
/// the carry back to itself.
type UnchangedStores = Box<[Option<usize>]>;

/// For one fold, the inner folds of its transition whose seed is a carry
/// kept in its own storage, as (transition operation, carry).
type SeededFolds = Box<[(usize, usize)]>;

/// The storage decisions of one program, by the field names a printer reads.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub(in crate::typed_program::program) struct StorageLayout {
    /// Per register: the slot a value computed only to be stored is computed
    /// straight into.
    forward_to: Box<[Option<usize>]>,
    /// Per register: the register whose storage an `update_element` writes in
    /// place, resolved to the root of a chain of such updates.
    same_as: Box<[Option<usize>]>,
    /// Per register: whether the C reads it.
    unread: Box<[ReadState]>,
    /// The slot of every load, in operation order.
    loaded_slots: Box<[usize]>,
    /// Per register: the index of the operation printed at its one use.
    inline_of: Box<[Option<usize>]>,
    /// Per operation: for a fold, whether each carried output is written in
    /// place, straight into its carried register's storage, with no staged
    /// copy (see [`fold_in_place`]).
    fold_in_place: Box<[Option<Box<[bool]>>]>,
    /// Per operation: for a fold, per carried output written in place, the
    /// transition's store that only writes the carry back to itself, which
    /// the C need not print (see [`fold_unchanged`]).
    fold_unchanged: Box<[Option<UnchangedStores>]>,
    /// Per operation: for a fold, per carried array written in place, the
    /// transition's chain of element updates that names the carry's own
    /// storage, and its output store, which the C need not print (see
    /// [`fold_home`]).
    fold_homes: Box<[Option<FoldHomes>]>,
    /// Per operation: for a fold with [`fold_homes`], its transition's final
    /// `same_as` table, in which each homed register names the carry's
    /// storage (see [`fold_transition_same_as`]).
    fold_transition_same_as: Box<[Option<SameAs>]>,
    /// Per operation: for a fold with [`fold_homes`], the inner folds of its
    /// transition seeded from the carry in the carry's own storage, as
    /// (transition operation, carry): their seed copy is not printed (see
    /// [`fold_home`]).
    fold_transition_seeded: Box<[Option<SeededFolds>]>,
    /// Per operation: for a fold, per binder axis, whether the binder is a C
    /// local of the fold's own scope instead of a frame member (see
    /// [`fold_binder_local`]).
    fold_binder_local: Box<[Option<Box<[bool]>>]>,
}

/// For one fold, per carried output, its transition's update chain in the
/// carry's storage.
type FoldHomes = Box<[Option<fold_home::FoldHome>]>;

/// Per register of one program: the register whose storage it is updated in.
type SameAs = Box<[Option<usize>]>;

impl StorageLayout {
    /// Per register: the operation whose use the C prints it at.
    pub(in crate::typed_program::program) fn inline_of(&self) -> &[Option<usize>] {
        &self.inline_of
    }

    /// Per register: the slot its value is computed straight into.
    pub(in crate::typed_program::program) fn forward_to(&self) -> &[Option<usize>] {
        &self.forward_to
    }

    /// Per register: the register whose storage it is updated in.
    pub(in crate::typed_program::program) fn same_as(&self) -> &[Option<usize>] {
        &self.same_as
    }

    /// Per register: whether the C reads it.
    pub(in crate::typed_program::program) fn unread(&self) -> &[ReadState] {
        &self.unread
    }

    /// For the fold at `operation`: whether each carried output is written
    /// in place, with no staged copy; `None` for any other operation.
    pub(in crate::typed_program::program) fn fold_in_place(
        &self,
        operation: usize,
    ) -> Option<&[bool]> {
        self.fold_in_place.get(operation)?.as_deref()
    }

    /// For the fold at `operation`: whether each binder axis is a local of
    /// the fold's scope; `None` for any other operation.
    pub(in crate::typed_program::program) fn fold_binder_local(
        &self,
        operation: usize,
    ) -> Option<&[bool]> {
        self.fold_binder_local.get(operation)?.as_deref()
    }
}

impl StorageLayout {
    /// For the fold at `operation`: the transition registers that keep its
    /// carries in their own storage (see [`fold_home`]).
    /// Whether the fold at `operation` keeps carried output `output` in its
    /// own storage: written in place, with its update chain there.
    pub(in crate::typed_program::program) fn fold_keeps_home(
        &self,
        operation: usize,
        output: usize,
    ) -> bool {
        self.fold_homes
            .get(operation)
            .and_then(Option::as_deref)
            .and_then(|homes| homes.get(output))
            .is_some_and(Option::is_some)
    }

    pub(in crate::typed_program::program) fn fold_home_registers(
        &self,
        operation: usize,
    ) -> Vec<usize> {
        self.fold_homes
            .get(operation)
            .and_then(Option::as_deref)
            .into_iter()
            .flatten()
            .flatten()
            .flat_map(|home| home.registers().iter().copied())
            .collect()
    }
}

/// The program as its printer reads it: serialized operations, register types
/// and slot types, plus the decisions already issued for it.
pub(in crate::typed_program::program) struct StorageInputs<'a> {
    pub slots: &'a [SolveSlot],
    pub register_types: &'a [SolveValueType],
    pub operations: &'a [SolveSpannedOperation],
    pub alias_of: &'a [Option<usize>],
    pub static_offsets: &'a [Option<u32>],
    /// For the fold at an operation: the carried outputs its transition
    /// keeps in the carry's own storage (`SolvePrintPlan::fold_carry_registers`).
    pub fold_carries: &'a dyn Fn(usize) -> Vec<(usize, Vec<usize>)>,
}

impl StorageLayout {
    pub(in crate::typed_program::program) fn of(
        inputs: &StorageInputs<'_>,
    ) -> Result<Self, serde_json::Error> {
        let register_types: Vec<Value> = inputs
            .register_types
            .iter()
            .map(serde_json::to_value)
            .collect::<Result<_, _>>()?;
        let slot_types: Vec<Value> = inputs
            .slots
            .iter()
            .map(|slot| serde_json::to_value(slot.value_type()))
            .collect::<Result<_, _>>()?;
        let issued: Vec<Value> = inputs
            .operations
            .iter()
            .map(serde_json::to_value)
            .collect::<Result<_, _>>()?;
        // The forms after constant-index accesses carry their direct offset.
        let placed: Vec<Value> = issued
            .iter()
            .zip(inputs.static_offsets)
            .map(|(issued, offset)| {
                let mut issued = issued.clone();
                if let (Some(offset), Some(operation)) =
                    (offset, issued["operation"].as_object_mut())
                {
                    operation.insert("static_offset".to_owned(), Value::from(*offset));
                }
                issued
            })
            .collect();
        let printed = RegisterUses::printed(
            register_types.len(),
            inputs.operations,
            inputs.static_offsets,
        );
        let reads = Reads::of(&printed, inputs.operations.len());
        let forward_to = forwards(&issued, &register_types, &slot_types, &reads.count);
        let same_as = in_place(
            &issued,
            &register_types,
            inputs.alias_of,
            &forward_to,
            &reads.count,
        );
        let (unread, loaded_slots) = unread(&placed, &reads.count);
        let inline_of = inlines(&Inlining {
            issued: &placed,
            register_types: &register_types,
            reads: &reads,
            served: &|register: usize| {
                inputs.alias_of.get(register).is_some_and(Option::is_some)
                    || forward_to.get(register).is_some_and(Option::is_some)
                    || same_as.get(register).is_some_and(Option::is_some)
            },
            unread: &unread,
        });
        let fold_in_place = fold_in_place(inputs, &forward_to, &same_as, &inline_of);
        let fold_homes = fold_homes(inputs, &fold_in_place);
        let fold_unchanged = fold_unchanged(inputs.operations, &fold_in_place, &fold_homes);
        let fold_transition_same_as = fold_transition_same_as(inputs.operations, &fold_homes);
        let fold_transition_seeded = fold_homes
            .iter()
            .map(|homes| {
                let seeded: Box<[_]> = homes
                    .as_deref()?
                    .iter()
                    .flatten()
                    .flat_map(|home| home.seeded().iter().copied())
                    .collect();
                (!seeded.is_empty()).then_some(seeded)
            })
            .collect();
        let fold_binder_local = fold_binder_local(inputs.operations);
        Ok(Self {
            forward_to,
            same_as,
            unread,
            loaded_slots,
            inline_of,
            fold_in_place,
            fold_unchanged,
            fold_homes,
            fold_transition_same_as,
            fold_transition_seeded,
            fold_binder_local,
        })
    }
}

fn index(value: &Value) -> Option<usize> {
    value.as_u64().and_then(|id| usize::try_from(id).ok())
}

/// Operations that compute element-wise into their destination and never
/// fault (Integer results excepted, whose domain check can).
const POINTWISE: [&str; 7] = [
    "constant", "unary", "binary", "compare", "convert", "select", "fill",
];

fn is_integer(value_type: &Value) -> bool {
    value_type["scalar"]["kind"] == "integer"
}

/// A load, a store, or a pointwise operation with a non-Integer result.
fn cannot_fault(operation: &Value, register_types: &[Value]) -> bool {
    let kind = &operation["operation"];
    if kind == "load" || kind == "store" {
        return true;
    }
    let integer_result = index(&operation["destination"])
        .and_then(|id| register_types.get(id))
        .is_none_or(is_integer);
    POINTWISE.iter().any(|pointwise| kind == *pointwise) && !integer_result
}

/// The registers the C reads, from the typed operations.
pub(super) struct Reads {
    /// Per register: how many times the C reads it.
    pub count: Vec<usize>,
    /// Per operation: the distinct registers it reads, ascending.
    pub operands: Vec<Vec<usize>>,
}

impl Reads {
    /// From the uses the C prints, over `operations` operations.
    fn of(uses: &RegisterUses, operations: usize) -> Self {
        let readers = uses.all_readers();
        let mut operands: Vec<Vec<usize>> = vec![Vec::new(); operations];
        // Registers ascend and each reads list ascends, so a register lands
        // in an operation's list once, in order.
        for (register, reader) in readers
            .iter()
            .enumerate()
            .flat_map(|(register, readers)| readers.iter().map(move |reader| (register, *reader)))
        {
            if operands[reader].last() != Some(&register) {
                operands[reader].push(register);
            }
        }
        let count = readers.iter().map(Vec::len).collect();
        Self { count, operands }
    }
}

/// Per register: the slot of a value computed only to be stored. The register
/// is defined by a non-faulting pointwise operation and read exactly once, by
/// a `store` of the whole register into a slot of its exact (non-Integer)
/// type; that slot is not loaded before the store, and nothing between the
/// definition and the store stores it or may fault, so writing it early is
/// unobservable (a non-Startup fault keeps earlier stores).
fn forwards(
    issued: &[Value],
    register_types: &[Value],
    slot_types: &[Value],
    uses: &[usize],
) -> Box<[Option<usize>]> {
    let mut forwards = vec![None; register_types.len()];
    for (store_index, store) in issued.iter().enumerate() {
        let store = &store["operation"];
        if store["operation"] != "store" {
            continue;
        }
        let Some(register) = index(&store["source"]) else {
            continue;
        };
        let slot = &store["slot"];
        let (Some(slot_id), Some(value_type)) = (index(slot), register_types.get(register)) else {
            continue;
        };
        let Some(slot_type) = slot_types.get(slot_id) else {
            continue;
        };
        if uses[register] != 1 || slot_type != value_type || is_integer(value_type) {
            continue;
        }
        let Some(definition) = issued[..store_index].iter().position(|earlier| {
            earlier["operation"]["destination"].as_u64() == Some(register as u64)
        }) else {
            continue;
        };
        let defining = &issued[definition]["operation"];
        let pointwise = POINTWISE.iter().any(|kind| defining["operation"] == *kind);
        let loaded_before = issued[..store_index].iter().any(|earlier| {
            earlier["operation"]["operation"] == "load" && earlier["operation"]["slot"] == *slot
        });
        let quiet_between = issued[definition + 1..store_index].iter().all(|later| {
            let operation = &later["operation"];
            let stores_slot = operation["operation"] == "store" && operation["slot"] == *slot;
            !stores_slot && cannot_fault(operation, register_types)
        });
        if pointwise && !loaded_before && quiet_between && cannot_fault(defining, register_types) {
            forwards[register] = Some(slot_id);
        }
    }
    forwards.into_boxed_slice()
}

/// Per register: an `update_element` destination's aggregate, when that update
/// is the aggregate's only use and the aggregate is ordinary scratch (neither
/// read from a slot in place nor computed into one), resolved to the root of
/// a chain of such updates. Registers are defined before use, so a chain
/// cannot cycle.
fn in_place(
    issued: &[Value],
    register_types: &[Value],
    alias_of: &[Option<usize>],
    forward_to: &[Option<usize>],
    uses: &[usize],
) -> Box<[Option<usize>]> {
    let unbound =
        |table: &[Option<usize>], register: usize| table.get(register).is_none_or(Option::is_none);
    let mut shared = vec![None; register_types.len()];
    for issued in issued {
        let operation = &issued["operation"];
        if operation["operation"] != "update_element" {
            continue;
        }
        let (Some(destination), Some(aggregate)) = (
            index(&operation["destination"]),
            index(&operation["aggregate"]),
        ) else {
            continue;
        };
        if uses.get(aggregate) == Some(&1)
            && unbound(alias_of, aggregate)
            && unbound(forward_to, aggregate)
            && register_types.get(aggregate) == register_types.get(destination)
        {
            shared[destination] = Some(aggregate);
        }
    }
    for register in 0..shared.len() {
        let mut root = register;
        while let Some(next) = shared[root] {
            root = next;
        }
        if root != register {
            shared[register] = Some(root);
        }
    }
    shared.into_boxed_slice()
}

/// Which registers the C never reads, and which slots some load reads.
fn unread(placed: &[Value], uses: &[usize]) -> (Box<[ReadState]>, Box<[usize]>) {
    let loaded = placed
        .iter()
        .filter(|issued| issued["operation"]["operation"] == "load")
        .filter_map(|issued| index(&issued["operation"]["slot"]))
        .collect();
    let mut unread: Vec<ReadState> = uses
        .iter()
        .map(|count| {
            if *count == 0 {
                ReadState::Unread
            } else {
                ReadState::Read
            }
        })
        .collect();
    for issued in placed {
        let operation = &issued["operation"];
        if operation["operation"] == "constant"
            && let Some(register) = index(&operation["destination"])
            && uses.get(register) == Some(&0)
        {
            unread[register] = ReadState::Dead;
        }
    }
    (unread.into_boxed_slice(), loaded)
}

/// Per operation: for a fold, whether each carried output is written in
/// place. An output qualifies when its transition keeps the carry in the
/// carry's own storage (for an array, a Direct fold edit: the transition
/// consumes the last read of the carried value before it writes the result;
/// for a scalar, no read of the old value prints after the write, see
/// [`fold_scalar`]) and the carried register is ordinary storage of its own,
/// printed where it is defined: not a slot read in place,
/// computed into a slot, or updated in another register's storage, and no
/// initial value or capture of the fold resolves to it through shared update
/// storage. The frame pools cannot share it either: a fold's captures,
/// initial values and destinations stay live for the fold's whole span, and
/// only disjoint intervals share a pool. The transition then reads each
/// carried value from the carried register and writes its result there, with
/// no staged copy and no copy back.
fn fold_in_place(
    inputs: &StorageInputs<'_>,
    forward_to: &[Option<usize>],
    same_as: &[Option<usize>],
    inline_of: &[Option<usize>],
) -> Box<[Option<Box<[bool]>>]> {
    let bound =
        |table: &[Option<usize>], register: usize| table.get(register).is_some_and(Option::is_some);
    // `same_as` already names each register's root, not the next link.
    let root = |register: usize| same_as.get(register).copied().flatten().unwrap_or(register);
    inputs
        .operations
        .iter()
        .enumerate()
        .map(|(index, spanned)| {
            let SolveOperation::Fold {
                initial,
                captures,
                destinations,
                transition,
                ..
            } = &spanned.operation
            else {
                return None;
            };
            let carried = (inputs.fold_carries)(index);
            let placed = destinations
                .iter()
                .enumerate()
                .map(|(output, destination)| {
                    let register = destination.index();
                    let scalar = inputs
                        .register_types
                        .get(register)
                        .is_some_and(|value_type| value_type.dimensions().is_empty());
                    let edited = if scalar {
                        fold_scalar::in_place(transition.body(), output)
                    } else {
                        carried.iter().any(|(edited, _)| *edited == output)
                    };
                    edited
                        && !bound(inputs.alias_of, register)
                        && !bound(inline_of, register)
                        && !bound(forward_to, register)
                        && !bound(same_as, register)
                        && !initial
                            .iter()
                            .chain(captures)
                            .any(|read| root(read.index()) == register)
                })
                .collect();
            Some(placed)
        })
        .collect()
}

/// Per operation: for a fold, per binder axis of its domain, whether the
/// binder is a C local of the fold's own scope.
///
/// A binder qualifies when its value, and any address of it, stays within
/// the generated invocation of that scope. The fold's loop header is the
/// binder's only writer. Its only readers are the fold's continuation and
/// transition, which take it as a region input: it is no register of the
/// program the fold belongs to, and no operation outside the fold can name
/// it. Those regions belong to the same frame owner as the fold, so they
/// print inline inside the fold's scope in the owner's one invocation. A
/// region that passes the binder's address to a call does so inside that
/// scope, and the call returns before the scope ends. Its value is never
/// read after a fault exit or across invocations, which is why the frame
/// kept it only by habit. Every axis of every fold qualifies, each nested
/// fold's binders included: they are locals of their own nested scope.
fn fold_binder_local(operations: &[SolveSpannedOperation]) -> Box<[Option<Box<[bool]>>]> {
    operations
        .iter()
        .map(|spanned| {
            let SolveOperation::Fold { domain, .. } = &spanned.operation else {
                return None;
            };
            Some(vec![true; domain.binders.len()].into_boxed_slice())
        })
        .collect()
}

/// Per operation: for a fold, per output written in place, its unchanged
/// store: a carry stored as loaded (see [`fold_scalar::unchanged_store`]),
/// or the output store of an update chain kept in the carry (see
/// [`fold_home`]). Either only writes the carry back to itself.
fn fold_unchanged(
    operations: &[SolveSpannedOperation],
    fold_in_place: &[Option<Box<[bool]>>],
    fold_homes: &[Option<FoldHomes>],
) -> Box<[Option<UnchangedStores>]> {
    operations
        .iter()
        .zip(fold_in_place)
        .zip(fold_homes)
        .map(|((spanned, placed), homes)| {
            let SolveOperation::Fold { transition, .. } = &spanned.operation else {
                return None;
            };
            let placed = placed.as_deref()?;
            let home = |output: usize| {
                homes
                    .as_deref()
                    .and_then(|homes| homes.get(output)?.as_ref())
                    .map(fold_home::FoldHome::store)
            };
            Some(
                placed
                    .iter()
                    .enumerate()
                    .map(|(output, in_place)| {
                        in_place
                            .then(|| {
                                fold_scalar::unchanged_store(transition.body(), output)
                                    .or_else(|| home(output))
                            })
                            .flatten()
                    })
                    .collect(),
            )
        })
        .collect()
}

/// Per operation: for a fold whose transition keeps an update chain in a
/// carry's own storage, the transition's final `same_as` table: its own,
/// with each chain register naming the carried load that roots its chain.
fn fold_transition_same_as(
    operations: &[SolveSpannedOperation],
    fold_homes: &[Option<FoldHomes>],
) -> Box<[Option<SameAs>]> {
    operations
        .iter()
        .zip(fold_homes)
        .map(|(spanned, homes)| {
            let SolveOperation::Fold { transition, .. } = &spanned.operation else {
                return None;
            };
            let homes = homes.as_deref()?;
            let layout = transition.body().print_layout().ok()?;
            let mut same_as = layout.storage_layout.same_as.clone();
            let placed = homes.iter().flatten().flat_map(|home| {
                home.registers()
                    .iter()
                    .map(|&register| (register, home.root()))
            });
            for (register, root) in placed {
                if let Some(entry) = same_as.get_mut(register) {
                    *entry = Some(root);
                }
            }
            Some(same_as)
        })
        .collect()
}

/// Per operation: for a fold, per carried array written in place, its
/// transition's issued update chain in the carry's storage (see
/// [`fold_home`]).
fn fold_homes(
    inputs: &StorageInputs<'_>,
    fold_in_place: &[Option<Box<[bool]>>],
) -> Box<[Option<FoldHomes>]> {
    inputs
        .operations
        .iter()
        .zip(fold_in_place)
        .map(|(spanned, placed)| {
            let SolveOperation::Fold {
                destinations,
                transition,
                ..
            } = &spanned.operation
            else {
                return None;
            };
            let placed = placed.as_deref()?;
            let issued = spanned.fold_homes()?;
            let homes: FoldHomes = placed
                .iter()
                .zip(destinations)
                .enumerate()
                .map(|(output, (in_place, destination))| {
                    let array = inputs
                        .register_types
                        .get(destination.index())
                        .is_some_and(|value_type| !value_type.dimensions().is_empty());
                    let home = issued.get(output)?.as_ref()?;
                    (*in_place && array)
                        .then(|| fold_home::of(transition.body(), output, home))
                        .flatten()
                })
                .collect();
            homes.iter().any(Option::is_some).then_some(homes)
        })
        .collect()
}

mod fold_home;
mod fold_scalar;
pub(in crate::typed_program::program) use fold_scalar::{output_slot, printed_at, single_store};
mod inline;
use inline::{Inlining, inlines};
