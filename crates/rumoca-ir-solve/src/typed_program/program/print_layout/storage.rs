//! Registers a C printer serves without a temporary of their own: computed
//! straight into a slot (`forward_to`), updated in another register's storage
//! (`same_as`), never read (`unread`), or printed at their one use
//! (`inline_of`).
//!
//! These decisions are issued with the program, once, and a printer reads
//! them. They count register uses conservatively, the way the printer that
//! first made them did: every number in an operation's serialized form, other
//! than its definitions, slot and owner, counts as a read of the register with
//! that index, nested programs excluded. Counting a number that is not a
//! register only ever makes a decision rarer, never wrong; counting true reads
//! instead is a separate, reviewed change, since it changes the printed C.

use serde::Serialize;
use serde_json::Value;

use super::super::{SolveSlot, SolveSpannedOperation, SolveValueType};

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
}

impl StorageLayout {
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
}

/// The program as its printer reads it: serialized operations, register types
/// and slot types, plus the decisions already issued for it.
pub(in crate::typed_program::program) struct StorageInputs<'a> {
    pub slots: &'a [SolveSlot],
    pub register_types: &'a [SolveValueType],
    pub operations: &'a [SolveSpannedOperation],
    pub assigned_states: Value,
    pub alias_of: &'a [Option<usize>],
    pub static_offsets: &'a [Option<u32>],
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
        let forward_to = forwards(&issued, &register_types, &slot_types);
        let same_as = in_place(&issued, &register_types, inputs.alias_of, &forward_to);
        let (unread, loaded_slots) = reads(&placed, register_types.len());
        let inline_of = inlines(&Inlining {
            issued: &placed,
            register_types: &register_types,
            assigned_states: &inputs.assigned_states,
            served: &|register: usize| {
                inputs.alias_of.get(register).is_some_and(Option::is_some)
                    || forward_to.get(register).is_some_and(Option::is_some)
                    || same_as.get(register).is_some_and(Option::is_some)
            },
            unread: &unread,
        });
        Ok(Self {
            forward_to,
            same_as,
            unread,
            loaded_slots,
            inline_of,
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

/// Count every register an operation may read: any number outside its
/// definitions, slot and owner, nested programs excluded (a region reads its
/// parent's registers only through the operation's `captures`).
fn count_uses(value: &Value, uses: &mut [usize]) {
    match value {
        Value::Number(_) => {
            if let Some(count) = index(value).and_then(|id| uses.get_mut(id)) {
                *count += 1;
            }
        }
        Value::Array(items) => items.iter().for_each(|item| count_uses(item, uses)),
        Value::Object(fields) => {
            if fields.contains_key("operations") {
                return;
            }
            for (key, field) in fields {
                if !matches!(
                    key.as_str(),
                    "destination" | "destinations" | "slot" | "owner"
                ) {
                    count_uses(field, uses);
                }
            }
        }
        _ => {}
    }
}

fn uses_of(issued: &[Value], registers: usize) -> Vec<usize> {
    let mut uses = vec![0usize; registers];
    for issued in issued {
        count_uses(&issued["operation"], &mut uses);
    }
    uses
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
) -> Box<[Option<usize>]> {
    let uses = uses_of(issued, register_types.len());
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
) -> Box<[Option<usize>]> {
    let uses = uses_of(issued, register_types.len());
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

/// Which registers the C never reads, and which slots some load reads. The
/// indices of a statically placed element access are not read.
fn reads(placed: &[Value], registers: usize) -> (Box<[ReadState]>, Box<[usize]>) {
    let mut uses = vec![0usize; registers];
    for issued in placed {
        let operation = &issued["operation"];
        if operation.get("static_offset").is_some() {
            let mut read = operation.clone();
            if let Some(fields) = read.as_object_mut() {
                fields.remove("indices");
            }
            count_uses(&read, &mut uses);
        } else {
            count_uses(operation, &mut uses);
        }
    }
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

mod inline;
use inline::{Inlining, inlines};
