//! The interface of each record class (MLS §6.2): its elements by name, each
//! with its type and its literal sizes. A record has no protected elements
//! (§4.7; Resolve refuses them), so every element is public. A record argument of another
//! class agrees with a record parameter when both interfaces have the same
//! named elements of agreeing types and sizes (§12.4.1, compare §6.7).
//!
//! A record gets no interface when any of its elements is uncertain here: a
//! type this table does not resolve, a size that is not a literal, a pending
//! redeclaration, or a base class without an interface. An argument of such a
//! record is then compared by its class, as before, and refused unless it
//! extends the parameter's record.

use rumoca_core::{ClassType, DefId, TypeId};
use rumoca_ir_ast::{ClassTree, Component, Type, TypeTable};
use std::collections::{BTreeMap, HashMap};

/// One element of a record interface.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct RecordElement {
    pub(crate) type_id: TypeId,
    pub(crate) shape: Vec<usize>,
}

/// The elements of a record by name.
pub(crate) type RecordInterface = BTreeMap<String, RecordElement>;

/// The interface of every record class of `tree` whose elements are certain.
pub(crate) fn build_record_interfaces(
    tree: &ClassTree,
    type_table: &TypeTable,
    type_ids_by_def_id: &HashMap<DefId, TypeId>,
) -> HashMap<DefId, RecordInterface> {
    let mut cache = HashMap::new();
    for def_id in tree.def_map.keys().copied() {
        let is_record = tree
            .get_class_by_def_id(def_id)
            .is_some_and(|class| class.class_type == ClassType::Record);
        if is_record {
            let mut visiting = Vec::new();
            collect(
                tree,
                type_table,
                type_ids_by_def_id,
                def_id,
                &mut cache,
                &mut visiting,
            );
        }
    }
    cache
        .into_iter()
        .filter_map(|(def_id, interface)| interface.map(|interface| (def_id, interface)))
        .collect()
}

/// All elements of `def_id`, inherited ones included, or `None` when one of
/// them is uncertain.
fn collect(
    tree: &ClassTree,
    type_table: &TypeTable,
    type_ids_by_def_id: &HashMap<DefId, TypeId>,
    def_id: DefId,
    cache: &mut HashMap<DefId, Option<RecordInterface>>,
    visiting: &mut Vec<DefId>,
) -> Option<RecordInterface> {
    if visiting.contains(&def_id) {
        return None;
    }
    let class = tree.get_class_by_def_id(def_id)?;
    visiting.push(def_id);
    let mut elements = BTreeMap::new();
    let mut certain = true;
    for ext in &class.extends {
        let base = ext
            .base_def_id
            .and_then(|base| collect(tree, type_table, type_ids_by_def_id, base, cache, visiting));
        let Some(base) = base else {
            certain = false;
            continue;
        };
        elements.extend(base);
        for name in &ext.break_names {
            elements.remove(name);
        }
    }
    for (name, component) in &class.components {
        match element_of(type_table, type_ids_by_def_id, component) {
            Some(element) => {
                elements.insert(name.clone(), element);
            }
            None => certain = false,
        }
    }
    visiting.pop();
    let interface = certain.then_some(elements);
    cache.insert(def_id, interface.clone());
    interface
}

/// The type and sizes of `component`, or `None` when either is uncertain.
fn element_of(
    type_table: &TypeTable,
    type_ids_by_def_id: &HashMap<DefId, TypeId>,
    component: &Component,
) -> Option<RecordElement> {
    if component.has_unapplied_redeclare
        || component.shape_is_modification
        || component.shape.len() != component.shape_expr.len()
    {
        return None;
    }
    let type_id = match component.type_def_id {
        Some(type_def_id) => *type_ids_by_def_id.get(&type_def_id)?,
        None => {
            let [only] = component.type_name.name.as_slice() else {
                return None;
            };
            let type_id = type_table.lookup(&only.text)?;
            matches!(type_table.get(type_id), Some(Type::Builtin(_))).then_some(type_id)?
        }
    };
    Some(RecordElement {
        type_id,
        shape: component.shape.clone(),
    })
}
