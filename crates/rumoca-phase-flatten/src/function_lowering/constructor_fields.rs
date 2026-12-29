//! The fields of every record constructor, in the constructor's own order.
//!
//! MLS §12.6: a record constructor takes its arguments in the order its own
//! record declares its fields. Where a record value of another type is passed
//! on, for example a derived record that declares a field before its
//! `extends` clause, the receiving record orders its fields differently, so
//! only the constructor's own record says which field a positional argument
//! belongs to.
//!
//! The table also knows the record each function returns, so a call result
//! of another record class passes each field with the identity its own record
//! gives it (MLS §12.4.1: the argument's elements are matched by name).

use rumoca_core::{ClassType, DefId, Expression, Function, FunctionInstanceId, Reference};
use std::collections::{HashMap, hash_map::Entry};

#[cfg(test)]
mod tests;

/// One field a constructor fills: its name, its declaration and its default.
#[derive(Clone)]
pub(super) struct ConstructorField {
    pub(super) name: String,
    pub(super) def_id: Option<DefId>,
    pub(super) default: Option<Expression>,
}

/// The constructors of a model's function table by exact identity.
#[derive(Default)]
pub(crate) struct ConstructorFields {
    layouts: Vec<Vec<ConstructorField>>,
    by_instance: HashMap<FunctionInstanceId, usize>,
    by_declaration: HashMap<(DefId, String), usize>,
    /// What all constructors of one record declaration agree on.
    by_def: HashMap<DefId, Vec<ConstructorField>>,
    /// Only compiler-generated calls without a source identity use the name.
    by_name: HashMap<String, usize>,
    /// The record declaration each function returns as its first output.
    result_by_instance: HashMap<FunctionInstanceId, DefId>,
    /// The same by name, `None` where two functions of the name disagree.
    result_by_name: HashMap<String, Option<DefId>>,
}

impl ConstructorFields {
    pub(crate) fn collect<'a>(functions: impl IntoIterator<Item = &'a Function>) -> Self {
        let mut collected = Self::default();
        for function in functions {
            if function.is_constructor {
                collected.insert(function);
            }
            collected.insert_result(function);
        }
        collected
    }

    fn insert_result(&mut self, function: &Function) {
        let Some(record) = function
            .outputs
            .first()
            .filter(|output| output.type_class == Some(ClassType::Record))
            .and_then(|output| output.type_def_id)
        else {
            return;
        };
        if let Some(instance_id) = function.instance_id {
            self.result_by_instance.insert(instance_id, record);
        }
        self.result_by_name
            .entry(function.name.as_str().to_string())
            .and_modify(|known| *known = known.filter(|known| *known == record))
            .or_insert(Some(record));
    }

    /// The identity of the field `field` in the record that `call` returns:
    /// `None` when the table does not know that record, `Some(None)` when the
    /// record has no field of the name.
    pub(super) fn result_field(&self, call: &Reference, field: &str) -> Option<Option<DefId>> {
        let record = match call
            .resolved_function()
            .and_then(|resolved| self.result_by_instance.get(&resolved.instance_id))
        {
            Some(record) => *record,
            None => (*self.result_by_name.get(call.as_str())?)?,
        };
        let fields = self.by_def.get(&record)?;
        Some(
            fields
                .iter()
                .find(|known| known.name == field)
                .and_then(|known| known.def_id),
        )
    }

    fn insert(&mut self, constructor: &Function) {
        let index = self.layouts.len();
        let name = constructor.name.as_str().to_string();
        let fields = constructor_fields(constructor);
        if let Some(instance_id) = constructor.instance_id {
            self.by_instance.insert(instance_id, index);
        }
        if let Some(def_id) = constructor.def_id {
            self.by_declaration.insert((def_id, name.clone()), index);
            match self.by_def.entry(def_id) {
                Entry::Vacant(entry) => {
                    entry.insert(fields.clone());
                }
                Entry::Occupied(mut entry) => keep_common(entry.get_mut(), &fields),
            }
        }
        self.by_name.insert(name, index);
        self.layouts.push(fields);
    }

    /// The fields the called constructor fills, `None` when the function
    /// table holds no constructor with the reference's identity.
    pub(super) fn of(&self, constructor: &Reference) -> Option<&[ConstructorField]> {
        if let Some(index) = constructor
            .resolved_function()
            .and_then(|resolved| self.by_instance.get(&resolved.instance_id))
        {
            return Some(&self.layouts[*index]);
        }
        let Some(def_id) = constructor.target_def_id() else {
            let index = self.by_name.get(constructor.as_str())?;
            return Some(&self.layouts[*index]);
        };
        let declaration = (def_id, constructor.as_str().to_string());
        match self.by_declaration.get(&declaration) {
            Some(index) => Some(&self.layouts[*index]),
            None => self.by_def.get(&def_id).map(Vec::as_slice),
        }
    }
}

fn constructor_fields(constructor: &Function) -> Vec<ConstructorField> {
    constructor
        .inputs
        .iter()
        .map(|input| ConstructorField {
            name: input.name.clone(),
            def_id: input.def_id,
            default: input.default.clone(),
        })
        .collect()
}

/// Two instances of one record may set different defaults. A call that names
/// neither instance then has no default to take, and the omitted field is
/// reported.
fn keep_common(common: &mut [ConstructorField], fields: &[ConstructorField]) {
    for field in common {
        let same = fields
            .iter()
            .any(|other| other.name == field.name && other.default == field.default);
        if !same {
            field.default = None;
        }
    }
}
