//! The fields of every record constructor, in the constructor's own order.
//!
//! MLS §12.6: a record constructor takes its arguments in the order its own
//! record declares its fields. Where a record value of another type is passed
//! on, for example a derived record that declares a field before its
//! `extends` clause, the receiving record orders its fields differently, so
//! only the constructor's own record says which field a positional argument
//! belongs to.

use rumoca_core::{DefId, Expression, Function, FunctionInstanceId, Reference};
use std::collections::{HashMap, hash_map::Entry};

#[cfg(test)]
mod tests;

/// One field a constructor fills: its name and its default.
#[derive(Clone)]
pub(super) struct ConstructorField {
    pub(super) name: String,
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
}

impl ConstructorFields {
    pub(crate) fn collect<'a>(functions: impl IntoIterator<Item = &'a Function>) -> Self {
        let mut collected = Self::default();
        for function in functions {
            if function.is_constructor {
                collected.insert(function);
            }
        }
        collected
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
