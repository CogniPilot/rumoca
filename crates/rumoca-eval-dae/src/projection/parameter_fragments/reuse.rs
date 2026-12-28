//! Complete parameter-relative fragments, shared only within one immutable DAE.
use crate::projection::HashMap;
use std::{rc::Rc, sync::Arc};

use crate::projection::{
    FieldPath, FunctionParameterDependency, IntegerBinding, domain_context::Context,
};

use super::Fragment;

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(in crate::projection) struct Key {
    pub(in crate::projection) activation: crate::projection::Activation,
    pub(in crate::projection) function: u32,
    pub(in crate::projection) integer_profile: Arc<[IntegerBinding]>,
    pub(in crate::projection) expression: u32,
    pub(in crate::projection) field: Option<FieldPath>,
    pub(in crate::projection) scalar: usize,
    pub(in crate::projection) parent: Arc<Context>,
}

#[derive(Default)]
pub(in crate::projection) struct Cache {
    values: HashMap<Key, Rc<Fragment>>,
    retained_charge: usize,
}

impl Cache {
    pub(in crate::projection) fn get(&self, key: &Key) -> Option<Rc<Fragment>> {
        self.values.get(key).map(Rc::clone)
    }

    pub(in crate::projection) fn insert(&mut self, key: Key, values: Rc<Fragment>) {
        // A performance cache cannot require unbounded retention as function
        // output cardinality grows. Reaching the cap keeps the original exact
        // uncached walk; it changes neither dependencies nor failure behavior.
        let charge = values
            .dependencies
            .len()
            .saturating_mul(std::mem::size_of::<FunctionParameterDependency>())
            .saturating_add(std::mem::size_of_val(values.reads.as_ref()))
            .saturating_add(std::mem::size_of_val(key.integer_profile.as_ref()))
            .saturating_add(2 * std::mem::size_of::<Key>() + 64);
        if self.values.len() < 65_536
            && self.retained_charge.saturating_add(charge) <= 64 * 1024 * 1024
        {
            self.values.insert(key, values);
            self.retained_charge += charge;
        }
    }
}
