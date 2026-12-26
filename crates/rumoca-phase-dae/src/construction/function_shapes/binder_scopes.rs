//! Lexical binder scopes over one working copy of a shape environment.
//!
//! A structured equation family reads the model's shapes with its few loop
//! binders bound over them. Copying the whole environment for each family
//! costs the size of the model per family. [`BinderScopes`] copies it once;
//! a [`BinderScope`] then binds a family's binders in that copy and, when it
//! is dropped, puts back exactly what each binder's name held before.

use super::*;

/// One working copy of a model's shape environment, on which one lexical
/// scope at a time is opened.
pub(in crate::construction) struct BinderScopes {
    working: ShapeEnvironment,
}

impl BinderScopes {
    pub(in crate::construction) fn over(model: &ShapeEnvironment) -> Self {
        Self {
            working: model.clone(),
        }
    }

    /// Open a scope with nothing bound. The environment is the model's again
    /// when the scope is dropped.
    pub(in crate::construction) fn scope(&mut self) -> BinderScope<'_> {
        BinderScope {
            working: &mut self.working,
            shadowed: Vec::new(),
        }
    }
}

/// The model's shapes with this scope's binders bound over them.
pub(in crate::construction) struct BinderScope<'scopes> {
    working: &'scopes mut ShapeEnvironment,
    shadowed: Vec<Shadowed>,
}

impl BinderScope<'_> {
    pub(in crate::construction) fn shapes(&self) -> &ShapeEnvironment {
        self.working
    }

    /// Bind `name` as a scalar with no known bounds, as
    /// [`ShapeEnvironment::insert`] does with an empty shape.
    pub(in crate::construction) fn bind_scalar(&mut self, name: VarName) {
        self.shadow(&name);
        self.working.insert(name, Vec::new());
    }

    /// Bind `name` as [`ShapeEnvironment::bind_slice_binder`] does.
    pub(in crate::construction) fn bind_slice_binder(
        &mut self,
        name: VarName,
        lower: i64,
        upper: i64,
    ) {
        self.shadow(&name);
        self.working.bind_slice_binder(name, lower, upper);
    }

    fn shadow(&mut self, name: &VarName) {
        let shadowed = self.working.take_name(name);
        self.shadowed.push(shadowed);
    }
}

impl Drop for BinderScope<'_> {
    fn drop(&mut self) {
        while let Some(shadowed) = self.shadowed.pop() {
            self.working.put_back(shadowed);
        }
    }
}

/// What one name held in every table a binding of that name writes, taken
/// out before the binding.
struct Shadowed {
    name: VarName,
    shape: Option<FunctionValueShape>,
    extents: Option<Vec<i64>>,
    bounds: Option<IntegerInterval>,
    slice_binder: Option<(i64, i64)>,
    slice_constant: Option<(rumoca_core::Reference, i64)>,
    /// The proven value and its position among the proven values, whose order
    /// is observable.
    value: Option<(usize, EvalValue)>,
}

impl ShapeEnvironment {
    /// Remove `name` from every table [`Self::insert`],
    /// [`Self::bind_integer_bounds`] and [`Self::bind_slice_binder`] write.
    fn take_name(&mut self, name: &VarName) -> Shadowed {
        Shadowed {
            shape: self.shapes.remove(name),
            extents: self.dimension_extents.remove(name),
            bounds: self.integer_bounds.remove(name),
            slice_binder: self.slice_binders.remove(name),
            slice_constant: self.slice_constants.remove(name),
            value: self.values.take_parameter(name.as_str()),
            name: name.clone(),
        }
    }

    /// Undo a binding of `shadowed`'s name and every later change to it.
    fn put_back(&mut self, shadowed: Shadowed) {
        let Shadowed {
            name,
            shape,
            extents,
            bounds,
            slice_binder,
            slice_constant,
            value,
        } = shadowed;
        let current = self.take_name(&name);
        drop(current);
        if let Some(shape) = shape {
            self.shapes.insert(name.clone(), shape);
        }
        if let Some(extents) = extents {
            self.dimension_extents.insert(name.clone(), extents);
        }
        if let Some(bounds) = bounds {
            self.integer_bounds.insert(name.clone(), bounds);
        }
        if let Some(slice_binder) = slice_binder {
            self.slice_binders.insert(name.clone(), slice_binder);
        }
        if let Some(slice_constant) = slice_constant {
            self.slice_constants.insert(name.clone(), slice_constant);
        }
        if let Some((position, value)) = value {
            self.values
                .restore_parameter(position, name.to_string(), value);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn name(text: &str) -> VarName {
        VarName::new(text)
    }

    /// Everything a binding of one of `names` can change, in an order that
    /// does not depend on hash iteration.
    fn observed(environment: &ShapeEnvironment, names: &[&str]) -> Vec<String> {
        let mut seen = vec![format!(
            "values {:?}",
            environment.values.parameters.iter().collect::<Vec<_>>()
        )];
        seen.push(format!(
            "sizes {} {} {} {} {}",
            environment.shapes.len(),
            environment.dimension_extents.len(),
            environment.integer_bounds.len(),
            environment.slice_binders.len(),
            environment.slice_constants.len()
        ));
        for text in names {
            let name = name(text);
            seen.push(format!(
                "{text}: {:?} {:?} {:?} {:?} {:?}",
                environment.shapes.get(&name),
                environment.dimension_extents.get(&name),
                environment.integer_bounds.get(&name),
                environment.slice_binders.get(&name),
                environment.slice_constants.get(&name),
            ));
        }
        seen
    }

    fn model() -> ShapeEnvironment {
        let mut model = ShapeEnvironment::default();
        model.bind_scalar_value(name("a"), EvalValue::Integer(1));
        model.bind_scalar_value(name("n"), EvalValue::Integer(4));
        model.bind_scalar_value(name("z"), EvalValue::Integer(2));
        model.insert(name("k"), vec![3]);
        model.bind_slice_binder(name("m"), 1, 5);
        model.shapes.inherit_for_children();
        model.dimension_extents.inherit_for_children();
        model
    }

    const NAMES: [&str; 6] = ["a", "n", "z", "k", "m", "j"];

    #[test]
    fn a_dropped_scope_leaves_the_model_as_it_was() {
        let model = model();
        let before = observed(&model, &NAMES);
        let mut scopes = BinderScopes::over(&model);
        for bound in ["n", "k", "m", "j"] {
            let mut scope = scopes.scope();
            scope.bind_scalar(name(bound));
            scope.bind_slice_binder(name(bound), 2, 9);
            let shapes = scope.shapes();
            assert_eq!(shapes.slice_binder_bounds(&name(bound)), Some((2, 9)));
            assert!(shapes.values.parameters.get(bound).is_none(), "{bound}");
            assert_ne!(observed(shapes, &NAMES), before, "{bound}");
            drop(scope);
            assert_eq!(observed(&scopes.working, &NAMES), before, "{bound}");
        }
    }

    #[test]
    fn a_scope_restores_several_binders_and_a_name_bound_twice() {
        let model = model();
        let before = observed(&model, &NAMES);
        let mut scopes = BinderScopes::over(&model);
        let mut scope = scopes.scope();
        scope.bind_slice_binder(name("z"), 0, 1);
        scope.bind_slice_binder(name("a"), 0, 1);
        scope.bind_slice_binder(name("n"), 0, 1);
        scope.bind_slice_binder(name("a"), 3, 4);
        scope.bind_scalar(name("j"));
        assert_eq!(scope.shapes().slice_binder_bounds(&name("a")), Some((3, 4)));
        assert!(scope.shapes().values.parameters.is_empty());
        drop(scope);
        assert_eq!(observed(&scopes.working, &NAMES), before);
    }
}
