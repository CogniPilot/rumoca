//! Package constants and functions form a single lexical dependency graph.
//! Retain each affected expression until the exact occurrence selecting
//! its inputs is known. Explicit arguments override the original binding.

use super::{Context, PackageBinding};
use crate::FlattenError;
use rumoca_core::{ClassType, DefId, Expression, Variability};
use rumoca_ir_ast as ast;
use rustc_hash::{FxHashMap, FxHashSet};

#[derive(Default)]
pub(crate) struct CapturedConstants {
    bindings: indexmap::IndexMap<DefId, Binding>,
}

struct Binding {
    expr: Expression,
    inputs: Vec<DefId>,
}

/// The same source visitor records lexical selections in the model, in
/// functions and in constant bindings. Each referenced declaration needs
/// one visit, even when several occurrences specialize it differently.
#[derive(Default)]
pub(crate) struct ConstantReads {
    pub(crate) pending: Vec<DefId>,
    pub(crate) current: Option<DefId>,
    readers: FxHashMap<DefId, Vec<DefId>>,
}

impl ConstantReads {
    pub(crate) fn record(&mut self, input: DefId) {
        self.pending.push(input);
        if let Some(reader) = self.current {
            self.readers.entry(input).or_default().push(reader);
        }
    }

    pub(crate) fn binding<'a>(
        &mut self,
        classes: &'a ast::ClassDefIndex<'_>,
        id: DefId,
    ) -> Option<(DefId, &'a ast::Expression)> {
        let binding = package_constant(classes, id)?;
        self.current = Some(id);
        Some(binding)
    }

    pub(crate) fn finish(
        self,
        ctx: &Context,
        tree: &ast::ClassTree,
        classes: &ast::ClassDefIndex<'_>,
        modified: &FxHashSet<DefId>,
    ) -> Result<CapturedConstants, FlattenError> {
        // Propagate each modified input once along the reverse edges. A
        // sibling binding can itself depend on an enclosing selection.
        let mut pending = modified.iter().map(|&id| (id, id)).collect::<Vec<_>>();
        let mut reached = FxHashMap::<DefId, FxHashSet<DefId>>::default();
        while let Some((id, root)) = pending.pop() {
            if reached.entry(id).or_default().insert(root)
                && let Some(uses) = self.readers.get(&id)
            {
                pending.extend(uses.iter().map(|&user| (user, root)));
            }
        }
        let mut bindings = indexmap::IndexMap::new();
        for (id, mut inputs) in reached {
            let Some((owner, expr)) = package_constant(classes, id) else {
                continue;
            };
            inputs.remove(&id);
            if inputs.is_empty() {
                continue;
            }
            let mut inputs = inputs.into_iter().collect::<Vec<_>>();
            inputs.sort_unstable_by_key(DefId::index);
            let mut expr = crate::ast_lower::expression_from_ast_with_context(
                expr,
                crate::ast_lower::LoweringContext {
                    predefined_string_declaration: ctx.predefined_string_declaration,
                    predefined_intrinsics: ctx.predefined_intrinsics,
                    ..Default::default()
                },
            )?;
            crate::functions::canonicalize_function_calls_in_expression_with_scope(
                &mut expr,
                tree,
                classes,
                classes.qualified_name(owner),
            );
            bindings.insert(id, Binding { expr, inputs });
        }
        bindings.sort_unstable_by(|a, _, b, _| a.index().cmp(&b.index()));
        Ok(CapturedConstants { bindings })
    }
}

impl CapturedConstants {
    pub(crate) fn expressions(&self) -> impl Iterator<Item = &Expression> {
        self.bindings.values().map(|b| &b.expr)
    }

    pub(crate) fn expressions_mut(&mut self) -> impl Iterator<Item = &mut Expression> {
        self.bindings.values_mut().map(|b| &mut b.expr)
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.bindings.is_empty()
    }

    pub(crate) fn inputs(&self, id: DefId) -> Option<&[DefId]> {
        Some(&self.bindings.get(&id)?.inputs)
    }

    /// Explicit arguments replace their own declarations, while a dependent
    /// binding sees each of the package selections in its lexical environment.
    pub(crate) fn value<'a>(
        &'a self,
        ctx: &'a Context,
        bindings: &[PackageBinding],
        declaration: DefId,
    ) -> Option<(PackageBinding, &'a Expression)> {
        let selected = bindings.iter().find_map(|&binding| {
            let package = ctx.package_modifiers.get(&binding)?;
            if !package.contains(declaration) {
                return None;
            }
            let value = ctx
                .constant_values_by_scope
                .get(&(package.scope.clone(), declaration))?;
            Some((binding, value))
        });
        let Some(capture) = self.bindings.get(&declaration) else {
            return selected;
        };
        if selected
            .is_some_and(|(binding, _)| ctx.package_modifiers[&binding].is_argument(declaration))
        {
            return selected;
        }
        bindings
            .iter()
            .find_map(|&binding| {
                let package = ctx.package_modifiers.get(&binding)?;
                capture
                    .inputs
                    .iter()
                    .any(|&id| package.contains(id))
                    .then_some((binding, &capture.expr))
            })
            .or(selected)
    }
}

fn package_constant<'a>(
    classes: &'a ast::ClassDefIndex<'_>,
    id: DefId,
) -> Option<(DefId, &'a ast::Expression)> {
    let owner = classes.parent_def_id(id)?;
    let package = classes.get(owner)?;
    if package.class_type != ClassType::Package {
        return None;
    }
    let name = classes.local_name(id)?;
    let component = package.components.get(name)?;
    if !matches!(component.variability, Variability::Constant(_)) {
        return None;
    }
    Some((owner, component.binding.as_ref()?))
}
