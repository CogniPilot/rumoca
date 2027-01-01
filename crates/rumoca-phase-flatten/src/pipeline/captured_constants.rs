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
    inherited: indexmap::IndexMap<DefId, indexmap::IndexMap<DefId, Expression>>,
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
        relative: impl Iterator<Item = DefId>,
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
            let Some((_, expr)) = package_constant(classes, id) else {
                continue;
            };
            inputs.remove(&id);
            if inputs.is_empty() {
                continue;
            }
            let mut inputs = inputs.into_iter().collect::<Vec<_>>();
            inputs.sort_unstable_by_key(DefId::index);
            let expr = crate::ast_lower::expression_from_ast_with_context(
                expr,
                crate::ast_lower::LoweringContext {
                    predefined_string_declaration: ctx.predefined_string_declaration,
                    predefined_intrinsics: ctx.predefined_intrinsics,
                    ..Default::default()
                },
            )?;
            bindings.insert(id, Binding { expr, inputs });
        }
        bindings.sort_unstable_by(|a, _, b, _| a.index().cmp(&b.index()));
        let mut captures = CapturedConstants {
            bindings,
            ..Default::default()
        };
        captures.resolve_calls(ctx, tree, classes, relative);
        Ok(captures)
    }
}

impl CapturedConstants {
    /// MLS §7.1: a binding inherited from a base calls the functions
    /// exposed by the derived package, even when its arguments depend
    /// only on an outer package. Resolve each exposure once, retaining
    /// the lexical arguments until we know which occurrence reads them.
    fn resolve_calls(
        &mut self,
        ctx: &Context,
        tree: &ast::ClassTree,
        classes: &ast::ClassDefIndex<'_>,
        relative: impl Iterator<Item = DefId>,
    ) {
        if self.bindings.is_empty() {
            return;
        }
        let mut by_owner = FxHashMap::<DefId, Vec<DefId>>::default();
        for &id in self.bindings.keys() {
            if let Some(owner) = classes.parent_def_id(id) {
                by_owner.entry(owner).or_default().push(id);
            }
        }
        let mut selected = ctx.selected_packages().chain(relative).collect::<Vec<_>>();
        selected.sort_unstable_by_key(DefId::index);
        selected.dedup();
        for package in selected {
            let Some(name) = classes.qualified_name(package) else {
                continue;
            };
            let inherited = super::type_alias_packages::package_bases(classes, package)
                .filter_map(|base| by_owner.get(&base))
                .flatten()
                .filter_map(|&id| {
                    let expr = crate::functions::expose_inherited_function_calls(
                        &self.bindings[&id].expr,
                        tree,
                        classes,
                        (name, package),
                    )?;
                    Some((id, expr))
                })
                .collect::<indexmap::IndexMap<_, _>>();
            if !inherited.is_empty() {
                self.inherited.insert(package, inherited);
            }
        }
        for (owner, ids) in by_owner {
            for id in ids {
                crate::functions::canonicalize_function_calls_in_expression_with_scope(
                    &mut self.bindings[&id].expr,
                    tree,
                    classes,
                    classes.qualified_name(owner),
                );
            }
        }
    }

    pub(crate) fn is_receiver(&self, ctx: &Context, binding: PackageBinding) -> bool {
        ctx.package_modifiers.contains_key(&binding)
            || self.inherited.contains_key(&binding.package(ctx))
    }

    pub(crate) fn expressions(&self) -> impl Iterator<Item = &Expression> {
        self.bindings
            .values()
            .map(|b| &b.expr)
            .chain(self.inherited.values().flat_map(|v| v.values()))
    }

    pub(crate) fn expressions_mut(&mut self) -> impl Iterator<Item = &mut Expression> {
        self.bindings
            .values_mut()
            .map(|b| &mut b.expr)
            .chain(self.inherited.values_mut().flat_map(|v| v.values_mut()))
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
        let expr = bindings
            .iter()
            .find_map(|b| self.inherited.get(&b.package(ctx))?.get(&declaration))
            .unwrap_or(&capture.expr);
        bindings
            .iter()
            .find_map(|&binding| {
                let package = ctx.package_modifiers.get(&binding)?;
                capture
                    .inputs
                    .iter()
                    .any(|&id| package.contains(id))
                    .then_some((binding, expr))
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
