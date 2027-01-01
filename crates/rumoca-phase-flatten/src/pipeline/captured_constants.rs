//! Package constants whose bindings read a modified enclosing declaration.
//! Keep the resolved expression until the reading occurrence is known. The
//! ordinary constant substituter still owns expansion and cycle diagnostics.

use super::{Context, PackageBinding};
use crate::FlattenError;
use rumoca_core::{ClassType, DefId, Expression, Variability};
use rumoca_ir_ast as ast;
use rustc_hash::{FxHashMap, FxHashSet};

#[derive(Default)]
pub(crate) struct CapturedConstants {
    bindings: FxHashMap<DefId, Binding>,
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
    current: Option<DefId>,
    readers: FxHashMap<DefId, Vec<DefId>>,
}

impl ConstantReads {
    pub(crate) fn lexical(&mut self, input: DefId) {
        if let Some(reader) = self.current {
            self.readers.entry(input).or_default().push(reader);
        }
    }

    pub(crate) fn next<'a>(
        &mut self,
        classes: &'a ast::ClassDefIndex<'_>,
        visited: &mut FxHashSet<DefId>,
    ) -> Option<(DefId, &'a ast::Expression)> {
        while let Some(id) = self.pending.pop() {
            if visited.insert(id)
                && let Some(binding) = package_constant(classes, id)
            {
                self.current = Some(id);
                return Some(binding);
            }
        }
        None
    }

    pub(crate) fn finish(
        self,
        ctx: &Context,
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
        let mut bindings = FxHashMap::default();
        for (id, mut inputs) in reached {
            let Some((owner, expr)) = package_constant(classes, id) else {
                continue;
            };
            inputs.retain(|&input| classes.parent_def_id(input) != Some(owner));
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
        Ok(CapturedConstants { bindings })
    }
}

impl CapturedConstants {
    pub(crate) fn is_empty(&self) -> bool {
        self.bindings.is_empty()
    }

    pub(crate) fn inputs(&self, id: DefId) -> Option<&[DefId]> {
        Some(&self.bindings.get(&id)?.inputs)
    }
}

#[derive(Clone, Copy)]
pub(crate) struct PackageEnvironment<'a> {
    pub(crate) constants: &'a CapturedConstants,
    pub(crate) bindings: &'a [PackageBinding],
}

impl<'a> PackageEnvironment<'a> {
    /// Explicit arguments replace their own declarations, while a dependent
    /// binding sees each of the package selections in its lexical environment.
    pub(crate) fn value(
        &self,
        ctx: &'a Context,
        declaration: DefId,
    ) -> Option<(PackageBinding, &'a Expression)> {
        let selected = self.bindings.iter().find_map(|&binding| {
            let package = ctx.package_modifiers.get(&binding)?;
            if !package.contains(declaration) {
                return None;
            }
            let value = ctx
                .constant_values_by_scope
                .get(&(package.scope.clone(), declaration))?;
            Some((binding, value))
        });
        let Some(capture) = self.constants.bindings.get(&declaration) else {
            return selected;
        };
        if selected
            .is_some_and(|(binding, _)| ctx.package_modifiers[&binding].is_argument(declaration))
        {
            return selected;
        }
        self.bindings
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
