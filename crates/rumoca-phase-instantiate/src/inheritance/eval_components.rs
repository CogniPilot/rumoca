//! Effective components kept for evaluation during one instantiation.
use std::cell::RefCell;
use std::collections::HashMap;

use rumoca_core::DefId;
use rumoca_eval_ast::eval_instantiate::ClassComponents;
use rumoca_ir_ast as ast;

use super::get_effective_components;

thread_local! {
    /// The effective components already resolved for evaluation in the tree
    /// the innermost [`with_eval_components`] call borrows.
    static EVAL_COMPONENTS: RefCell<Option<EvalComponents>> = const { RefCell::new(None) };
}

/// Effective components resolved for evaluation, by class, in one tree.
struct EvalComponents {
    /// The tree the classes belong to. Compared, never read: the call that
    /// installed this borrows the tree for as long as it stays installed.
    tree: *const ast::ClassTree,
    classes: HashMap<DefId, ClassComponents>,
}

/// Run `action` with the effective components that evaluation resolves in
/// `tree` kept, so each class of the tree is resolved once.
///
/// Evaluating one component reference through a record's defaults asks for
/// the record class's effective components (MLS §7.1), and a large model asks
/// for the same few classes at every component. `tree` is borrowed for the
/// whole call, so a kept answer cannot outlive the definitions it was
/// resolved from.
pub(crate) fn with_eval_components<T>(tree: &ast::ClassTree, action: impl FnOnce() -> T) -> T {
    struct Restore(Option<EvalComponents>);
    impl Drop for Restore {
        fn drop(&mut self) {
            EVAL_COMPONENTS.with(|kept| *kept.borrow_mut() = self.0.take());
        }
    }
    let _restore = Restore(EVAL_COMPONENTS.with(|kept| {
        kept.borrow_mut().replace(EvalComponents {
            tree,
            classes: HashMap::new(),
        })
    }));
    action()
}

/// The identifier `class` is kept under: it has one only when it is the
/// tree's own definition of that identifier. A class value that merely
/// carries an identifier (a modified copy) is resolved every time.
fn kept_class_id(tree: &ast::ClassTree, class: &ast::ClassDef) -> Option<DefId> {
    let id = class.def_id?;
    std::ptr::eq(tree.get_class_by_def_id(id)?, class).then_some(id)
}

/// Callback for resolving effective components.
/// Suitable for use as `InstantiateEvalCtx::resolve_class_components`.
pub fn resolve_effective_components_for_eval(
    tree: &ast::ClassTree,
    class: &ast::ClassDef,
) -> ClassComponents {
    let id = kept_class_id(tree, class);
    let kept = id.and_then(|id| {
        EVAL_COMPONENTS.with(|kept| {
            let kept = kept.borrow();
            let kept = kept.as_ref().filter(|kept| std::ptr::eq(kept.tree, tree))?;
            kept.classes.get(&id).cloned()
        })
    });
    if let Some(components) = kept {
        return components;
    }
    // Resolved outside the borrow: resolving one class may evaluate another.
    let components = ClassComponents::new(
        get_effective_components(tree, class)
            .expect("inheritance must be validated before resolving components for eval"),
    );
    if let Some(id) = id {
        EVAL_COMPONENTS.with(|kept| {
            if let Some(kept) = kept
                .borrow_mut()
                .as_mut()
                .filter(|kept| std::ptr::eq(kept.tree, tree))
            {
                kept.classes.insert(id, components.clone());
            }
        });
    }
    components
}
