//! Fixed member references under MLS §§6.3.1 and 6.4. An inherited member
//! can have the same terminal id through independent replaceable prefixes.

use super::InterfaceScope;
use rumoca_core::DefId;
use rumoca_ir_ast as ast;
use rustc_hash::FxHashSet;

pub(super) fn comparison(
    index: &ast::ClassDefIndex<'_>,
    replacement: (&ast::Name, DefId),
    required: (&ast::Name, DefId),
) -> Option<InterfaceScope> {
    // A terminal declaration alone cannot prove fixedness for a qualified
    // reference. Keep the public view for open declarations, but check the
    // additional exposure of an otherwise fixed member before choosing a view.
    let constraint = route(index, required)?;
    if matches!(constraint, Route::Open) {
        return Some(InterfaceScope::Public);
    }
    match (constraint, route(index, replacement)?) {
        (Route::Fixed, Route::Fixed) => Some(InterfaceScope::Inheritance),
        (Route::Linked(b), Route::Linked(a)) if a == b => Some(InterfaceScope::Public),
        _ => None,
    }
}

enum Route {
    Fixed,
    Open,
    Linked(Vec<DefId>),
}

/// Follow written prefixes and short definitions, including the right-hand
/// side of each alias. Record replaceable prefixes from outermost to innermost.
fn route(index: &ast::ClassDefIndex<'_>, (name, target): (&ast::Name, DefId)) -> Option<Route> {
    if !index.proves_transitively_non_replaceable_path([target]) {
        return Some(Route::Open);
    }
    let path = exposure(name, target);
    if path.is_empty() && short_base(index, target).is_none() {
        return Some(Route::Fixed);
    }

    let mut pending = vec![target];
    pending.extend(path.iter().rev().copied());
    let mut seen = FxHashSet::default();
    let mut links = Vec::new();
    while let Some(id) = pending.pop() {
        if !seen.insert(id) {
            continue;
        }
        if index.get(id)?.is_replaceable {
            links.push(id);
        } else if let Some(base) = short_base(index, id) {
            let next = base.base_def_id?;
            pending.push(next);
            pending.extend(exposure(&base.base_name, next).iter().rev().copied());
        }
    }
    if !links.is_empty() {
        return Some(Route::Linked(links));
    }
    index
        .proves_transitively_non_replaceable_path(seen)
        .then_some(Route::Fixed)
}

fn short_base<'tree>(index: &ast::ClassDefIndex<'tree>, id: DefId) -> Option<&'tree ast::Extend> {
    let class = index.get(id)?;
    match class.extends.as_slice() {
        [base] if class.end_name_token.is_none() => Some(base),
        _ => None,
    }
}

fn exposure(name: &ast::Name, target: DefId) -> &[DefId] {
    // An inherited redeclaration can change the target. A route for the
    // superseded declaration says nothing about its replacement.
    match name.resolved_path.split_last() {
        Some((&last, prefix)) if last == target => prefix,
        _ => &[],
    }
}
