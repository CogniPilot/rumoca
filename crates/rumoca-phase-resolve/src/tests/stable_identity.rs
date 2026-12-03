//! SPEC_0001: a declaration's identity is derived from what it declares, so
//! it does not change when the source around it does.
use super::*;

const LOOPED: &str = "model Scopes Real x[3]; equation \
     for i in 1:3 loop x[i]=i; end for; \
     for i in 1:3 loop x[i]=x[i]; end for; end Scopes;";

/// The identities `Scopes` declares: the class, its component `x`, and its two
/// loop iterators in order.
fn declared(source: &str) -> (DefId, DefId, Vec<rumoca_core::IndexBinderProvenance>) {
    let tree = resolve_tree_source(source).into_inner();
    let class = &tree.definitions.classes["Scopes"];
    let iterators = class
        .equations
        .iter()
        .map(|equation| {
            let ast::Equation::For { indices, .. } = equation else {
                panic!("the fixture's equations are loops");
            };
            indices[0].binder.expect("a resolved iterator")
        })
        .collect();
    (
        class.def_id.expect("a resolved class"),
        class.components["x"].def_id.expect("a resolved component"),
        iterators,
    )
}

/// A class above `Scopes` moves every byte offset in it and adds declarations
/// ahead of it: nothing `Scopes` declares changes identity.
#[test]
fn a_declaration_keeps_its_identity_when_the_source_above_it_grows() {
    let alone = declared(LOOPED);
    let below = declared(&format!(
        "model Above Real q; Real r; equation for k in 1:2 loop q=r; end for; end Above;\n\n{LOOPED}"
    ));
    assert_eq!(alone, below);
}

/// Two iterators of one name in one class are different declarations.
#[test]
fn two_iterators_of_one_name_in_a_class_have_different_identities() {
    let (class, component, iterators) = declared(LOOPED);
    assert_eq!(iterators.len(), 2);
    assert_ne!(iterators[0], iterators[1]);
    for iterator in iterators {
        let rumoca_core::IndexBinderProvenance::Source(id) = iterator else {
            panic!("a source iterator");
        };
        assert!(id != class && id != component && id != DefId::default());
    }
}

/// No declaration has the unset identity, and a user declaration is not a
/// builtin whatever its identity's value.
#[test]
fn no_declaration_is_unset_and_builtins_are_known_by_membership() {
    let tree = resolve_tree_source(LOOPED).into_inner();
    assert!(tree.def_map.keys().all(|id| *id != DefId::default()));
    let resolver = Resolver::new();
    let real = resolver.name_to_def["Real"];
    assert!(resolver.is_builtin(real));
    let scopes = tree.definitions.classes["Scopes"].def_id.unwrap();
    assert!(!resolver.is_builtin(scopes));
}

/// The `ER140` messages from resolving `source` when `held` already belongs
/// to another declaration.
fn collisions_when_held(source: &str, held: DefId) -> Vec<String> {
    let mut tree = parsed_tree_from_source(source).into_inner();
    let mut resolver = Resolver::new();
    resolver.identities.hold(held);
    resolver.resolve(&mut tree);
    resolver
        .diagnostics
        .iter()
        .filter(|diagnostic| diagnostic.code.as_deref() == Some("ER140"))
        .map(|diagnostic| diagnostic.message.clone())
        .collect()
}

/// A hash collision cannot be built from source, so the identity is held
/// beforehand: the declaration that then hashes to it fails the resolve. That
/// holds for a class, and for an iterator, which is minted after registration.
#[test]
fn a_declaration_whose_identity_is_taken_fails_the_resolve() {
    let (class, _, iterators) = declared(LOOPED);
    let rumoca_core::IndexBinderProvenance::Source(iterator) = iterators[1] else {
        panic!("a source iterator");
    };
    // No loop follows the class here: its own mint must refuse it.
    let of_class = collisions_when_held("model Scopes Real x; end Scopes;", class);
    assert_eq!(of_class.len(), 1, "{of_class:?}");
    assert!(of_class[0].contains("`Scopes`"), "{of_class:?}");
    let of_iterator = collisions_when_held(LOOPED, iterator);
    assert_eq!(of_iterator.len(), 1, "{of_iterator:?}");
    assert!(of_iterator[0].contains("iterator `i`"), "{of_iterator:?}");
}

const SHORT: &str = "model Base parameter Real a[3]; end Base; \
     model Short = Base(a = {i for i in 1:3});";

/// The identity of the iterator in `class`'s modifier of `a`.
fn modifier_iterator(source: &str, class: &str) -> rumoca_core::IndexBinderProvenance {
    let tree = resolve_tree_source(source).into_inner();
    let modification = &tree.definitions.classes[class].extends[0].modifications[0];
    let ast::Expression::Modification { value, .. } = &modification.expr else {
        panic!("the fixture modifies `a`: {:?}", modification.expr);
    };
    let ast::Expression::ArrayComprehension { indices, .. } = value.as_ref() else {
        panic!("the modifier is an array constructor: {value:?}");
    };
    indices[0].binder.expect("a resolved iterator")
}

/// The modifier of a top-level short class is read outside the class
/// (MLS §4.6.1), where there is no class: its iterator still belongs to the
/// short class, so another short class above it does not renumber it.
#[test]
fn a_short_class_modifier_iterator_belongs_to_the_short_class() {
    let alone = modifier_iterator(SHORT, "Short");
    let with_another = format!("{SHORT} model Other = Base(a = {{i for i in 1:3}});");
    let above = format!("model Above = Base(a = {{i for i in 1:3}}); {SHORT}");
    assert_eq!(modifier_iterator(&above, "Short"), alone);
    assert_eq!(modifier_iterator(&with_another, "Short"), alone);
    assert_ne!(modifier_iterator(&with_another, "Other"), alone);
}
