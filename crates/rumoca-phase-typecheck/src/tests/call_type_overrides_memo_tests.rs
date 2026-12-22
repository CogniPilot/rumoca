use super::*;
use crate::function_signatures::CallTypeOverridesMemo;
use rumoca_ir_ast::{ClassOverride, ClassOverrideMap};

fn def_id(tree: &ClassTree, name: &str) -> rumoca_core::DefId {
    tree.get_class_by_qualified_name(name)
        .and_then(|class| class.def_id)
        .unwrap_or_else(|| panic!("{name} resolves"))
}

fn overrides_to(tree: &ClassTree, alias: &str, target: &str) -> ClassOverrideMap {
    let mut overrides = ClassOverrideMap::default();
    let alias_def_id = def_id(tree, &format!("Lib.{alias}"));
    overrides.insert(
        alias_def_id,
        ClassOverride::new(alias, alias_def_id, def_id(tree, target), None),
    );
    overrides
}

#[test]
fn call_type_overrides_build_once_per_distinct_input() {
    let tree = resolve(parse(
        r#"
        package Media
            package Water
                type T = Real;
            end Water;
            package Air
                type T = Real;
            end Air;
        end Media;
        package Lib
            replaceable package Medium = Media.Water;
            model A
                Real x;
            end A;
            model B
                Real y;
            end B;
        end Lib;
    "#,
    ))
    .expect("resolve")
    .into_inner();
    let a = def_id(&tree, "Lib.A");
    let b = def_id(&tree, "Lib.B");
    let to_air = overrides_to(&tree, "Medium", "Media.Air");
    let to_water = overrides_to(&tree, "Medium", "Media.Water");
    let mut memo = CallTypeOverridesMemo::default();

    let first = memo.get(&tree, a, None);
    for _ in 0..3 {
        assert_eq!(memo.get(&tree, a, None), first);
    }
    for _ in 0..2 {
        memo.get(&tree, b, None);
    }
    let air = memo.get(&tree, a, Some(&to_air));
    for _ in 0..3 {
        assert_eq!(memo.get(&tree, a, Some(&to_air)), air);
    }
    memo.get(&tree, a, Some(&to_water));

    // (A, none), (B, none), (A, Medium → Air), (A, Medium → Water).
    assert_eq!(memo.built_count(), 4);
}
