use super::*;
use crate::function_bindings::CLOSURE_WALKS;

/// A Media-like package: several record constants of one owner, read by field
/// from that owner's constant bindings. Each owner's type closure is walked
/// once, however many of its constants are checked.
#[test]
fn an_owner_type_closure_is_walked_once_for_all_its_constants() {
    let source = r#"
        package Q
            record DataRecord
                String name;
                Real MM;
            end DataRecord;
            package SingleGasesData
                constant DataRecord H2O(name = "H2O", MM = 0.01801528);
                constant DataRecord Air(name = "Air", MM = 0.0289651159);
                constant DataRecord N2(name = "N2", MM = 0.0280134);
                constant DataRecord O2(name = "O2", MM = 0.0319988);
            end SingleGasesData;
            package Medium
                constant DataRecord steam = SingleGasesData.H2O;
                constant DataRecord dryair = SingleGasesData.Air;
                constant DataRecord nitrogen = SingleGasesData.N2;
                constant DataRecord oxygen = SingleGasesData.O2;
                constant Real MMX[4] = {steam.MM, dryair.MM, nitrogen.MM, oxygen.MM};
                constant Real k = steam.MM / dryair.MM;
            end Medium;
        end Q;
        model Test
            Real x = Q.Medium.MMX[2] + Q.Medium.k;
        end Test;
    "#;
    CLOSURE_WALKS.with(|walks| walks.borrow_mut().clear());
    let tree = resolve(parse(source)).expect("resolve").into_inner();
    let mut overlay = InstanceOverlay::new();
    let x = tree
        .get_class_by_qualified_name("Test")
        .and_then(|class| class.components.get("x"))
        .expect("Test.x")
        .clone();
    add_instanced_component(&mut overlay, "x", &x, true);
    typecheck_instanced(&tree, &mut overlay, "Test").expect("the members resolve");
    let walks = CLOSURE_WALKS.with(|walks| walks.borrow().clone());
    assert!(
        !walks.is_empty(),
        "the constant owners' closures are walked"
    );
    let unique = walks.iter().collect::<std::collections::HashSet<_>>();
    assert_eq!(
        unique.len(),
        walks.len(),
        "an owner walked twice: {walks:?}"
    );
}
