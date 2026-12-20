//! MLS §5.3: the elements of a nested class are not elements of the class
//! that encloses it. `Machine.Rules.from` is reached as `Rules.from`, so it
//! must not size `u.from`, the enclosing model's own scalar, when `Machine` is
//! a component. The equation `from = time` is one scalar equation, and the
//! model is balanced.

use rumoca_ir_ast as ast;

const SOURCE_NAME: &str = "nested-class-constant-scope.mo";
const SOURCE: &str = r#"
package N
  model Machine
    model Rules
      constant Integer from[3] = {1, 2, 3};
      Real y;
    equation
      y = sum(from);
    end Rules;
    Rules r;
    Real from;
  equation
    from = time;
  end Machine;

  model Plant
    Machine u;
  end Plant;

  model Plants
    Machine u[2];
  end Plants;
end N;
"#;

fn flatten(model: &str) -> (rumoca_ir_flat::Model, rumoca_core::SourceMap) {
    let stored = rumoca_phase_parse::parse_to_ast(SOURCE, SOURCE_NAME).expect("fixture parses");
    let mut tree = ast::ClassTree::from_parsed(stored);
    tree.source_map.add(SOURCE_NAME, SOURCE);
    let resolved =
        rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree)).expect("fixture resolves");
    let ast::InstancedTree { tree, mut overlay } =
        rumoca_phase_instantiate::instantiate(resolved, model).expect("fixture instantiates");
    rumoca_phase_typecheck::typecheck_instanced(&tree, &mut overlay, model)
        .expect("fixture typechecks");
    let flat = rumoca_phase_flatten::flatten_ref(&tree, &overlay, model).expect("fixture flattens");
    (flat, tree.source_map.clone())
}

fn assert_scalar_own_element(model: &str) {
    let (flat, source_map) = flatten(model);
    let total: usize = flat.equations.iter().map(|e| e.scalar_count).sum();
    // y = sum(from) and from = time, once per Machine instance.
    let machines = if model.ends_with("Plants") { 2 } else { 1 };
    assert_eq!(
        total,
        2 * machines,
        "a nested class's `from[3]` sized the enclosing `from`"
    );
    rumoca_phase_dae::to_dae(&flat, source_map).expect("the model is balanced");
}

#[test]
fn nested_class_constant_does_not_size_the_enclosing_component_element() {
    assert_scalar_own_element("N.Plant");
}

#[test]
fn nested_class_constant_does_not_size_elements_of_component_arrays() {
    assert_scalar_own_element("N.Plants");
}

#[test]
fn nested_class_constant_at_top_level_already_held() {
    assert_scalar_own_element("N.Machine");
}
