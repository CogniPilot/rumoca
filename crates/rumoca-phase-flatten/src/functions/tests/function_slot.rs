use super::*;

#[test]
fn short_function_redeclare_selects_own_callee() {
    const SOURCE: &str = r#"
package Choices
  function original
    input Real x;
    output Real y;
  algorithm
    y := x + 1;
  end original;
  function alternate
    input Real x;
    output Real y;
  algorithm
    y := x + 2;
  end alternate;
  function base
    replaceable function linearSolve = Choices.original;
    input Real x;
    output Real y, z;
  algorithm
    y := linearSolve(x);
    z := x;
  end base;
  function selected = Choices.base(redeclare function linearSolve = Choices.alternate);
  function higher
    replaceable function nested = Choices.base;
    input Real x;
    output Real y;
  algorithm
    y := nested(x);
  end higher;
  function rebound = Choices.higher(redeclare function nested = Choices.selected);
  function pair
    replaceable function nested = Choices.base;
    input Real x;
    output Real y, z;
  algorithm
    (y,z) := nested(x);
  end pair;
  function both = Choices.pair(redeclare function nested = Choices.selected);
  model Test
    Real y, z, w, a, b;
  equation
    y = selected(time);
    z = base(time);
    w = rebound(time);
    (a,b) = both(time);
  end Test;
end Choices;
"#;
    let model = "Choices.Test";
    let resolved = resolve_test_source(SOURCE, "Choices.mo");
    let ast::InstancedTree { tree, mut overlay } =
        rumoca_phase_instantiate::instantiate(resolved, model).expect("fixture should instantiate");
    rumoca_phase_typecheck::typecheck_instanced(&tree, &mut overlay, model)
        .expect("fixture should typecheck");
    let flat = crate::flatten_ref(&tree, &overlay, model).expect("fixture should flatten");
    let selected = |function: &str| {
        let body = &flat.functions[&rumoca_core::VarName::new(function)].body;
        let name = match &body[0] {
            rumoca_core::Statement::Assignment {
                value: rumoca_core::Expression::FunctionCall { name, .. },
                ..
            } => name,
            rumoca_core::Statement::FunctionCall { comp, .. } => comp,
            _ => panic!("expected first statement in {function} to call a function: {body:?}"),
        };
        assert_eq!(
            name.component_ref().unwrap().to_var_name(),
            *name.var_name()
        );
        tree.def_map[&name.target_def_id().unwrap()].as_str()
    };
    assert_eq!(selected("selected"), "Choices.alternate");
    assert_eq!(selected("base"), "Choices.original");
    assert_eq!(selected("rebound"), "Choices.selected");
    assert_eq!(selected("both"), "Choices.selected");
}
