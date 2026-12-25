//! MLS §5.4 and §7.3: a function reached through an `outer` element reads its
//! modifier's names from the matching `inner` instance, not from the class the
//! `outer` declaration names and not from an unrelated top-level element that
//! happens to share the outer's name, even one that selects function
//! modifications of its own.

use rumoca_ir_flat as flat;

const SOURCE_NAME: &str = "<outer_function_modifier>";
const SOURCE: &str = r#"
package P
  function base
    input Real r;
    input Real g = 0;
    output Real a;
  algorithm
    a := g * r;
  end base;
  model Field
    parameter Real g = 1;
    parameter Real n = 1;
    replaceable function acc = base(g = g * n);
  end Field;
  model Other
    parameter Real g = 100;
  end Other;
  model Body
    outer Field world;
    Real y;
  equation
    y = world.acc(1);
  end Body;
  model Rig
    inner Field world(g = 2, n = -1);
    Body body;
  end Rig;
  model Alone
    Rig sub;
  end Alone;
  model Shadowed
    inner Other world;
    Rig sub;
  end Shadowed;
  model Selecting
    parameter Real g = 100;
    replaceable function f = base(g = g);
  end Selecting;
  model SelectingShadowed
    inner Selecting world(redeclare function f = base(g = 7));
    Rig sub;
  end SelectingShadowed;
  model Deeper
    inner Other world;
    inner Field field;
    model Holder
      Rig sub;
    end Holder;
    Holder holder;
  end Deeper;
end P;
"#;

fn flatten(model: &str) -> flat::Model {
    let stored = rumoca_phase_parse::parse_to_ast(SOURCE, SOURCE_NAME).expect("source parses");
    let mut tree = rumoca_ir_ast::ClassTree::from_parsed(stored);
    tree.source_map.add(SOURCE_NAME, SOURCE);
    let resolved = rumoca_phase_resolve::resolve(rumoca_ir_ast::ParsedTree::new(tree))
        .expect("source resolves");
    let mut instanced =
        rumoca_phase_instantiate::instantiate(resolved, model).expect("source instantiates");
    rumoca_phase_typecheck::typecheck_instanced(&instanced.tree, &mut instanced.overlay, model)
        .expect("source typechecks");
    rumoca_phase_flatten::flatten_ref(&instanced.tree, &instanced.overlay, model)
        .expect("source flattens")
}

/// The variables the equation defining `target` reads, sorted, without `target`.
fn reads_of(flat: &flat::Model, target: &str) -> Vec<String> {
    let equation = flat
        .equations
        .iter()
        .find(|equation| {
            let mut refs = Vec::new();
            equation.residual.collect_var_refs(flat, &mut refs);
            refs.iter().any(|name| name.as_str() == target)
        })
        .unwrap_or_else(|| panic!("no equation reads {target}"));
    let mut refs = Vec::new();
    equation.residual.collect_var_refs(flat, &mut refs);
    let mut names: Vec<String> = refs
        .iter()
        .map(|name| name.as_str().to_string())
        .filter(|name| name != target)
        .collect();
    names.sort();
    names.dedup();
    names
}

#[test]
fn a_function_through_an_outer_reads_the_inner_modification() {
    let flat = flatten("P.Alone");
    assert_eq!(
        reads_of(&flat, "sub.body.y"),
        ["sub.world.g", "sub.world.n"]
    );
}

#[test]
fn a_top_level_element_of_the_same_name_does_not_capture_the_modifier() {
    let flat = flatten("P.Shadowed");
    assert_eq!(
        reads_of(&flat, "sub.body.y"),
        ["sub.world.g", "sub.world.n"]
    );
}

#[test]
fn the_nearest_inner_wins_below_an_enclosing_class() {
    let flat = flatten("P.Deeper");
    assert_eq!(
        reads_of(&flat, "holder.sub.body.y"),
        ["holder.sub.world.g", "holder.sub.world.n"]
    );
}

#[test]
fn a_top_level_element_that_selects_functions_does_not_capture_the_modifier() {
    let flat = flatten("P.SelectingShadowed");
    assert_eq!(
        reads_of(&flat, "sub.body.y"),
        ["sub.world.g", "sub.world.n"]
    );
}
