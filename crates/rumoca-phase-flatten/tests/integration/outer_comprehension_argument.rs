//! MLS §5.4 and §10.4.1: an array comprehension whose body passes an `outer`
//! element's array to a function reads the matching `inner` element, as the
//! same call outside a comprehension does.

use rumoca_ir_flat as flat;

const SOURCE_NAME: &str = "<outer_comprehension_argument>";
const SOURCE: &str = r#"
package P
  partial function VectorField
    input Real r[3]; input Real t; input Real data[:]; output Real v[3];
  end VectorField;
  function NoAir extends VectorField; algorithm assert(false, "no air"); v := zeros(3); end NoAir;
  model World
    parameter Integer nData = 0;
    Real data[nData];
  end World;
  model EarthWorld
    extends World;
    replaceable function air = NoAir constrainedby VectorField;
  end EarthWorld;
  model Windy
    extends EarthWorld(nData = 3, redeclare function air = wind);
    function wind extends VectorField; algorithm v := data[1:3]; end wind;
  equation
    data = {1, 2, 3};
  end Windy;
  partial model Base
    outer EarthWorld world;
    parameter Integer nSites = 1;
    Real sites[nSites, 3];
  end Base;
  model Kite
    extends Base(final nSites = 2);
    Real air[nSites, 3] = {world.air(sites[i, :], time, world.data) for i in 1:nSites};
  equation
    sites = {{0, 0, 1}, {0, 0, 2}};
  end Kite;
  model Sky
    inner Windy world;
    Kite kite;
  end Sky;
  model EquationKite
    extends Base(final nSites = 2);
    Real air[nSites, 3];
  equation
    sites = {{0, 0, 1}, {0, 0, 2}};
    air = {world.air(sites[i, :], time, world.data) for i in 1:nSites};
  end EquationKite;
  model EquationSky
    inner Windy world;
    EquationKite kite;
  end EquationSky;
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

#[test]
fn a_comprehension_passing_an_outer_array_to_a_function_reads_the_inner() {
    let flat = flatten("P.Sky");
    let binding = flat
        .variables
        .get(&rumoca_core::VarName::new("kite.air"))
        .and_then(|var| var.binding.as_ref())
        .expect("kite.air keeps its binding");
    let mut refs = Vec::new();
    binding.collect_var_refs(&flat, &mut refs);
    let refs: Vec<String> = refs.iter().map(|name| name.as_str().to_string()).collect();
    assert!(
        refs.iter().any(|name| name.starts_with("world.data")),
        "the binding reads the inner's data: {refs:?}"
    );
    assert!(
        !refs.iter().any(|name| name.starts_with("kite.world")),
        "no reference is left on the outer's own path: {refs:?}"
    );
}

/// The same comprehension as an equation rather than a binding: equations are
/// redirected after every equation is lowered, so it reads the inner as well.
#[test]
fn a_comprehension_equation_passing_an_outer_array_to_a_function_reads_the_inner() {
    let flat = flatten("P.EquationSky");
    let mut refs = Vec::new();
    for equation in &flat.equations {
        equation.residual.collect_var_refs(&flat, &mut refs);
    }
    let refs: Vec<String> = refs.iter().map(|name| name.as_str().to_string()).collect();
    assert!(
        refs.iter().any(|name| name.starts_with("world.data")),
        "an equation reads the inner's data: {refs:?}"
    );
    assert!(
        !refs.iter().any(|name| name.starts_with("kite.world")),
        "no reference is left on the outer's own path: {refs:?}"
    );
}
