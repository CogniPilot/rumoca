//! MLS 3.7 §12.4.2.1: a function argument names a function either by its
//! name, `apply(g, x)`, or by a partial application, `apply(function g(), x)`.
//! Both name the same declaration, so both must become the same Flat
//! function, under a name that tells two same-named local functions of
//! different classes apart. Rumoca's `DifferentialEquationTests` passes its
//! right-hand side both ways; as a component of `RumPakStd.Tests.All` the two
//! forms became two Flat functions and the argument was refused with EF016.

use rumoca_core::{CallResultId, Expression, ExpressionVisitor, Reference, Subscript};
use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;

const SOURCE_NAME: &str = "<function_name_arguments>";
const SOURCE: &str = r#"
package P
  partial function F
    input Real x;
    output Real y;
  end F;
  function apply
    input F f;
    input Real x;
    output Real y;
  algorithm
    y := f(x);
  end apply;
  model Suite
    function g
      extends F;
    algorithm
      y := 2 * x;
    end g;
    Real byName;
    Real byPartial;
  equation
    byName = apply(g, 1.0);
    byPartial = apply(function g(), 1.0);
  end Suite;
  model Wrap
    Suite s;
  end Wrap;
  model S1
    function g
      extends F;
    algorithm
      y := 10 * x;
    end g;
    Real r;
    Real plain;
  equation
    r = apply(function g(), 1.0);
    plain = g(1.0);
  end S1;
  model S2
    function g
      extends F;
    algorithm
      y := 20 * x;
    end g;
    Real r;
  equation
    r = apply(function g(), 1.0);
  end S2;
  model T1
    function g
      extends F;
    algorithm
      y := 10 * x;
    end g;
    Real r;
  equation
    r = apply(g, 1.0);
  end T1;
  model T2
    function g
      extends F;
    algorithm
      y := 20 * x;
    end g;
    Real r;
    Real plain;
  equation
    r = apply(g, 1.0);
    plain = g(1.0);
  end T2;
  model Pair
    S1 a;
    S2 b;
  end Pair;
  model NamePair
    T1 a;
    T2 b;
  end NamePair;
  model MixedPair
    S1 a;
    T2 b;
  end MixedPair;
  record R
    Real v;
  end R;
  function getv
    input R r;
    output Real y;
  algorithm
    y := r.v;
  end getv;
  model U
    R g(v = 3);
    Real y;
  equation
    y = getv(g);
  end U;
  model WrapU
    U u;
  end WrapU;
  model A1
    function g
      extends F;
    algorithm
      y := 10 * x;
    end g;
    Real r;
  algorithm
    r := apply(g, 1.0);
  end A1;
  model A2
    function g
      extends F;
    algorithm
      y := 20 * x;
    end g;
    Real r;
    Real plain;
  algorithm
    r := apply(g, 1.0);
    plain := g(1.0);
  end A2;
  model AlgorithmPair
    A1 a;
    A2 b;
  end AlgorithmPair;
end P;
"#;

fn flatten(model: &str) -> Result<flat::Model, String> {
    let stored = rumoca_phase_parse::parse_to_ast(SOURCE, SOURCE_NAME).expect("source parses");
    let mut tree = ast::ClassTree::from_parsed(stored);
    tree.source_map.add(SOURCE_NAME, SOURCE);
    let resolved =
        rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree)).expect("source resolves");
    let mut instanced =
        rumoca_phase_instantiate::instantiate(resolved, model).expect("source instantiates");
    rumoca_phase_typecheck::typecheck_instanced(&instanced.tree, &mut instanced.overlay, model)
        .expect("source typechecks");
    rumoca_phase_flatten::flatten_ref(&instanced.tree, &instanced.overlay, model)
        .map_err(|error| error.to_string())
}

/// The names of the Flat functions that are a local function `g` itself, not
/// a specialization of `apply` for one.
fn local_functions_g(flat: &flat::Model) -> Vec<String> {
    let mut names: Vec<String> = flat
        .functions
        .values()
        .map(|function| function.name.as_str().to_string())
        .filter(|name| name == "g" || name.ends_with(".g"))
        .collect();
    names.sort();
    names
}

/// The declarations of those functions, one per distinct `g`.
fn declarations_of_g(flat: &flat::Model) -> std::collections::BTreeSet<String> {
    flat.functions
        .values()
        .filter(|function| {
            let name = function.name.as_str();
            name == "g" || name.ends_with(".g")
        })
        .map(|function| format!("{:?}", function.def_id))
        .collect()
}

/// Every function a model's equations call and every variable they read.
#[derive(Default)]
struct Uses {
    calls: Vec<String>,
    reads: Vec<String>,
}

impl ExpressionVisitor for Uses {
    fn visit_function_call(&mut self, name: &Reference, args: &[Expression], constructor: bool) {
        self.calls.push(name.as_str().to_string());
        self.walk_function_call(name, args, constructor);
    }

    fn visit_var_ref(&mut self, name: &Reference, subscripts: &[Subscript]) {
        self.reads.push(name.as_str().to_string());
        self.walk_var_ref(name, subscripts);
    }

    fn visit_call_result(&mut self, _: CallResultId) {}
}

fn uses_of_equation_for(flat: &flat::Model, variable: &str) -> Uses {
    let mut uses = Uses::default();
    for (_, entry) in flat.call_results.iter() {
        uses.visit_expression(&entry.call);
    }
    let mut found = false;
    for equation in &flat.equations {
        let mut here = Uses::default();
        here.visit_expression(&equation.residual);
        if here.reads.iter().any(|read| read == variable) {
            found = true;
            uses.visit_expression(&equation.residual);
        }
    }
    assert!(found, "an equation reads {variable}");
    uses
}

#[test]
fn a_function_passed_by_name_and_by_partial_application_in_a_component_is_one_function() {
    let flat = flatten("P.Wrap").expect("both forms flatten in a component");
    assert_eq!(
        declarations_of_g(&flat).len(),
        1,
        "{:?}",
        local_functions_g(&flat)
    );
    assert_eq!(
        local_functions_g(&flat).len(),
        1,
        "{:?}",
        local_functions_g(&flat)
    );
}

#[test]
fn both_forms_at_top_level_are_one_function() {
    let flat = flatten("P.Suite").expect("both forms flatten at top level");
    assert_eq!(
        local_functions_g(&flat).len(),
        1,
        "{:?}",
        local_functions_g(&flat)
    );
}

/// Two classes each declare their own `g` (10·x and 20·x) and pass it by
/// partial application, by name, or one of each, beside a plain call `g(x)`,
/// in equations or in algorithms:
/// in every combination each declaration stays one Flat function of its own,
/// so neither component can call the other's. (The values are checked by
/// simulating the same models.)
#[test]
fn same_named_local_functions_of_two_components_stay_apart() {
    for model in ["P.Pair", "P.NamePair", "P.MixedPair", "P.AlgorithmPair"] {
        let flat = flatten(model).unwrap_or_else(|error| panic!("{model} flattens: {error}"));
        let names = local_functions_g(&flat);
        assert_eq!(declarations_of_g(&flat).len(), 2, "{model}: {names:?}");
        assert_eq!(names.len(), 2, "{model}: {names:?}");
    }
}

/// A component passed by name is still read through its own component.
#[test]
fn a_component_argument_in_a_component_keeps_its_prefix() {
    let flat = flatten("P.WrapU").expect("a record argument flattens in a component");
    let uses = uses_of_equation_for(&flat, "u.y");
    assert!(
        uses.reads.iter().any(|read| read.starts_with("u.g")),
        "u.y reads {:?}",
        uses.reads
    );
}
