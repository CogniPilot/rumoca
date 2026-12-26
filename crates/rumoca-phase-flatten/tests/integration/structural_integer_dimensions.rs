//! Regression coverage for structural `Integer` parameters used as array
//! dimensions (MLS §4.5, §12.4.1).
//!
//! `Context::eval_component_dim_subscript` rejects a component whose declared
//! dimension expression cannot be folded to an integer, and reports it as
//! `EF010 unresolved component dimension`. The dimension therefore has to be
//! reachable through `Context::parameter_values`, which is seeded from the
//! instance overlay produced by the instantiate phase.
//!
//! The MSL shapes that exercise this are `Modelica.Blocks.Interfaces.MO` and
//! its subclasses: `nout` is declared in the base class, bound by a *final
//! modification on the extends clause* of the derived class, and the binding
//! calls `size()` on arrays that an *enclosing* component modifies. Every step
//! in that chain has to survive instantiation for the flatten phase to size
//! `y[nout]`.
//!
//! Twelve MSL models (`Modelica.Fluid.Examples.ControlledTankSystem.Controlled\
//! Tanks`, `Modelica.Blocks.Examples.Interaction1`, the
//! `Modelica.Clocked.Examples.CascadeControlledDrive.*` family,
//! `Modelica.Mechanics.MultiBody.Examples.Systems.RobotR3.*`, ...) regressed to
//! `EF010 ... : nout` when this propagation broke, so the two shapes below are
//! kept as a permanent guard.

use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;

/// Parse, resolve, instantiate and flatten `source`, returning the flat model.
fn flatten_source(source: &str, model: &str) -> flat::Model {
    let file_name = "<structural_integer_dimensions>";
    let stored = rumoca_phase_parse::parse_to_ast(source, file_name).expect("source parses");
    let mut tree = ast::ClassTree::from_parsed(stored);
    tree.source_map.add(file_name, source);
    let resolved =
        rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree)).expect("source resolves");
    let instanced =
        rumoca_phase_instantiate::instantiate(resolved, model).expect("model instantiates");
    let ast::InstancedTree { tree, mut overlay } = instanced;
    rumoca_phase_typecheck::typecheck_instanced(&tree, &mut overlay, model)
        .expect("instanced model typechecks");
    // `flatten_ref` (not `flatten`) is the entry the driver uses: it carries the
    // simulated root name, which enclosing-class constant injection needs.
    rumoca_phase_flatten::flatten_ref(&tree, &overlay, model).expect("model flattens")
}

/// Resolved dimensions of the flat variable named `name`.
fn dims_of(model: &flat::Model, name: &str) -> Vec<i64> {
    model
        .variables
        .iter()
        .find(|(var_name, _)| var_name.as_str() == name)
        .map(|(_, var)| var.dims.clone())
        .unwrap_or_else(|| {
            let known: Vec<&str> = model.variables.keys().map(|key| key.as_str()).collect();
            panic!("no flat variable `{name}`; got {known:?}")
        })
}

/// `Modelica.Blocks.Sources.CombiTimeTable` shape: the structural integer is
/// bound by a `final` modification on the extends clause, from `size()` of an
/// array whose value comes from an enclosing component's modification.
const EXTENDS_CLAUSE_FINAL_MODIFICATION: &str = r#"
    package Lib
        partial block MO
            parameter Integer nout(min = 1) = 1 "Number of outputs";
            output Real y[nout];
        end MO;

        block Table
            extends MO(final nout = max([size(columns, 1); size(offset, 1)]));
            parameter Integer columns[:] = {2, 3};
            parameter Real offset[:] = {0.0};
        equation
            for i in 1:nout loop
                y[i] = time + offset[1];
            end for;
        end Table;

        block Wrapper
            Table table(columns = {2, 3, 4});
        end Wrapper;

        model Top
            Wrapper stop;
            Real z;
        equation
            z = sum(stop.table.y);
        end Top;
    end Lib;
"#;

#[test]
fn extends_clause_final_modification_sizes_nested_array() {
    let model = flatten_source(EXTENDS_CLAUSE_FINAL_MODIFICATION, "Lib.Top");
    // `columns = {2, 3, 4}` is supplied two component levels above the
    // declaration of `y`, so `nout` is 3, not the base-class default of 1.
    assert_eq!(dims_of(&model, "stop.table.y"), vec![3]);
}

/// `Modelica.Blocks.Sources.KinematicPTP2` shape: the structural integer is a
/// `final parameter` declared in the same class, bound from `size()` of array
/// parameters that the enclosing component modifies. This is the shape behind
/// `unresolved component dimension for pathPlanning.path.q: nout`.
const LOCAL_FINAL_PARAMETER: &str = r"
    package Lib
        block Ptp
            parameter Real q_begin[:] = {0};
            parameter Real q_end[:] = {1};
            parameter Real qd_max[:] = {1};
            final parameter Integer nout = max([size(q_begin, 1); size(q_end, 1); size(qd_max, 1)]);
            output Real q[nout];
        equation
            for i in 1:nout loop
                q[i] = time;
            end for;
        end Ptp;

        block PathPlanning
            parameter Integer naxis = 2;
            parameter Real angleEnd[naxis] = {1, 2};
            Ptp path(q_end = angleEnd, q_begin = zeros(naxis), qd_max = ones(naxis));
        end PathPlanning;

        model Top
            PathPlanning pathPlanning;
            Real w;
        equation
            w = sum(pathPlanning.path.q);
        end Top;
    end Lib;
";

#[test]
fn local_final_parameter_from_size_sizes_nested_array() {
    let model = flatten_source(LOCAL_FINAL_PARAMETER, "Lib.Top");
    assert_eq!(dims_of(&model, "pathPlanning.path.q"), vec![2]);
}

/// The same structural integer, but reached through a *component array*.
///
/// Compact array instantiation (SPEC_0032 §1) instantiates one template element
/// and derives the rest by re-keying the template subtree, so the derived
/// elements never re-run class-level parameter extraction. Every element still
/// has to end up with a resolvable `nout`; if only the template element keeps
/// one, flatten reports `EF010` for `bank[2]`/`bank[3]` alone, which is exactly
/// the partial-failure signature the MSL `nout` cluster showed.
const COMPONENT_ARRAY_OF_STRUCTURAL_INTEGERS: &str = r#"
    package Lib
        partial block MO
            parameter Integer nout(min = 1) = 1 "Number of outputs";
            output Real y[nout];
        end MO;

        block Table
            extends MO(final nout = size(columns, 1));
            parameter Integer columns[:] = {2, 3};
        equation
            for i in 1:nout loop
                y[i] = time * columns[i];
            end for;
        end Table;

        block Holder
            Table table(columns = {2, 3, 4});
        end Holder;

        model Top
            Holder bank[3];
            Real z;
        equation
            z = sum(bank[1].table.y) + sum(bank[2].table.y) + sum(bank[3].table.y);
        end Top;
    end Lib;
"#;

#[test]
fn replicated_array_elements_keep_their_structural_integer() {
    let model = flatten_source(COMPONENT_ARRAY_OF_STRUCTURAL_INTEGERS, "Lib.Top");
    // Every derived element, not just the template element `bank[1]`.
    for index in 1..=3 {
        assert_eq!(
            dims_of(&model, &format!("bank[{index}].table.y")),
            vec![3],
            "derived element bank[{index}] lost its structural integer `nout`"
        );
    }
}

/// MLS 3.7 §7.2: an extends modification of a model parameter reaches only
/// the declaration it names, so a package constant that merely shares the
/// parameter's name keeps its binding and still sizes a record field reached
/// through a constant alias chain.
#[test]
fn modifying_a_parameter_leaves_a_same_named_package_constant_fixed() {
    let source = r#"
package W
  package Profile
    constant Integer height = 4;
  end Profile;
  package Anchors
    constant Integer imageHeight = 3;
    constant Integer imageWidth = 2;
    constant Integer mapCapacity = imageHeight*imageWidth;
  end Anchors;
  package Mapping
    constant Integer mapCapacity = Anchors.mapCapacity;
    record State
      Real point[mapCapacity, 3];
    end State;
  end Mapping;
  partial model Interface
    parameter Integer imageHeight(min = 1) = 3;
    input Mapping.State previous;
    input Real rgb[imageHeight];
    output Real s;
  end Interface;
  model Base
    extends Interface;
  equation
    s = sum(previous.point) + sum(rgb);
  end Base;
  model Narrow
    extends Base(imageHeight = Profile.height);
  end Narrow;
end W;
"#;
    let model = flatten_source(source, "W.Narrow");
    assert_eq!(dims_of(&model, "previous.point"), vec![6, 3]);
    assert_eq!(dims_of(&model, "rgb"), vec![4]);
}

/// MLS 3.7 §5.3: lookup of `Types.n` from a top-level model continues to the
/// unnamed top-level scope, so a parameter bound to a top-level package
/// constant sizes a dimension. Only enumeration-typed declarations hold
/// enumeration values (§4.8.5): a capitalized package prefix does not make
/// an Integer binding an enumeration literal, and enumeration parameters
/// keep their literals.
#[test]
fn top_level_package_constant_sizes_a_top_level_model() {
    let source = r#"
package Types
  type Mode = enumeration(Fast, Slow);
  constant Integer n = 2;
  constant Mode m = Mode.Slow;
end Types;
package Other
  constant Integer n2 = Types.n + 1;
  constant Integer alias = Types.n;
end Other;
model E
  parameter Types.Mode p = Types.Mode.Fast;
  parameter Types.Mode q = Types.m;
  parameter Integer k = Types.n;
  Real x[k];
  Real y[Other.n2];
  Real w[Other.alias];
  Real z[if q == Types.Mode.Slow and p == Types.Mode.Fast then 4 else 1];
equation
  x = ones(k);
  y = ones(Other.n2);
  w = ones(Other.alias);
  z = ones(size(z, 1));
end E;
"#;
    let model = flatten_source(source, "E");
    assert_eq!(dims_of(&model, "x"), vec![2]);
    assert_eq!(dims_of(&model, "y"), vec![3]);
    assert_eq!(dims_of(&model, "w"), vec![2]);
    assert_eq!(dims_of(&model, "z"), vec![4]);
}

/// The same lookup from a model nested in a package reaches a top-level
/// package outside the model's enclosing classes, and an extends
/// modification bound to one sizes the inherited dimension.
#[test]
fn package_constant_outside_the_enclosing_scope_sizes_a_dimension() {
    let source = r#"
package Keyframes
  constant Integer imageHeight = 3;
end Keyframes;
package Profile
  constant Integer height = 4;
end Profile;
package W
  model Init
    parameter Integer ih = Keyframes.imageHeight;
    Real x[ih];
  equation
    x = ones(ih);
  end Init;
end W;
partial model Interface
  parameter Integer imageHeight(min = 1) = 3;
  input Real rgb[imageHeight];
  output Real s;
end Interface;
model Narrow
  extends Interface(imageHeight = Profile.height);
equation
  s = sum(rgb);
end Narrow;
"#;
    assert_eq!(dims_of(&flatten_source(source, "W.Init"), "x"), vec![3]);
    assert_eq!(dims_of(&flatten_source(source, "Narrow"), "rgb"), vec![4]);
}

/// MLS 3.7 §7.2: a modification whose target is found nowhere in an extended
/// class hierarchy that has an unresolved extends clause may reach any
/// constant of its name, so that constant is never indexed at its declared
/// value.
#[test]
fn a_target_unresolved_in_the_hierarchy_keeps_same_named_constants_out() {
    let source = r#"
package W
  package Sizes
    constant Integer n = 2;
  end Sizes;
  package Mid
    extends Sizes;
  end Mid;
  package Wide
    extends Mid(n = 3);
  end Wide;
  model Use
    parameter Integer k = Sizes.n;
  end Use;
end W;
"#;
    let file_name = "<unresolved_hierarchy>";
    let stored = rumoca_phase_parse::parse_to_ast(source, file_name).expect("source parses");
    let mut tree = ast::ClassTree::from_parsed(stored);
    tree.source_map.add(file_name, source);
    let mut tree = rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree))
        .expect("source resolves")
        .into_inner();
    let reference = |tree: &ast::ClassTree| {
        let binding = tree
            .get_class_by_qualified_name("W.Use")
            .and_then(|class| class.components.get("k"))
            .and_then(|component| component.binding.clone());
        let Some(ast::Expression::ComponentReference(reference)) = binding else {
            panic!("`k` is bound to a reference");
        };
        reference
    };
    let sizes_n = reference(&tree);
    // Resolved, the modification reaches `Sizes.n` through `Mid`.
    assert!(
        ast::DeclaredConstants::from_tree(&tree)
            .constant_id(&sizes_n)
            .is_none()
    );
    // With `Mid`'s extends clause unresolved, the target is found nowhere, so
    // it reaches every constant named `n`.
    let mid = tree
        .definitions
        .classes
        .get_mut("W")
        .and_then(|package| package.classes.get_mut("Mid"))
        .expect("W.Mid is declared");
    for extend in &mut mid.extends {
        extend.base_def_id = None;
    }
    assert!(
        ast::DeclaredConstants::from_tree(&tree)
            .constant_id(&sizes_n)
            .is_none()
    );
}

#[test]
fn function_shape_selection_keeps_its_record_receiver() {
    // MLS §§10.1, 12.4.4. Two instances share a field declaration but supply
    // different extents. A protected record stays local to the function.
    let flat = flatten_source(
        r#"
model Shapes
  record Layout
    Integer rows;
  end Layout;
  function selected
    input Layout left;
    input Layout right;
    input Real u;
    output Real a[left.rows]=fill(u, left.rows);
    output Real b[right.rows]=fill(u, right.rows);
  end selected;
  function measured
    input Integer rows;
    input Real u;
    output Real total;
  protected
    Layout localLayout=Layout(rows);
    Real values[localLayout.rows]=fill(u, localLayout.rows);
  algorithm
    total:=sum(values);
  end measured;
  Real a[2],b[3],total=measured(4,time);
equation
  (a,b)=selected(Layout(2),Layout(3),time);
end Shapes;
"#,
        "Shapes",
    );
    let function = flat
        .functions
        .values()
        .find(|f| f.outputs.len() == 2)
        .unwrap();
    for (output, expected) in function.outputs.iter().zip(["left_rows", "right_rows"]) {
        let [rumoca_core::Subscript::Expr { expr, .. }] = output.shape_expr.as_slice() else {
            panic!("expected dependent extent");
        };
        assert!(
            matches!(expr.as_ref(), rumoca_core::Expression::VarRef {name,..} if name.as_str()==expected)
        );
    }
}

#[test]
fn inherited_extent_combines_lexical_array_size_and_instance_parameter() {
    let source = r#"
partial model Window
  parameter Integer slots=0;
  input Real page[slots,3]=zeros(slots,3);
end Window;
package Factory
  package Layout
    constant Real cells[2,3]=[1,2,3;4,5,6];
  end Layout;
  model Process
    extends Window(slots=4);
    Real active[size(Layout.cells,1)+slots,3]=cat(1,Layout.cells,page);
  end Process;
end Factory;
model Inherited
  extends Factory.Process;
end Inherited;
model Pair
  Factory.Process a(slots=0);
  Factory.Process b(slots=3);
end Pair;
"#;
    let single = flatten_source(source, "Inherited");
    assert_eq!(dims_of(&single, "active"), vec![6, 3]);
    let pair = flatten_source(source, "Pair");
    assert_eq!(dims_of(&pair, "a.active"), vec![2, 3]);
    assert_eq!(dims_of(&pair, "b.active"), vec![5, 3]);
}
