//! A value is written to the one inventory of its declared type (MLS 3.7 §4.9),
//! whichever extraction wrote it.

use super::*;

const SOURCE: &str = r#"
package L
  type Count = Integer;
  type Voltage = Real;
  record R
    Real p;
    Integer n;
  end R;
  model Base
    parameter Integer m = 3;
    parameter Integer nNodes = 2;
    parameter Real PRef = 0;
    parameter Count c = 4;
    parameter Voltage v = 5;
    parameter Boolean on = true;
  end Base;
  model Plain
    extends Base(m = 7, PRef = 2);
  end Plain;
  constant R r = R(p = 0, n = 2);
  type Temperature = Real(min = 0, nominal = 300);
  type Index = Integer(min = 1);
  type Wide = Real(unbounded = true);
  package Gas
    constant R data = R(p = 1, n = 2);
  end Gas;
  package Air
    extends Gas(data(p = 5, n = 6));
  end Air;
  model Template
    Base source;
  end Template;
  model Drive
    extends Template(source(PRef = 120, m = 4));
  end Drive;
  package Fluid
    type Pressure = Real(min = 0);
    type Count = Integer(min = 0);
  end Fluid;
  class Table
    extends ExternalObject;
    function constructor
      output Table table;
      external "C" table = tableOpen();
    end constructor;
    function destructor
      input Table table;
      external "C" tableClose(table);
    end destructor;
  end Table;
  model Holder
    parameter StateSelect s = StateSelect.prefer;
    parameter Table table = Table();
  end Holder;
  model Vessel
    replaceable package Medium = Fluid;
    parameter Medium.Pressure p = 3;
    parameter Medium.Count n = 2;
  end Vessel;
end L;
"#;

fn tree() -> ast::ClassTree {
    let stored = rumoca_phase_parse::parse_to_ast(SOURCE, "declared.mo").expect("parses");
    let mut tree = ast::ClassTree::from_parsed(stored);
    tree.source_map.add("declared.mo", SOURCE);
    rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree))
        .expect("resolves")
        .into_inner()
}

fn seeded(tree: &ast::ClassTree, class_index: &ast::ClassDefIndex<'_>) -> Context {
    let mut ctx = Context::new();
    ctx.seed_declared_types(tree, class_index);
    ctx.seed_record_constructor_inputs(class_index);
    ctx
}

/// The names each inventory holds under `prefix`.
fn held(ctx: &Context, prefix: &str) -> (Vec<String>, Vec<String>) {
    let names = |keys: Vec<&String>| {
        let mut names: Vec<String> = keys
            .into_iter()
            .filter_map(|key| key.strip_prefix(prefix).map(str::to_string))
            .collect();
        names.sort();
        names
    };
    (
        names(ctx.parameter_values.keys().collect()),
        names(ctx.real_parameter_values.keys().collect()),
    )
}

/// An Integer constant gets no Real copy, a Real whose binding is a whole
/// number no Integer copy, and a type defined from one is that type.
#[test]
fn an_extracted_constant_is_written_to_the_inventory_of_its_type_only() {
    let tree = tree();
    let class_index = ast::ClassDefIndex::from_tree(&tree);
    let mut ctx = seeded(&tree, &class_index);
    let base = class_index.get_by_qualified_name("L.Base").expect("L.Base");
    extract_constants_from_class_with_prefix(&class_index, "q.b", base, &mut ctx);
    let (integers, reals) = held(&ctx, "q.b.");
    assert_eq!(integers, ["c", "m", "nNodes"]);
    assert_eq!(reals, ["PRef", "v"]);
}

/// A declaration default extracted beside a modified value is not a second
/// value of the name: the Integer keeps the modified value, and a lookup reads
/// it (MLS 3.7 §7.2.4).
#[test]
fn an_extracted_default_does_not_hide_a_modified_integer() {
    let tree = tree();
    let class_index = ast::ClassDefIndex::from_tree(&tree);
    let mut ctx = seeded(&tree, &class_index);
    ctx.parameter_values.insert("q.b.m".to_string(), 5);
    ctx.parameter_values.insert("q.b.nNodes".to_string(), 1);
    for name in ["q.b.m", "q.b.nNodes"] {
        ctx.flat_parameter_constant_keys.insert(name.to_string());
    }
    let base = class_index.get_by_qualified_name("L.Base").expect("L.Base");
    extract_constants_from_class_with_prefix(&class_index, "q.b", base, &mut ctx);
    assert_eq!(ctx.get_integer_param("q.b.m"), Some(5));
    assert_eq!(ctx.real_parameter_values.get("q.b.m"), None);
    assert_eq!(ctx.get_integer_param("q.b.nNodes"), Some(1));
    assert_eq!(ctx.real_parameter_values.get("q.b.nNodes"), None);
}

/// A Real record field whose declared value is `0` and whose modified value is
/// not keeps the modified value, with no Integer 0 beside it: an Integer reader
/// would decide `PRef <= 0` by that 0.
#[test]
fn a_record_default_does_not_replace_or_shadow_a_modified_real_field() {
    let tree = tree();
    let class_index = ast::ClassDefIndex::from_tree(&tree);
    let mut ctx = seeded(&tree, &class_index);
    ctx.real_parameter_values
        .insert("q.r.p".to_string(), 102.18857277543316);
    ctx.parameter_values.insert("q.r.n".to_string(), 9);
    for field in ["q.r.p", "q.r.n"] {
        ctx.flat_parameter_constant_keys.insert(field.to_string());
    }
    let package = class_index.get_by_qualified_name("L").expect("package L");
    extract_constants_from_class_with_prefix(&class_index, "q", package, &mut ctx);
    assert_eq!(
        ctx.real_parameter_values.get("q.r.p"),
        Some(&102.18857277543316)
    );
    assert_eq!(ctx.parameter_values.get("q.r.p"), None);
    assert_eq!(ctx.get_integer_param("q.r.p"), None);
    assert_eq!(ctx.get_integer_param("q.r.n"), Some(9));
    // Read through the record constant too, the field is the modified value,
    // not the constructor's default.
    let read = |field| {
        crate::postprocess::resolve_constant_field_access(
            "q.r",
            field,
            rumoca_core::Span::DUMMY,
            &ctx,
        )
    };
    assert!(
        matches!(
            read("n"),
            Some(rumoca_core::Expression::Literal {
                value: rumoca_core::Literal::Integer(9),
                ..
            })
        ),
        "{:?}",
        read("n")
    );
    assert!(
        matches!(
            read("p"),
            Some(rumoca_core::Expression::Literal {
                value: rumoca_core::Literal::Real(value),
                ..
            }) if value == 102.18857277543316
        ),
        "{:?}",
        read("p")
    );
    for field in ["q.r.p", "q.r.n"] {
        assert!(
            !matches!(
                ctx.constant_values.get(field),
                Some(rumoca_core::Expression::Literal { .. })
            ),
            "{field}: {:?}",
            ctx.constant_values.get(field)
        );
    }
}

/// A field of a record constant is written by its declared type too: the Real
/// field bound to `0` is a Real.
#[test]
fn a_record_field_is_written_to_the_inventory_of_its_type_only() {
    let tree = tree();
    let class_index = ast::ClassDefIndex::from_tree(&tree);
    let mut ctx = seeded(&tree, &class_index);
    let package = class_index.get_by_qualified_name("L").expect("package L");
    extract_constants_from_class_with_prefix(&class_index, "q", package, &mut ctx);
    let (integers, reals) = held(&ctx, "q.r.");
    assert_eq!(integers, ["n"]);
    assert_eq!(reals, ["p"]);
}

/// So is the value an extends modification gives: `PRef = 2` is a Real, `m = 7`
/// an Integer.
#[test]
fn an_extends_modification_is_written_to_the_inventory_of_its_type_only() {
    let tree = tree();
    let class_index = ast::ClassDefIndex::from_tree(&tree);
    let mut ctx = seeded(&tree, &class_index);
    let plain = class_index
        .get_by_qualified_name("L.Plain")
        .expect("L.Plain");
    for modification in plain
        .extends
        .iter()
        .flat_map(|extend| &extend.modifications)
    {
        extract_extends_modification_expr(
            &tree,
            &class_index,
            ("q.p", plain.extends[0].base_def_id),
            &modification.expr,
            "L.Plain",
            &mut ctx,
        );
    }
    let (integers, reals) = held(&ctx, "q.p.");
    assert_eq!(integers, ["m"]);
    assert_eq!(reals, ["PRef"]);
}

/// The declared type follows short type definitions to the predefined type; a
/// record has none, and a declaration nobody recorded is unknown.
#[test]
fn a_declared_type_is_the_predefined_type_at_the_end_of_its_definitions() {
    use crate::pipeline::DeclaredType;
    use rumoca_eval_flat::constant::DeclaredScalar;

    let tree = tree();
    let class_index = ast::ClassDefIndex::from_tree(&tree);
    let ctx = seeded(&tree, &class_index);
    let base = class_index.get_by_qualified_name("L.Base").expect("L.Base");
    let of = |name: &str| ctx.declared_type(base.components[name].def_id);
    assert_eq!(of("m"), DeclaredType::Scalar(DeclaredScalar::Integer));
    assert_eq!(of("c"), DeclaredType::Scalar(DeclaredScalar::Integer));
    assert_eq!(of("PRef"), DeclaredType::Scalar(DeclaredScalar::Real));
    assert_eq!(of("v"), DeclaredType::Scalar(DeclaredScalar::Real));
    assert_eq!(of("on"), DeclaredType::Scalar(DeclaredScalar::Boolean));
    let package = class_index.get_by_qualified_name("L").expect("package L");
    assert_eq!(
        ctx.declared_type(package.components["r"].def_id),
        DeclaredType::Other
    );
    assert_eq!(ctx.declared_type(None), DeclaredType::Unknown);
}

/// An attribute a short type definition sets has the type it defines from.
#[test]
fn an_attribute_of_a_type_is_written_to_the_inventory_of_that_type_only() {
    let tree = tree();
    let class_index = ast::ClassDefIndex::from_tree(&tree);
    let mut ctx = seeded(&tree, &class_index);
    for (prefix, class) in [("q.T", "L.Temperature"), ("q.i", "L.Index")] {
        extract_class_occurrence_modifiers(
            &tree,
            &class_index,
            prefix,
            class,
            rumoca_core::InstanceId::new(1),
            &mut ctx,
        );
    }
    let (integers, reals) = held(&ctx, "q.");
    assert_eq!(integers, ["i.min"]);
    assert_eq!(reals, ["T.min", "T.nominal"]);

    let mut ctx = seeded(&tree, &class_index);
    for (prefix, class) in [("q.T", "L.Temperature"), ("q.i", "L.Index")] {
        let class = class_index.get_by_qualified_name(class).expect("the type");
        extract_extends_modification_constants(
            &tree,
            &class_index,
            prefix,
            &class.extends[0],
            "L",
            &mut ctx,
        );
    }
    let (integers, reals) = held(&ctx, "q.");
    assert_eq!(integers, ["i.min"]);
    assert_eq!(reals, ["T.min", "T.nominal"]);
}

/// A member an extends clause gives a component has the member's type, whether
/// the component is a record or not.
#[test]
fn a_modified_member_is_written_to_the_inventory_of_its_type_only() {
    let tree = tree();
    let class_index = ast::ClassDefIndex::from_tree(&tree);
    let mut ctx = seeded(&tree, &class_index);
    ctx.target_def_names = tree
        .def_map
        .iter()
        .map(|(id, name)| (*id, name.clone()))
        .collect();
    let air = class_index.get_by_qualified_name("L.Air").expect("L.Air");
    extract_extends_modification_constants(
        &tree,
        &class_index,
        "q.a",
        &air.extends[0],
        "L.Air",
        &mut ctx,
    );
    let (integers, reals) = held(&ctx, "q.a.");
    assert_eq!(integers, ["data.n"]);
    assert_eq!(reals, ["data.p"]);

    let drive = class_index
        .get_by_qualified_name("L.Drive")
        .expect("L.Drive");
    extract_extends_modification_constants(
        &tree,
        &class_index,
        "q.d",
        &drive.extends[0],
        "L.Drive",
        &mut ctx,
    );
    let (integers, reals) = held(&ctx, "q.d.");
    assert_eq!(integers, ["source.m"]);
    assert_eq!(reals, ["source.PRef"]);
}

/// A declaration whose type was not resolved (here: no declared types
/// recorded) is refused by name (EF039) and written to no inventory: its
/// binding's spelling or value never decides its type. Guessing wrote a stale
/// Integer 0 beside a Real 20 for MSL Fluid's Medium types.
#[test]
fn a_declaration_of_unresolved_type_is_refused_by_name() {
    let tree = tree();
    let class_index = ast::ClassDefIndex::from_tree(&tree);
    let mut ctx = Context::new();
    let base = class_index.get_by_qualified_name("L.Base").expect("L.Base");
    extract_constants_from_class_with_prefix(&class_index, "q.b", base, &mut ctx);
    let (integers, reals) = held(&ctx, "q.b.");
    assert!(integers.is_empty(), "{integers:?}");
    assert!(reals.is_empty(), "{reals:?}");
    assert_eq!(ctx.boolean_parameter_values.get("q.b.on"), None);
    let refusal = ctx
        .raise_constant_refusal()
        .expect_err("refused")
        .to_string();
    assert_eq!(
        refusal,
        "the declared type of `q.b.m` could not be resolved"
    );
}

/// The predefined types that are not scalars have a declared type too:
/// `StateSelect` is an enumeration and a class extending `ExternalObject`
/// is an external object, so neither is refused.
#[test]
fn a_predefined_enumeration_and_an_external_object_are_resolved() {
    use crate::pipeline::DeclaredType;

    let tree = tree();
    let class_index = ast::ClassDefIndex::from_tree(&tree);
    let mut ctx = seeded(&tree, &class_index);
    let holder = class_index
        .get_by_qualified_name("L.Holder")
        .expect("L.Holder");
    let declared = |name: &str| ctx.declared_type(holder.components[name].def_id);
    assert_eq!(declared("s"), DeclaredType::Other);
    assert_eq!(declared("table"), DeclaredType::Other);
    extract_constants_from_class_with_prefix(&class_index, "q.h", holder, &mut ctx);
    assert!(ctx.raise_constant_refusal().is_ok());
}

/// Real's Boolean attribute `unbounded` (MLS 3.7 §4.9) is a Boolean.
#[test]
fn a_boolean_attribute_of_a_real_type_is_a_boolean() {
    let tree = tree();
    let class_index = ast::ClassDefIndex::from_tree(&tree);
    let mut ctx = seeded(&tree, &class_index);
    let wide = class_index.get_by_qualified_name("L.Wide").expect("L.Wide");
    extract_extends_modification_constants(
        &tree,
        &class_index,
        "q.w",
        &wide.extends[0],
        "L",
        &mut ctx,
    );
    assert_eq!(
        ctx.boolean_parameter_values.get("q.w.unbounded"),
        Some(&true)
    );
    assert_eq!(ctx.real_parameter_values.get("q.w.unbounded"), None);
}

/// A type named through a replaceable package (`Medium.Count`) has the type
/// the package it currently binds gives it: an Integer is written as an Integer and a
/// Real as a Real, not left to the Unknown rule.
#[test]
fn a_type_through_a_replaceable_package_is_its_declared_type() {
    use crate::pipeline::DeclaredType;
    use rumoca_eval_flat::constant::DeclaredScalar;

    let tree = tree();
    let class_index = ast::ClassDefIndex::from_tree(&tree);
    let mut ctx = seeded(&tree, &class_index);
    let vessel = class_index
        .get_by_qualified_name("L.Vessel")
        .expect("L.Vessel");
    let declared = |name: &str| ctx.declared_type(vessel.components[name].def_id);
    assert_eq!(declared("p"), DeclaredType::Scalar(DeclaredScalar::Real));
    assert_eq!(declared("n"), DeclaredType::Scalar(DeclaredScalar::Integer));
    extract_constants_from_class_with_prefix(&class_index, "q.v", vessel, &mut ctx);
    let (integers, reals) = held(&ctx, "q.v.");
    assert_eq!(integers, ["n"]);
    assert_eq!(reals, ["p"]);
}
