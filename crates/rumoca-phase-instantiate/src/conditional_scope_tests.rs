//! Conditional components whose condition is settled outside the declaring class.
//!
//! MLS §4.4.5 requires a conditional component's condition to be a Boolean
//! parameter expression decided at translation time. The value it reads is often
//! not written in the class that declares the component: it arrives as a
//! modification written by an enclosing class (MLS §7.2), it names a constant the
//! declaring class reached through an `import` (MLS §13.2/§5.3.2), or it names a
//! field of a record component whose default is declared by a base record
//! (MLS §7.1). Each of those has to be followed to a real declaration — an
//! undecided condition is an error, never a guessed `true` or `false`
//! (SPEC_0008).

use crate::instantiate_model;
use rumoca_ir_ast as ast;
use rumoca_phase_parse::parse_to_ast;
use rumoca_phase_resolve::resolve;

fn instantiate(source: &str, model: &str) -> ast::InstanceOverlay {
    instantiate_result(source, model).expect("instantiation should succeed")
}

fn instantiate_result(source: &str, model: &str) -> crate::InstantiateResult<ast::InstanceOverlay> {
    let file_name = "<conditional_scope_test>";
    let stored = parse_to_ast(source, file_name).expect("parse should succeed");
    let mut tree = ast::ClassTree::from_parsed(stored);
    tree.source_map.add(file_name, source);
    let resolved = resolve(ast::ParsedTree::new(tree)).expect("resolve should succeed");
    let tree = resolved.into_inner();
    instantiate_model(&tree, model)
}

fn disabled_paths(overlay: &ast::InstanceOverlay) -> Vec<String> {
    overlay
        .disabled_components
        .iter()
        .map(rumoca_core::ComponentPath::to_flat_string)
        .collect()
}

fn component_paths(overlay: &ast::InstanceOverlay) -> Vec<String> {
    overlay
        .components
        .values()
        .map(|data| data.qualified_name.to_flat_string())
        .collect()
}

/// A Boolean parameter bound to a literal decides its condition even when the
/// same class also declares Real parameters this phase cannot fold.
///
/// MLS §4.4.5 scopes the requirement to the condition expression itself, so a
/// neighbouring parameter that has no value here is irrelevant to it.
#[test]
fn literal_boolean_condition_survives_undecidable_real_neighbours() {
    let source = r"
    model Load
        Real y;
    equation
        y = 1.0;
    end Load;
    model Converter
        parameter Boolean useExtra = false;
        parameter Real Lsigma;
        parameter Real effectiveTurns[3];
        Load extra if useExtra;
        Real z;
    equation
        z = 2.0;
    end Converter;
    model Plant
        Converter converter;
    end Plant;
    ";

    let overlay = instantiate(source, "Plant");

    assert_eq!(
        disabled_paths(&overlay),
        vec!["converter.extra".to_string()]
    );
}

/// MLS §13.2/§5.3.2: a condition may name a package constant the declaring class
/// imported, so deciding it requires resolving the short name through the class's
/// `import` aliases.
#[test]
fn condition_reading_an_imported_package_constant_is_decided() {
    let source = r"
    package Consts
        constant Real eps = 1.0e-15;
    end Consts;
    model Load
        Real y;
    equation
        y = 1.0;
    end Load;
    model Winding
        import Consts.eps;
        parameter Real ratio = 1.0;
        Load stray if ratio > eps;
        Real z;
    equation
        z = 2.0;
    end Winding;
    model Plant
        Winding winding;
    end Plant;
    ";

    let overlay = instantiate(source, "Plant");

    assert!(disabled_paths(&overlay).is_empty());
    assert!(
        component_paths(&overlay)
            .iter()
            .any(|path| path == "winding.stray"),
        "enabled conditional component must be instantiated"
    );
}

/// The MSL `PolyphaseElectroMagneticConverter` shape: an enclosing class replaces
/// the Boolean parameter's literal default with a Real comparison written in its
/// own scope, naming a constant it imported (MLS §7.2 + §13.2).
#[test]
fn boolean_modifier_comparing_an_imported_constant_decides_nested_condition() {
    let source = r"
    package Consts
        constant Real eps = 1.0e-15;
    end Consts;
    model Load
        Real y;
    equation
        y = 1.0;
    end Load;
    model Converter
        parameter Boolean useStray = false;
        parameter Real Lsigma = 0.0;
        Load stray if useStray;
        Real z;
    equation
        z = 2.0;
    end Converter;
    model Winding
        import Consts.eps;
        parameter Real ratio = 1.0;
        Converter converter(final useStray = ratio < (1.0 - eps));
    end Winding;
    model Plant
        Winding winding;
    end Plant;
    ";

    let overlay = instantiate(source, "Plant");

    assert_eq!(
        disabled_paths(&overlay),
        vec!["winding.converter.stray".to_string()]
    );
}

/// MLS §5.3.2: the same comparison written with the constant's qualified name
/// must fold too — the Real lookup has to reach a class-level constant, not only
/// components of the enclosing scope.
#[test]
fn condition_comparing_a_qualified_class_constant_is_decided() {
    let source = r"
    package Consts
        constant Real eps = 1.0e-15;
    end Consts;
    model Load
        Real y;
    equation
        y = 1.0;
    end Load;
    model Converter
        parameter Boolean useStray = false;
        Load stray if useStray;
        Real z;
    equation
        z = 2.0;
    end Converter;
    model Winding
        parameter Real ratio = 1.0;
        Converter converter(final useStray = ratio < (1.0 - Consts.eps));
    end Winding;
    model Plant
        Winding winding;
    end Plant;
    ";

    let overlay = instantiate(source, "Plant");

    assert_eq!(
        disabled_paths(&overlay),
        vec!["winding.converter.stray".to_string()]
    );
}

/// MLS §7.1: a record's elements include the inherited ones, so `data.field`
/// takes the default declared by the base record when the derived record does not
/// redeclare it. The MSL machines route both the Boolean `useDamperCage` and the
/// Real `ratioCommonStatorLeakage` through such a record.
#[test]
fn record_field_default_inherited_from_a_base_record_decides_conditions() {
    let source = r"
    record BaseData
        parameter Boolean useCage = false;
        parameter Real ratio = 1.0;
    end BaseData;
    record MachineData
        extends BaseData;
        parameter Real extra = 2.0;
    end MachineData;
    model Load
        Real y;
    equation
        y = 1.0;
    end Load;
    model Winding
        parameter Boolean useCage = true;
        Load cage if useCage;
        Real z;
    equation
        z = 2.0;
    end Winding;
    model Plant
        MachineData data;
        Load stray if data.ratio > 0.5;
        Winding winding(useCage = data.useCage);
    end Plant;
    ";

    let overlay = instantiate(source, "Plant");

    assert_eq!(
        disabled_paths(&overlay),
        vec!["winding.cage".to_string()],
        "`useCage` must take the inherited record default `false`"
    );
    assert!(
        component_paths(&overlay).iter().any(|path| path == "stray"),
        "`data.ratio` must fold to the inherited record default 1.0, enabling `stray`"
    );
}

/// An undecidable condition stays an error: nothing here may be answered from a
/// `start` attribute or any other substitute (SPEC_0008).
#[test]
fn condition_with_no_declared_value_is_rejected() {
    let source = r"
    model Load
        Real y;
    equation
        y = 1.0;
    end Load;
    model Winding
        parameter Boolean useCage(start = true);
        Load cage if useCage;
        Real z;
    equation
        z = 2.0;
    end Winding;
    model Plant
        Winding winding;
    end Plant;
    ";

    let error = instantiate_result(source, "Plant").expect_err("undecidable condition must fail");

    assert!(
        error.to_string().contains("cage"),
        "error must name the undecided component: {error}"
    );
}

fn fixed_value(overlay: &ast::InstanceOverlay, path: &str) -> Option<Vec<bool>> {
    overlay
        .components
        .values()
        .find(|data| data.qualified_name.to_flat_string() == path)
        .expect("fixture component")
        .fixed
        .clone()
}

#[test]
fn indexed_boolean_fixed_on_a_local_declaration_selects_one_element() {
    let source = r"
    model Bank
        parameter Boolean locks[3] = {true,false,true};
        parameter Integer k = 1;
        Real x(start=1, fixed=locks[k + 1]);
        Real y(start=2, fixed=locks[3]);
    end Bank;";
    let overlay = instantiate(source, "Bank");
    assert_eq!(fixed_value(&overlay, "x"), Some(vec![false]));
    assert_eq!(fixed_value(&overlay, "y"), Some(vec![true]));
}

#[test]
fn indexed_boolean_fixed_uses_the_enclosing_modifier_instance() {
    let source = r"
    model Cell
        parameter Boolean locks[2] = {false,false};
        Real x(start=1, fixed=false);
    end Cell;
    model Bank
        parameter Boolean locks[2] = {true,false};
        Cell first(x(fixed=locks[1]));
        Cell second(x(fixed=locks[2]));
    end Bank;
    model Root
        Bank a;
        Bank b(locks={false,true});
    end Root;";
    let overlay = instantiate(source, "Root");
    for (path, value) in [
        ("a.first.x", true),
        ("a.second.x", false),
        ("b.first.x", false),
        ("b.second.x", true),
    ] {
        assert_eq!(fixed_value(&overlay, path), Some(vec![value]), "{path}");
    }
}

#[test]
fn indexed_boolean_fixed_cannot_borrow_a_child_binding_for_an_unbound_parent() {
    let source = r"
    model Cell
        parameter Boolean locks[2] = {true,true};
        Real x(start=1);
    end Cell;
    model Bank
        parameter Boolean locks[2];
        Cell cell(x(fixed=locks[1]));
    end Bank;";
    let error = instantiate_result(source, "Bank").expect_err("the parent binding is missing");
    assert!(matches!(
        *error,
        crate::InstantiateError::UnsupportedFixedAttribute { .. }
    ));
}

#[test]
fn indexed_boolean_fixed_projects_package_values_in_their_own_scope() {
    let source = r"
    package Settings
        constant Boolean locked = true;
        constant Boolean choices[2,2] = {{false,false},{locked,false}};
    end Settings;
    model Bank
        import S = Settings;
        parameter Boolean locked = false;
        Real x(start=1, fixed=S.choices[2,1]);
        Real y(start=2, fixed=not S.choices[1,2]);
    end Bank;";
    let overlay = instantiate(source, "Bank");
    assert_eq!(fixed_value(&overlay, "x"), Some(vec![true]));
    assert_eq!(fixed_value(&overlay, "y"), Some(vec![true]));
}

#[test]
fn indexed_boolean_guards_use_the_same_selection_as_fixed() {
    let source = r"
    model Cell
        Real x;
    equation
        x = 0;
    end Cell;
    model Bank
        parameter Boolean locks[2] = {true,false};
        Cell first if locks[1];
        Cell second if locks[2];
    end Bank;";
    let overlay = instantiate(source, "Bank");
    assert_eq!(disabled_paths(&overlay), ["second"]);
    assert!(
        component_paths(&overlay)
            .iter()
            .any(|name| name == "first.x")
    );
}

#[test]
fn indexed_boolean_fixed_requires_a_structural_source() {
    let source = r"
    model Bank
        Boolean varying[2] = {true,time > 1};
        Real x(start=1, fixed=varying[1]);
    end Bank;";
    let error = instantiate_result(source, "Bank").expect_err("non-parameter source");
    assert!(matches!(
        *error,
        crate::InstantiateError::UnsupportedFixedAttribute { .. }
    ));
}

#[test]
fn indexed_boolean_fixed_rejects_invalid_indices_even_on_uniform_arrays() {
    for index in ["0", "3", "unknown"] {
        let source = format!(
            r"
        model Bank
            parameter Boolean locks[2] = {{true,true}};
            parameter Integer unknown;
            Real x(start=1, fixed=locks[{index}]);
        end Bank;"
        );
        let error = instantiate_result(&source, "Bank").expect_err("invalid selection must fail");
        assert!(matches!(
            *error,
            crate::InstantiateError::UnsupportedFixedAttribute { .. }
        ));
    }
}

/// A modifier written above a component may reference another parameter of
/// that same occurrence, including a parameter with an outer override.
#[test]
fn state_select_reads_the_selected_occurrence_in_a_nested_modifier() {
    let source = r#"
    model Properties
        parameter Boolean preferred = false;
        Real x[2];
    end Properties;
    model Volume
        parameter Boolean preferred = false;
        Properties medium(x(each stateSelect=if medium.preferred then
            StateSelect.prefer else StateSelect.default));
    end Volume;
    model Layer
        Volume volume;
    end Layer;
    model Plant
        Layer first(volume(medium(preferred=true)));
        Layer second;
    end Plant;
    "#;
    let instance = instantiate(source, "Plant");
    let select = |prefix: &str| {
        let selected = instance
            .components
            .values()
            .filter(|c| c.qualified_name.to_flat_string().starts_with(prefix))
            .map(|c| c.state_select)
            .collect::<Vec<_>>();
        assert!(!selected.is_empty(), "{prefix}");
        selected
    };
    assert!(
        select("first.volume.medium.x")
            .iter()
            .all(|s| *s == rumoca_core::StateSelect::Prefer)
    );
    assert!(
        select("second.volume.medium.x")
            .iter()
            .all(|s| *s == rumoca_core::StateSelect::Default)
    );
}

#[test]
fn fixed_reads_the_selected_occurrence_at_any_depth() {
    let source = r#"
    model Cell
        parameter Boolean locked = false;
        Real x(start=1);
    end Cell;
    model Group
        Cell cell;
    end Group;
    model Plant
        Group a(cell(locked=true, x(fixed=a.cell.locked)));
        Group b(cell(x(fixed=b.cell.locked)));
        Cell c(locked=true, x(fixed=c.locked));
    end Plant;
    "#;
    let overlay = instantiate(source, "Plant");
    for (name, value) in [("a.cell.x", true), ("b.cell.x", false), ("c.x", true)] {
        assert_eq!(fixed_value(&overlay, name), Some(vec![value]), "{name}");
    }
}

#[test]
fn fixed_cannot_borrow_the_local_value_for_an_unbound_sibling() {
    let source = r#"
    model Cell
        parameter Boolean locked;
        Real x(start=1);
    end Cell;
    model Plant
        Cell peer;
        Cell cell(locked=true, x(fixed=peer.locked));
    end Plant;
    "#;
    let error = instantiate_result(source, "Plant").unwrap_err();
    assert!(
        matches!(
            *error,
            crate::InstantiateError::UnsupportedFixedAttribute { .. }
        ),
        "{error}"
    );
}
