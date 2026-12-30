//! Visibility is determined by the resolved member, irrespective of expression position.
use super::*;

fn assert_access_error(source: &str, code: &str) {
    let diagnostics = resolve_test_source(source).expect_err("protected access must be rejected");
    let matches = diagnostics
        .iter()
        .filter(|d| d.code.as_deref() == Some(code))
        .count();
    assert_eq!(matches, 1, "{source}\n{diagnostics:?}");
}

#[test]
fn protected_state_is_private_in_every_expression_context() {
    for usage in [
        "Real y = a.x;",
        "Real y; equation y = a.x;",
        "Real y; initial equation y = a.x; equation der(y) = 0;",
        "Real y; algorithm y := a.x;",
        "Real y; initial algorithm y := a.x; equation der(y) = 0;",
        "algorithm a.x := 2;",
        "Real y; equation if a.x > 0 then y = 1; else y = 0; end if;",
        "Real y; equation when a.x > 0 then y = 1; end when;",
        "Real y(start=a.x);",
        "Real y = (a).x;",
    ] {
        assert_access_error(
            &format!("model A protected Real x=1; end A; model Scene A a; {usage} end Scene;"),
            "ER025",
        );
    }
}

#[test]
fn nested_instances_arrays_inheritance_and_protected_containers() {
    let base = "model Root protected Real x = 2; end Root;
        model Sensor extends Root; output Real value = x; end Sensor;
        model Vehicle Sensor devices[2]; protected Sensor backing; end Vehicle;
        model Scene Vehicle fleet[2];";
    for target in ["devices[2].x", "backing.value"] {
        assert_access_error(
            &format!("{base} Real y=fleet[1].{target}; end Scene;"),
            "ER025",
        );
    }
    resolve_test_source(&format!(
        "{base} Real y=fleet[2].devices[1].value; end Scene;"
    ))
    .expect("a directed observation and the derived class's own read are public uses");
}

#[test]
fn protection_on_an_extends_clause_is_local_to_that_branch() {
    let base = "model Public Real x=1; end Public;
        model Private protected extends Public; end Private;
        model Derived extends Private; output Real y=x; end Derived;
        model Scene Public a; Derived b;";
    resolve_test_source(&format!("{base} Real z=a.x+b.y; end Scene;")).unwrap();
    assert_access_error(&format!("{base} Real z=b.x; end Scene;"), "ER025");
}

#[test]
fn a_protected_enumeration_can_select_its_own_literals() {
    resolve_test_source(
        "model A protected type Mode = enumeration(Run,Stop);
        Mode mode=Mode.Run; end A;",
    )
    .unwrap();
    assert_access_error(
        "package P protected type Mode=enumeration(Run,Stop); end P;
        model A Integer y=Integer(P.Mode.Run); end A;",
        "ER025",
    );
}

#[test]
fn same_short_name_in_a_different_package_is_unrelated() {
    resolve_test_source(
        "package P model Body protected Real x=1; end Body; end P;
        package Q model Body Real x=2; end Body; end Q;
        model A Q.Body body; Real y=body.x; end A;",
    )
    .unwrap();
    assert_access_error(
        "package P model Body protected Real x=1; end Body; end P;
        package Q model Body Real x=2; end Body; end Q;
        model A import T=P.Body; T body; Real y=body.x; end A;",
        "ER025",
    );
}

#[test]
fn connect_to_an_inherited_protected_port_preserves_the_specific_error() {
    assert_access_error(
        "connector Port Real v; flow Real f; end Port;
        model Base protected Port p; end Base;
        model Sensor extends Base; end Sensor;
        model Scene Sensor a; Port b; equation connect(a.p,b); end Scene;",
        "ER113",
    );
}
