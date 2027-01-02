//! Minimized pre-1.0 audit witnesses. Each checks the real compile or simulation
//! path rather than assuming that parse or balance success proves semantics.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

fn simulate_scalar(source: &str, name: &str) -> f64 {
    let compiled = Compiler::new()
        .model("M")
        .compile_str(source, "M.mo")
        .expect("model must compile");
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.1),
            ..Default::default()
        },
    )
    .expect("model must simulate");
    let index = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap();
    *result.data[index].last().unwrap()
}

#[test]
fn absolute_type_name_cannot_resolve_to_shadowing_class() {
    let source = "model A Real x=1; end A; model M model A Real x=2; end A; .A a; A b; output Real y=a.x+10*b.x; end M;";
    assert_eq!(simulate_scalar(source, "y"), 21.0);
    let absent = "model M model A Real x=2; end A; .A a; end M;";
    assert!(
        Compiler::new()
            .model("M")
            .compile_str(absent, "M.mo")
            .is_err()
    );
}

#[test]
fn absolute_type_extends_alias_and_predefined_types_keep_global_identity() {
    for selection in [
        "model U extends .A; end U; U a; output Real y=a.x;",
        "model U=.A; U a; output Real y=a.x;",
        ".Real y=1;",
    ] {
        let source =
            format!("model A Real x=1; end A; model M model A Real x=2; end A; {selection} end M;");
        assert_eq!(simulate_scalar(&source, "y"), 1.0, "{selection}");
    }
}

#[test]
fn scalar_constant_power_cannot_wrap_integer_exponent() {
    let source = "model M constant Real p=1.0000000001^4294967296; output Real y=p; end M;";
    let expected = rumoca_core::modelica_integer_power(1.0000000001, 4294967296);
    let actual = simulate_scalar(source, "y");
    // The independent reference is Decimal.from_float(1.0000000001)
    // raised to 4294967296 at precision 80, rounded once to binary64.
    assert!((actual - 1.5364841165545897).abs() < 1e-8);
    assert_eq!(actual, expected);
    let odd = "model M constant Real p=(-1.0)^9007199254740993; output Real y=p; end M;";
    assert_eq!(simulate_scalar(odd, "y"), -1.0);
}

#[test]
fn user_connections_namespace_preserves_call_assertion() {
    for package in ["P", "Connections"] {
        let source = format!(
            r#"model M package {package}
           function check input Real x; algorithm assert(x<0.5,"must stop"); end check;
           end {package}; Real x=time; equation {package}.check(time); end M;"#
        );
        let compiled = Compiler::new()
            .model("M")
            .compile_str(&source, "M.mo")
            .expect("model compiles");
        let error = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 1.0,
                dt: Some(0.1),
                ..Default::default()
            },
        )
        .expect_err("user function's assertion must terminate simulation")
        .to_string();
        assert!(
            error.contains("must stop") && error.contains("0.5"),
            "{error}"
        );
    }
}

#[test]
fn invalid_connector_subscript_rejects_before_flatten() {
    for index in ["3", "1,1"] {
        let source = format!(
            "connector C Real p; flow Real f; end C; model M C a[2],b; equation a.p={{1,2}}; connect(a[{index}],b); end M;"
        );
        let error = Compiler::new()
            .model("M")
            .compile_str(&source, "M.mo")
            .expect_err("invalid connector cannot disappear");
        let message = format!("{error:?}");
        assert!(
            message.contains("ET009") || message.contains("invalid subscripts"),
            "{message}"
        );
    }
}

#[test]
fn inherited_qualified_names_remain_in_strict_source_closure() {
    let definitions = "package Base model T Real v=1; end T; constant Integer k=1; end Base; package A extends Base; end A;";
    for body in [
        "A.T u; output Real y=u.v;",
        "model U extends A.T; end U; U u; output Real y=u.v;",
        "model U=A.T; U u; output Real y=u.v;",
        "import AT=A.T; AT u; output Real y=u.v;",
        "import ka=A.k; output Real y=ka;",
    ] {
        let source = format!("{definitions} model M {body} end M;");
        assert_eq!(simulate_scalar(&source, "y"), 1.0, "{body}");
    }
}

#[test]
fn shadowed_state_select_does_not_become_predefined_enum() {
    let invalid = "model M type StateSelect=enumeration(always,never); Real x(stateSelect=StateSelect.never)=time; end M;";
    assert!(
        Compiler::new()
            .model("M")
            .compile_str(invalid, "M.mo")
            .is_err()
    );
    let valid = "model M Real x(stateSelect=StateSelect.never)=time; end M;";
    assert_eq!(simulate_scalar(valid, "x"), 1.0);
}

#[test]
fn top_level_final_and_raw_quoted_identifier_are_distinct_source_facts() {
    let source = "final model A Real x=1; end A;";
    let def = rumoca_phase_parse::parse_to_ast(source, "A.mo").unwrap();
    assert!(def.classes["A"].is_final);
    for control in ['\t', '\n'] {
        let invalid = format!("model M Real 'a{control}b'=1; end M;");
        assert!(rumoca_phase_parse::parse_to_ast(&invalid, "M.mo").is_err());
    }
    assert!(rumoca_phase_parse::parse_to_ast(r"model M Real 'a\tb'=1; end M;", "M.mo").is_ok());
}

#[test]
fn embedded_quotes_are_string_data() {
    let source = r#"model M
      constant String s="\"x\"";
      Real x=time;
    equation
      assert(s == "\"x\"", "quoted string corrupted");
    end M;"#;
    assert_eq!(simulate_scalar(source, "x"), 1.0);
    let tree = Compiler::new()
        .model("M")
        .compile_str(source, "M.mo")
        .unwrap();
    let binding = tree
        .flat
        .variables
        .get(&rumoca_core::VarName::new("s"))
        .unwrap()
        .binding
        .as_ref()
        .unwrap();
    assert!(
        matches!(binding, rumoca_core::Expression::Literal { value: rumoca_core::Literal::String(value), .. } if value == "\"x\""),
        "{binding:?}"
    );
}

#[test]
fn evaluated_unit_metadata_and_empty_overrides_are_not_source_spelling() {
    use rumoca_core::VarName;
    let source = r#"model M
        constant String unitName="m/s";
        type L=Real(unit=unitName);
        L x=time;
        L y(unit="")=time;
    end M;"#;
    let compiled = Compiler::new()
        .model("M")
        .compile_str(source, "M.mo")
        .unwrap();
    assert_eq!(
        compiled
            .flat
            .variables
            .get(&VarName::new("x"))
            .unwrap()
            .unit
            .as_deref(),
        Some("m/s")
    );
    assert_eq!(
        compiled
            .flat
            .variables
            .get(&VarName::new("y"))
            .unwrap()
            .unit
            .as_deref(),
        Some("")
    );
    for invalid in [
        r#"model M constant String u="not!valid"; type L=Real(unit=u); L x=time; end M;"#,
        r#"model M Real x(unit="J/kg"+"/K")=time; end M;"#,
    ] {
        let error = Compiler::new()
            .model("M")
            .compile_str(invalid, "M.mo")
            .expect_err("effective unit must be validated");
        assert!(format!("{error:?}").contains("ET010"), "{error:?}");
    }
}

#[test]
fn sibling_redeclarations_compare_corresponding_conditions_and_default_variability() {
    let cases = [
        (
            "parameter Boolean has=true; Real y=1 if has;",
            "parameter Boolean has=true; Real y=1 if has;",
            true,
        ),
        (
            "parameter Boolean has=true; Real y=1 if has;",
            "parameter Boolean has=true; Real y=1 if not has;",
            false,
        ),
        ("parameter Real v=1;", "Real v=1;", false),
        ("Real v=1;", "Real v=2;", true),
    ];
    for (a, b, valid) in cases {
        let source = format!(
            r#"model M
            block Common end Common;
            block Base extends Common; {a} end Base;
            block Bad extends Common; {b} end Bad;
            model Holder replaceable Base b; end Holder;
            model Use extends Holder(redeclare Bad b); end Use;
            Use u;
        end M;"#
        );
        let result = Compiler::new().model("M").compile_str(&source, "M.mo");
        if valid {
            result.expect("corresponding interfaces must be compatible");
        } else {
            let error = result.expect_err("incompatible sibling must be refused");
            assert!(format!("{error:?}").contains("EI027"), "{error:?}");
        }
    }
}

#[test]
fn enumeration_wildcard_and_explicit_empty_survive_ast_roundtrip() {
    use rumoca_ir_ast::EnumDefinition;
    let source = "type A=enumeration(:); type B=enumeration(); type C=enumeration(a,b);";
    let parsed = rumoca_phase_parse::parse_to_ast(source, "Enums.mo").unwrap();
    let emitted = parsed.to_modelica();
    let reparsed = rumoca_phase_parse::parse_to_ast(&emitted, "Enums.mo").unwrap();
    for tree in [parsed, reparsed] {
        assert!(matches!(
            &tree.classes["A"].enumeration,
            Some(EnumDefinition::Wildcard)
        ));
        assert!(
            matches!(&tree.classes["B"].enumeration, Some(EnumDefinition::Explicit(literals)) if literals.is_empty())
        );
        assert!(
            matches!(&tree.classes["C"].enumeration, Some(EnumDefinition::Explicit(literals)) if literals.len() == 2)
        );
    }
}

#[test]
fn deferred_connection_guard_cannot_union_exclusive_branches() {
    let prefix = "connector C Real p; flow Real f; end C; model T C c; end T;";
    let bad = format!(
        "{prefix} model M parameter Boolean choose(fixed=false); T a,b,c; initial equation choose=true; equation a.c.p=1; b.c.f=0; c.c.f=0; if choose then connect(a.c,b.c); else connect(a.c,c.c); end if; end M;"
    );
    let error = Compiler::new()
        .model("M")
        .compile_str(&bad, "M.mo")
        .expect_err("the topology is not determined during translation");
    assert!(
        format!("{error:?}").contains("translation-time selected branch"),
        "{error:?}"
    );

    let good = format!(
        "{prefix} model M parameter Boolean choose=true; T a,b; equation a.c.p=1; b.c.f=0; if choose then connect(a.c,b.c); else connect(a.c,b.c); end if; end M;"
    );
    assert_eq!(simulate_scalar(&good, "b.c.p"), 1.0);
    assert_eq!(
        simulate_scalar(
            "model M Real x; equation if time<0.5 then x=1; else x=2; end if; end M;",
            "x"
        ),
        2.0
    );
}

#[test]
fn sibling_enumeration_interfaces_must_keep_literal_order() {
    let source = r#"model M
        type EA=enumeration(a,b);
        type EBad=enumeration(b,a);
        block Common end Common;
        block Base extends Common; EA e=EA.a; end Base;
        block Bad extends Common; EBad e=EBad.a; end Bad;
        model Holder replaceable Base b; end Holder;
        model Use extends Holder(redeclare Bad b); end Use;
        Use u;
    end M;"#;
    let error = Compiler::new()
        .model("M")
        .compile_str(source, "M.mo")
        .expect_err("common base must not hide mismatched enumeration order");
    assert!(format!("{error:?}").contains("EI027"), "{error:?}");
}

#[test]
fn compact_connect_family_must_validate_every_coordinate_before_pairing() {
    let source = |last| {
        format!(
            r#"connector C Real p; flow Real f; end C;
        model T C c; end T;
        model M T a[2], b[2];
        equation
          for i in 1:{last} loop connect(a[i].c,b[i].c); end for;
          a[1].c.p=1; a[2].c.p=2; b[1].c.f=0; b[2].c.f=0;
        end M;"#
        )
    };
    assert_eq!(simulate_scalar(&source(2), "b[1].c.p"), 1.0);
    assert_eq!(simulate_scalar(&source(2), "b[2].c.p"), 2.0);
    let bad = Compiler::new()
        .model("M")
        .compile_str(&source(3), "M.mo")
        .expect_err("the third family coordinate has no declared array element");
    assert!(format!("{bad:?}").contains("invalid subscripts"), "{bad:?}");
}

#[test]
fn shadowed_cardinality_and_integer_calls_keep_user_semantics() {
    let pass = r#"model M
      function cardinality input Real x; output Integer y; algorithm y:=42; end cardinality;
      Real x=time;
    equation
      assert(cardinality(x)==42,"user cardinality was not called");
    end M;"#;
    assert_eq!(simulate_scalar(pass, "x"), 1.0);

    let fail = r#"model M
      function integer input Real x; output Integer y; algorithm y:=42; end integer;
      Real x=time;
    equation
      assert(integer(0)==0,"user integer must fail assertion");
    end M;"#;
    let compiled = Compiler::new()
        .model("M")
        .compile_str(fail, "M.mo")
        .unwrap();
    let error = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..Default::default()
        },
    )
    .expect_err("a user-defined integer call must not be replaced by the predefined operator")
    .to_string();
    assert!(
        error.contains("user integer must fail assertion"),
        "{error}"
    );
}

#[test]
fn instance_name_operator_uses_resolved_declaration() {
    let source = r#"model M
      function getInstanceName output String result;
      algorithm result := "custom"; end getInstanceName;
      Real x=time;
    equation assert(getInstanceName()=="custom","shadowed getInstanceName");
    end M;"#;
    assert_eq!(simulate_scalar(source, "x"), 1.0);
    // A real predefined call in model scope must still lower to the instance.
    let positive = r#"model M Real x=time;
    equation assert(getInstanceName()=="M","predefined instance name"); end M;"#;
    assert_eq!(simulate_scalar(positive, "x"), 1.0);
}

#[test]
fn primitive_names_are_reserved_and_enum_conversion_is_legal() {
    let user = r#"model M
      function Integer input Real x; output Real y; algorithm y:=42; end Integer;
      Real x=time;
    equation assert(Integer(0)==42,"shadowed Integer");
    end M;"#;
    let error = rumoca_phase_parse::parse_to_ast(user, "M.mo").unwrap_err();
    assert!(
        error
            .to_string()
            .contains("Cannot redeclare predefined type 'Integer'"),
        "{error}"
    );
    for name in ["Integer", "Real", "Boolean", "String"] {
        for element in [
            format!("Real {name}=time;"),
            format!("type E=enumeration({name});"),
        ] {
            let source = format!("model M {element} end M;");
            let error = rumoca_phase_parse::parse_to_ast(&source, "M.mo").unwrap_err();
            assert!(
                error
                    .to_string()
                    .contains(&format!("Cannot redeclare predefined type '{name}'")),
                "{error}"
            );
        }
    }
    let duplicate = "model M type E=enumeration(a,a); end M;";
    let error = rumoca_phase_parse::parse_to_ast(duplicate, "M.mo").unwrap_err();
    assert!(
        error
            .to_string()
            .contains("Duplicate enumeration literal 'a'"),
        "{error}"
    );
    let predefined = r#"model M type E=enumeration(a,b);
      Real x=time;
    equation assert(Integer(E.b)==2,"enumeration index conversion");
    end M;"#;
    assert_eq!(simulate_scalar(predefined, "x"), 1.0);
}

#[test]
fn unresolved_qualified_intrinsic_spelling_cannot_reach_flatten() {
    let bad = r#"model M Real x; equation x=Missing.sin(time); end M;"#;
    let error = Compiler::new()
        .model("M")
        .compile_str(bad, "M.mo")
        .expect_err("the source call must resolve before an intrinsic can be minted");
    assert!(format!("{error:?}").contains("ER002"), "{error:?}");
    assert!(
        (simulate_scalar("model M Real x=sin(time); end M;", "x") - 1.0_f64.sin()).abs() < 1e-6
    );
}

#[test]
fn derived_types_retain_distinct_modified_package_selections() {
    let declarations = "package P constant Integer k=1; model T Real v=k; end T; end P;
                        package A extends P(k=2); end A; package B extends P(k=3); end B;";
    for route in [
        "A.T a; B.T b;",
        "B.T b; A.T a;",
        "model U=A.T; model V=B.T; U a; V b;",
        "model U extends A.T; end U; model V extends B.T; end V; V b; U a;",
        "import U=A.T; import V=B.T; U a; V b;",
        "import U=A.T; model V=U; V a; B.T b;",
    ] {
        let source = format!(
            "{declarations} model M {route} P.T c; output Real y=a.v+10*b.v+100*c.v; end M;"
        );
        assert_eq!(simulate_scalar(&source, "y"), 132.0, "{route}");
    }
}

fn connector_selection(function: &str, connection: &str) -> String {
    format!(
        "connector C Real p; flow Real f; end C; model T C c; end T;
        model M {function} T a[2],b; output Real y=b.c.p;
        equation a[1].c.p=1; a[2].c.p=2; b.c.f=0; {connection} end M;"
    )
}

#[test]
fn structural_indices_call_the_resolved_function() {
    let local = "function div input Integer a; input Integer b; output Integer i;
        algorithm i:=1; end div;";
    for (function, index, expected) in [
        (local, "div(4,2)", 1.0),
        (local, ".div(4,2)", 2.0),
        ("", "div(4,2)", 2.0),
    ] {
        for connection in [
            format!("connect(a[{index}].c,b.c);"),
            format!("for j in {index}:{index} loop connect(a[j].c,b.c); end for;"),
        ] {
            let source = connector_selection(function, &connection);
            assert_eq!(simulate_scalar(&source, "y"), expected, "{source}");
        }
    }
}

#[test]
fn connection_selection_preserves_index_type_and_rank() {
    for (index, expected) in [("end", 2.0), ("end-1", 1.0), ("1+1", 2.0)] {
        let source = connector_selection("", &format!("connect(a[{index}].c,b.c);"));
        assert_eq!(simulate_scalar(&source, "y"), expected, "{index}");
    }
    for (index, code) in [
        ("4/2", "EI004"),
        ("2^1", "EI004"),
        ("2.0", "EI004"),
        ("2,:", "EI005"),
        ("2,:,:", "EI005"),
    ] {
        let source = connector_selection("", &format!("connect(a[{index}].c,b.c);"));
        let error = Compiler::new()
            .model("M")
            .compile_str(&source, "M.mo")
            .expect_err("illegal source selection");
        assert!(format!("{error:?}").contains(code), "{index}: {error:?}");
    }
}

#[test]
fn pure_string_comparisons_keep_false_assertions() {
    let source = r#"model M function label input String s; output String y;
        algorithm y:=s+"-tag"; end label; Real x=time;
        equation assert(label("user")=="wrong","label did not match"); end M;"#;
    let compiled = Compiler::new()
        .model("M")
        .compile_str(source, "M.mo")
        .unwrap();
    let error = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.1),
            ..Default::default()
        },
    )
    .expect_err("false String relation must fail")
    .to_string();
    assert!(error.contains("label did not match"), "{error}");
}

#[test]
fn an_integral_value_does_not_prove_the_declared_index_type() {
    for (declaration, index) in [
        ("parameter Real q=2;", "q"),
        ("function q output Real y; algorithm y:=2; end q;", "q()"),
        ("", "if true then 4/2 else 2.0"),
        ("", "div(4/1,2)"),
    ] {
        let source = connector_selection(declaration, &format!("connect(a[{index}].c,b.c);"));
        let error = Compiler::new()
            .model("M")
            .compile_str(&source, "M.mo")
            .expect_err("index has Real type");
        let message = format!("{error:?}");
        assert!(
            message.contains("ET009") && message.contains("Real"),
            "{index}: {message}"
        );
    }
}

#[test]
fn range_end_uses_the_axis_of_the_selected_member() {
    let source = "connector O=output Real; connector I=input Real;
        block S O o[2]={1,2}; end S; block D I u[2]; end D;
        model M S a; D b; output Real y=b.u[2]; equation connect(a.o[1:end],b.u); end M;";
    assert_eq!(simulate_scalar(source, "y"), 2.0);
}

#[test]
fn attribute_expressions_follow_the_selected_declaration_and_instance() {
    let source = r#"package P constant String u="m"; type L=Real(unit=u,displayUnit=u,quantity="Q"+u); end P;
        package A extends P(u="s"); end A;
        package B extends P(u="kg"); end B;
        model M import T=A.L; type V=B.L;
        constant String u="K";
        model W constant String u="s"; Real x(unit=u)=time; end W;
        T x=time; V y=time; P.L z=time; W w(x(unit=u)); end M;"#;
    let compiled = Compiler::new()
        .model("M")
        .compile_str(source, "M.mo")
        .unwrap();
    for (key, unit) in [("x", "s"), ("y", "kg"), ("z", "m"), ("w.x", "K")] {
        let var = &compiled.flat.variables[&rumoca_core::VarName::new(key)];
        assert_eq!(var.unit.as_deref(), Some(unit), "{key}");
        if key != "w.x" {
            assert_eq!(var.display_unit.as_deref(), Some(unit), "{key}");
            assert_eq!(var.quantity, Some(format!("Q{unit}")), "{key}");
        }
    }
    let source = r#"package P constant String u="bad!"; type L=Real(unit=u); end P;
        model M constant String u="m"; P.L x=time; end M;"#;
    require_frontend_diagnostic(source, "ET010");
}

fn require_frontend_diagnostic(source: &str, code: &str) {
    let err = Compiler::new()
        .model("M")
        .compile_str(source, "M.mo")
        .expect_err("illegal source");
    let text = format!("{err:?}");
    assert!(text.contains(code), "{source}: {text}");
}

#[test]
fn nested_interfaces_final_bindings_and_indexed_conditions_are_checked() {
    let condition = "parameter Boolean has[2]={true,false}; Real v=1 if has[1];";
    for (base, replacement, valid) in [
        ("R v;", "S v;", false),
        ("R v;", "Real v=2;", false),
        ("R v;", "T v;", true),
        ("parameter E v=E.a;", "E v=E.b;", false),
        ("final parameter Real v=1;", "parameter Real v=1;", false),
        (
            "final parameter Real v=1;",
            "final parameter Real v=2;",
            false,
        ),
        (
            "final parameter Real v=1;",
            "final parameter Real v=1;",
            true,
        ),
        (condition, condition, true),
        (
            condition,
            "parameter Boolean has[2]={true,false}; Real v=1 if has[2];",
            false,
        ),
    ] {
        let source = format!(
            "model M type E=enumeration(a,b);
        record R Real x=1; end R; record S Boolean x=true; end S; record T Real x=2; end T;
        block Common end Common; block Base extends Common; {base} end Base;
        block Bad extends Common; {replacement} end Bad;
        model Holder replaceable Base b; end Holder;
        model Use extends Holder(redeclare Bad b); end Use; Use u; end M;"
        );
        if valid {
            Compiler::new()
                .model("M")
                .compile_str(&source, "M.mo")
                .unwrap();
        } else {
            require_frontend_diagnostic(&source, "EI027");
        }
    }
}

#[test]
fn active_powers_respect_the_declared_exponent_domain() {
    for expr in [
        "0.0^0.0",
        "0 .^ 0.0",
        "0^(-1)",
        "(-1.0)^0.5",
        "if false then 1.0 else 0.0^0.0",
    ] {
        require_frontend_diagnostic(&format!("model M output Real y={expr}; end M;"), "EF041");
    }
    require_frontend_diagnostic(
        "model M constant Real k=0; output Real y=0^k; end M;",
        "EF041",
    );
    require_frontend_diagnostic("model M output Real y; equation y=0.0^0.0; end M;", "EF041");
    for (expr, expected) in [
        ("0.0^0", 1.0),
        ("0^0.5", 0.0),
        ("(-2.0)^3", -8.0),
        ("if true then 3.0 else 0.0^0.0", 3.0),
        ("if time<2 then 3.0 else 0.0^0.0", 3.0),
    ] {
        assert_eq!(
            simulate_scalar(&format!("model M output Real y={expr}; end M;"), "y"),
            expected
        );
    }
}

#[test]
fn enumeration_assignment_and_state_selection_use_ordered_literal_lists() {
    let good = "model M type E=enumeration(a,b); type F=enumeration(a,b); constant E x=F.b; output Real y=Integer(x); end M;";
    assert_eq!(simulate_scalar(good, "y"), 2.0);
    require_frontend_diagnostic(
        &good.replace("F=enumeration(a,b)", "F=enumeration(b,a)"),
        "ET002",
    );
    for decl in [
        "StateSelect",
        "enumeration(never,avoid,default,prefer,always)",
    ] {
        let source = format!("model M type S={decl}; Real x(stateSelect=S.prefer)=time; end M;");
        let compiled = Compiler::new()
            .model("M")
            .compile_str(&source, "M.mo")
            .unwrap();
        assert_eq!(
            compiled.flat.variables[&rumoca_core::VarName::new("x")].state_select,
            rumoca_core::StateSelect::Prefer
        );
    }
    require_frontend_diagnostic(
        "model M type S=enumeration(avoid,never,default,prefer,always); Real x(stateSelect=S.prefer)=time; end M;",
        "EI032",
    );
}

#[test]
fn ordinary_indices_are_checked_before_flatten_with_their_own_axis() {
    let source = |expression: &str| {
        format!(
            "model M constant Real a[2]={{1,2}}; constant Integer b[3]={{2,2,1}}; constant Real m[2,3]=[1,2,3;4,5,6]; output Real y={expression}; end M;"
        )
    };
    for invalid in [
        "a[1+2]",
        "a[-1]",
        "a[(3)]",
        "a[end+1]",
        "a[end-2]",
        "a[(3-1)*2]",
        "m[end+1,1]",
        "m[1,end+1]",
        "a[b[end+1]]",
        "sum(a[{1,end+1}])",
        "sum(a[1:2:3])",
        "sum(a[end:-1:0])",
        "if true then a[1+2] else 2",
        "if false then a[1.0] else 2",
        "if false then a[1,1] else 2",
    ] {
        require_frontend_diagnostic(&source(invalid), "ET009");
    }
    for (legal, expected) in [
        ("a[end-1]", 1.0),
        ("a[(1+2)-1]", 2.0),
        ("m[end,end]", 6.0),
        ("a[b[end]]", 1.0),
        ("sum(a[{end,1}])", 3.0),
        ("sum(a[1:3:3])", 1.0),
        ("sum(a[3:2])", 0.0),
        ("sum(a[end:-1:1])", 3.0),
        ("sum(a[:])", 3.0),
        ("if false then a[1+2] else 2", 2.0),
    ] {
        assert_eq!(simulate_scalar(&source(legal), "y"), expected, "{legal}");
    }
}

#[test]
fn bounds_require_an_actual_iteration_but_types_do_not() {
    let model = |body: &str| {
        format!(
            "model M constant Real a[2]={{10,20}}; final parameter Integer n=0; output Real y{body} end M;"
        )
    };
    for range in ["1:0", "0:-1:1", "1:n", "1:1, j in 1:0"] {
        let body = format!("; algorithm y:=7; for i in {range} loop y:=a[end+1]; end for;");
        assert_eq!(simulate_scalar(&model(&body), "y"), 7.0, "{range}");
    }
    for (body, value) in [
        ("=sum({a[end+1] for i in 1:0});", 0.0),
        (
            "=7; Real r[0]; equation for i in 1:0 loop r[i]=a[end+1]; end for;",
            7.0,
        ),
        ("=sum({a[end] for i in 1:1});", 20.0),
    ] {
        assert_eq!(simulate_scalar(&model(body), "y"), value);
    }
    for body in [
        "=sum({a[end+1] for i in 1:1});",
        "=sum({a[true] for i in 1:0});",
        "=sum({a[1,1] for i in 1:0});",
        "=7; Real r[1]; equation for i in 1:1 loop r[i]=a[end+1]; end for;",
        "; algorithm y:=7; for i in 1:0 loop y:=a[end+1]; end for; y:=a[end+1];",
    ] {
        require_frontend_diagnostic(&model(body), "ET009");
    }
}

#[test]
fn end_uses_the_nearest_declared_index_domain() {
    let model = |index: &str| {
        format!(
            "model M type E=enumeration(low,high); constant Real a[E]={{10,20}}; constant Integer b[2]={{1,2}}; output Real y={index}; end M;"
        )
    };
    for illegal in [
        "a[end-1]",
        "a[end+0]",
        "a[end*1]",
        "a[E.high+0]",
        "(a)[end-1]",
        "if false then a[end+0] else 1",
    ] {
        require_frontend_diagnostic(&model(illegal), "ET002");
    }
    for (index, expected) in [("a[end]", 20.0), ("a[E.low]", 10.0), ("b[end-1]", 1.0)] {
        assert_eq!(simulate_scalar(&model(index), "y"), expected, "{index}");
    }
}

#[test]
fn closed_builtin_domains_respect_selection_and_declaration_identity() {
    let der =
        |expr: &str| format!("model M Real x(start=0, fixed=true); equation der(x)={expr}; end M;");
    for bad in [
        "sqrt(-1.0)",
        "sqrt(1.0-2.0)",
        "log(0.0)",
        "log10(-1)",
        "asin(-1.1)",
        "acos(1.1)",
    ] {
        require_frontend_diagnostic(&der(bad), "ET012");
        require_frontend_diagnostic(&der(&format!("if true then {bad} else 2.0")), "ET012");
        assert_eq!(
            simulate_scalar(
                &format!("model M output Real y=if false then {bad} else 2.0; end M;"),
                "y"
            ),
            2.0
        );
    }
    require_frontend_diagnostic(
        "model M constant Real k=sqrt(-1.0); output Real y=k; end M;",
        "ET012",
    );
    require_frontend_diagnostic(&der("if false then sqrt(true) else 2.0"), "ET002");
    for valid in [
        "sqrt(0.0)",
        "sqrt(4.0)",
        "acos(1.0)",
        "asin(-1.0)",
        "log(1.0)",
        "log10(1.0)",
        "if noEvent(x>=0) then sqrt(x) else 0.0",
    ] {
        Compiler::new()
            .model("M")
            .compile_str(&der(valid), "M.mo")
            .unwrap();
    }
    assert_eq!(
        simulate_scalar(
            "model M package P function sqrt input Real x; output Real y; algorithm y:=-x; end sqrt; end P; output Real y=P.sqrt(-1.0); end M;",
            "y"
        ),
        1.0
    );
}
