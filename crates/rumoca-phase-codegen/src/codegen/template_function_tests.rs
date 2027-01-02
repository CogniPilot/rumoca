//! Documented behavior of the shared template filters and functions.

use super::*;

fn render(template: &str, context: Value) -> Result<String, CodegenError> {
    render_inline(template, |tmpl| Ok(tmpl.render(context)?))
}

fn var(name: &str) -> rumoca_core::Expression {
    rumoca_core::Expression::VarRef {
        name: rumoca_core::Reference::generated(name),
        subscripts: Vec::new(),
        span: rumoca_core::Span::DUMMY,
    }
}

fn binary(op: rumoca_core::OpBinary, lhs: &str, rhs: &str) -> Value {
    Value::from_serialize(rumoca_core::Expression::Binary {
        op,
        lhs: Box::new(var(lhs)),
        rhs: Box::new(var(rhs)),
        span: rumoca_core::Span::DUMMY,
    })
}

#[test]
fn name_and_dimension_filters_follow_their_documented_examples() {
    let rendered = render(
        r#"{{ "Modelica.Math.sin" | last_segment }};{{ [4, 3] | product }};{{ [] | product }};{{ 7 | product }}"#,
        minijinja::context! {},
    )
    .expect("name and dimension filters render");
    assert_eq!(rendered, "sin;12;1;1");
    let overflow = render(
        "{{ [9223372036854775807, 2] | product }}",
        minijinja::context! {},
    )
    .expect_err("an overflowing extent product is refused");
    assert!(overflow.to_string().contains("overflows"), "{overflow}");
}

#[test]
fn source_ref_maps_one_based_flat_indices_to_row_major_subscripts() {
    let rendered = render(
        r#"{{ source_ref("x", [4], 3) }};{{ source_ref("leg.f", [4, 3], 4) }};{{ source_ref("leg.f", [4, 3], 12) }};{{ source_ref("s", [], 5) }}"#,
        minijinja::context! {},
    )
    .expect("source references render");
    assert_eq!(rendered, "x[3];leg.f[2,1];leg.f[4,3];s");
    for (template, reason) in [
        (r#"{{ source_ref("x", [4], 0) }}"#, "one-based"),
        (r#"{{ source_ref("x", [4], 5) }}"#, "exceeds dimensions"),
        (r#"{{ source_ref("x", [4], "two") }}"#, "is not numeric"),
    ] {
        let error = render(template, minijinja::context! {}).expect_err(template);
        assert!(error.to_string().contains(reason), "{template}: {error}");
    }
}

#[test]
fn event_indicators_render_relations_as_signed_residuals() {
    let context = minijinja::context! {
        less => binary(rumoca_core::OpBinary::Lt, "a", "b"),
        greater_equal => binary(rumoca_core::OpBinary::Ge, "c", "d"),
        sum => binary(rumoca_core::OpBinary::Add, "a", "b"),
    };
    let rendered = render(
        "{{ render_event_indicator(less, {}) }};{{ render_event_indicator(greater_equal, {}) }};{{ render_event_indicator(sum, {}) }}",
        context,
    )
    .expect("event indicators render");
    let [less, greater_equal, sum] = rendered.split(';').collect::<Vec<_>>()[..] else {
        panic!("three indicators render: {rendered}");
    };
    assert_eq!(less, "((a) - (b))");
    assert_eq!(greater_equal, "((c) - (d))");
    assert!(
        !sum.starts_with("(("),
        "a non-relational expression renders as itself: {sum}"
    );
}

#[test]
fn public_templates_keep_the_inline_root_local_to_one_render() {
    let model = flat::Model::new();
    let input = CodegenInput::Flat(&model, None);
    // A nested include resolves the current root with its own model and local state.
    let first = r#"{% if nested is defined %}{{ model_name }}{% else %}{% set nested = true %}{% include "inline" %}{% endif %}"#;
    let second = r#"{% if nested is defined %}{{ ir_kind }}{% else %}{% set nested = true %}{% include "inline" %}{% endif %}"#;
    assert_eq!(
        render_flat_template_with_name(&model, first, "Decay").unwrap(),
        "Decay"
    );
    assert_eq!(render_template_for_input(input, second).unwrap(), "flat");
    let error = render_template_for_input(input, "{{ model_name }}").unwrap_err();
    assert!(error.to_string().contains("undefined"), "{error}");
    assert_eq!(
        render_flat_template_with_name(&model, first, "Tensor").unwrap(),
        "Tensor"
    );
}

#[test]
fn bulk_symbol_index_uses_exact_keys_and_keeps_strict_maps_authoritative() {
    let expr = Value::from_serialize(var("h.red"));
    let input = minijinja::context! {expr => expr};
    let source = r#"{% set rows = symbol_index([["h.red", "last"], ["H.Red", "first"], ["h.Red", "middle"]] | sort(attribute="0", case_sensitive=true)) -%}
{{ symbol(rows, "H.Red") }} {{ symbol(rows, "h.Red") }} {{ render_expr(expr, {"literal_symbols": rows}) }}"#;
    assert_eq!(render(source, input.clone()).unwrap(), "first middle last");
    for invalid in [
        r#"{{ symbol(symbol_index([["h.red", "other"]]), "h.Red") }}"#,
        r#"{{ render_expr(expr, {"symbols": {}, "literal_symbols": symbol_index([["h.red", "other"]])}) }}"#,
        r#"{{ render_expr(expr, {"literal_symbols": [["h.red", "other"]]}) }}"#,
        r#"{{ symbol([["h.red", "other"]], "h.Red") }}"#,
        r#"{{ symbol([["h.red", ""]], "h.red") }}"#,
        r#"{{ render_expr(expr, {"symbols": {}, "literal_symbols": [["h.red", "other"]]}) }}"#,
    ] {
        render(invalid, input.clone()).expect_err("a missing or empty symbol must be refused");
    }
}

#[test]
fn checked_symbol_index_validates_the_entire_input_before_lookup() {
    assert_eq!(
        render("{{ symbol_index([]) | length }}", minijinja::context! {}).unwrap(),
        "0"
    );
    for rows in [
        r#""ab""#,
        r#"{"a":"b"}"#,
        r#"["ab"]"#,
        r#"[["a"]]"#,
        r#"[["a","A","extra"]]"#,
        r#"[["","A"]]"#,
        r#"[["a",""]]"#,
        r#"[[42,"A"]]"#,
        r#"[["a",42]]"#,
        r#"[["a","A"],["a","B"]]"#,
        r#"[["b","B"],["a","A"]]"#,
        r#"[["a","A"],["b","B"],["c",""]]"#,
    ] {
        let source = format!("{{% set unused = symbol_index({rows}) %}}");
        render(&source, minijinja::context! {}).expect_err("malformed index accepted");
    }
}
