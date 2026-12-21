//! Elements of one discrete array written by separate same-tick owners.
//!
//! The same-tick schedule keys producer ownership by whole variable, so two
//! owners of elements of one array cannot be ordered yet. That is a model
//! shape Solve lowering does not support, and it is refused as one: not as a
//! broken internal contract.

const SOURCE: &str = r#"
model ElemNoIf
  Integer v[2](each start = 0);
equation
  when sample(0, 0.1) then
    v[1] = pre(v[1]) + 1;
    v[2] = 2*v[1];
  end when;
end ElemNoIf;
"#;

#[test]
fn two_same_tick_owners_of_one_array_are_refused_as_unsupported() {
    let compiled = rumoca::Compiler::new()
        .model("ElemNoIf")
        .compile_str(SOURCE, "ElemNoIf.mo")
        .unwrap_or_else(|error| panic!("the model compiles to a DAE: {error:?}"));
    let error = rumoca_sim::lower_solve_problem(&compiled.dae)
        .expect_err("element owners of one array are not ordered on one tick yet");
    let message = error.to_string();
    assert_eq!(error.code(), "EL005", "{message}");
    assert!(
        message.starts_with("DAE system is not computable:")
            && message.contains("selected discrete-value array `v`")
            && message.contains("element-aware producer ownership"),
        "the refusal says what is unsupported, not that a contract broke: {message}"
    );
    let span = error
        .source_span()
        .unwrap_or_else(|| panic!("the refusal carries a source span: {message}"));
    let text = &SOURCE[span.start.0..span.end.0];
    assert!(
        text.contains("v["),
        "the span points at an owner of `v`, got {text:?}"
    );
}
