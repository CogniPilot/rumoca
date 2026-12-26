//! Element ownership for algebraic intermediates and discrete arrays at one tick.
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

#[test]
fn disjoint_affine_slices_of_an_algebraic_intermediate_refresh_on_each_tick() {
    let source = r#"
model SampledSlices
  discrete Real pulse(start=0, fixed=true);
  discrete output Real total(start=0, fixed=true);
  Real signal[2], target[10];
equation
  when sample(0.125, 0.125) then
    total = target[3] + 10 * target[8];
  end when;
  for k in 1:2 loop
    signal[k] = k * pulse;
    target[5*k-4:5*k] = {0, 0, signal[k], 0, 0};
  end for;
  when sample(0.125, 0.125) then
    pulse = pre(pulse) + 1;
  end when;
end SampledSlices;
"#;
    let compiled = rumoca::Compiler::new()
        .model("SampledSlices")
        .compile_str(source, "SampledSlices.mo")
        .unwrap();
    let mut session = rumoca_sim::SimulationSession::new(
        &compiled.dae,
        rumoca_sim::SimOptions {
            t_end: 0.375,
            dt: Some(0.125),
            ..Default::default()
        },
    )
    .unwrap();
    for (time, total) in [(0.125, 21.0), (0.25, 42.0), (0.375, 63.0)] {
        session.advance_to(time).unwrap();
        assert_eq!(session.state().unwrap().values["total"], total);
    }
}
