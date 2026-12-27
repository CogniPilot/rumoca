use rumoca_compile::compile::{Session, SessionConfig};

/// What this fixture ACTUALLY covers: `ModelicaStandardTables` is not in this
/// workspace and the session is built with no source root, so the model is
/// rejected by NAME RESOLUTION — `unresolved function call` — and never
/// reaches any table semantics at all.
///
/// The old assertion accepted any error containing "function", "unsupported"
/// OR "unresolved", which nearly every compiler diagnostic satisfies, so the
/// gap was invisible. It is pinned below so the fixture states its real
/// subject.
///
/// COVERAGE HOLE (not fixed here — no production change in this slice): the
/// external-table semantics this test is named for have no coverage anywhere.
/// A real test needs a fixture whose `ModelicaStandardTables` call RESOLVES
/// (a stub package or a loaded MSL source root) so the external-function
/// rejection is the diagnostic under test.
#[test]
fn unsupported_external_table_semantics_are_rejected_early() {
    let mut session = Session::new(SessionConfig::default());
    session
        .add_document(
            "table.mo",
            r#"
model TableUse
  Real y;
equation
  y = ModelicaStandardTables.CombiTable1D.getTable1DValue(1, 1, 0.0);
end TableUse;
"#,
        )
        .expect("fixture parses");
    let error = session
        .compile_model("TableUse")
        .expect_err("unsupported external table call must not become a plausible simulation");
    assert_eq!(
        error.to_string(),
        "Resolve errors: unresolved function call: \
         'ModelicaStandardTables.CombiTable1D.getTable1DValue'",
    );
}

/// Each cell inherits the same 29-row parameter table through the stack
/// record. Passing that record through a component must preserve both the
/// dimensions and the values of the inner table.
#[test]
fn nested_cell_arrays_preserve_the_complete_ocv_table() {
    let root = rumoca_core::required_msl_root(env!("CARGO_MANIFEST_DIR"));
    let compiled = rumoca::Compiler::new()
        .model("CellTable")
        .source_root(root.to_string_lossy().as_ref())
        .compile_str_dae(include_str!("../fixtures/CellTable.mo"), "CellTable.mo")
        .expect("the battery cell table resolves through both parameter bindings");
    let result = rumoca_sim::simulate_dae_with_diagnostics(
        &compiled.dae,
        &rumoca_sim::SimOptions {
            t_end: 0.9,
            dt: Some(0.05),
            ..Default::default()
        },
    )
    .expect("both tables can be evaluated");

    // MSL TransientData.ExampleData knots at SOC = 0.10, 0.50 and 1.00.
    for path in ["direct", "group.cells"] {
        for i in 1..=2 {
            let name = format!("{path}[{i},1].fraction");
            let column = result.names.iter().position(|v| v == &name).unwrap();
            for (index, expected) in [(0, 0.761), (8, 0.835), (18, 1.0)] {
                let actual = result.data[column][index];
                assert!(
                    (actual - expected).abs() < 1e-12,
                    "{name} at {} returned {actual}, expected {expected}",
                    result.times[index]
                );
            }
        }
    }
}
