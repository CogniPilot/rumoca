//! MLS §9.3: "Constants or parameters in connected components yield the
//! appropriate assert-statements to check that they have the same value."

use rumoca::Compiler;

fn source(slot_version: i64) -> String {
    format!(
        r#"
model Versioned
  connector Port
    constant Integer version = 1;
    output Real x;
  end Port;
  connector Slot
    constant Integer version = {slot_version};
    input Real x;
  end Slot;
  model Src
    Port p;
  equation
    p.x = time;
  end Src;
  model Snk
    Slot s;
    Real y;
  equation
    y = 2*s.x;
  end Snk;
  Src a;
  Snk b;
equation
  connect(a.p, b.s);
end Versioned;
"#
    )
}

fn simulate(slot_version: i64) -> Result<(), String> {
    let compiled = Compiler::new()
        .model("Versioned")
        .compile_str(&source(slot_version), "Versioned.mo")
        .map_err(|error| format!("{error:#}"))?;
    let mut session = rumoca_sim::SimulationSession::new(
        &compiled.dae,
        rumoca_sim::SimOptions {
            t_end: 0.1,
            dt: Some(0.05),
            ..Default::default()
        },
    )
    .map_err(|error| format!("{error:#}"))?;
    session
        .advance_to(0.1)
        .map_err(|error| format!("{error:#}"))
}

#[test]
fn connected_constants_that_differ_fail_their_assert_by_name() {
    let failure = simulate(2).expect_err("a version mismatch is refused");
    assert!(
        failure.contains("a.p.version and b.s.version must be equal"),
        "{failure}"
    );
}

#[test]
fn connected_constants_that_agree_simulate() {
    simulate(1).expect("matching versions simulate");
}
