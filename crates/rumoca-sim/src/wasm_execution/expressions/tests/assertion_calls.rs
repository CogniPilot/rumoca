//! An assertion whose condition is a pure call's Boolean result holds when the
//! call returns true, on the portable backend as on the reference.
use super::*;

const SOURCE: &str = r#"
function holds
  output Boolean ok;
algorithm
  ok := true;
end holds;

model AssertedCall
  Real x;
equation
  der(x) = 1;
  assert(holds(), "a call returning true failed its assertion");
end AssertedCall;
"#;

#[test]
fn an_assertion_on_a_pure_call_result_holds_on_the_portable_backend() {
    run_portable(SOURCE, "AssertedCall").unwrap();
}

#[test]
fn portable_event_transaction_stops_in_the_called_loop() {
    let source = r#"
function checkedSum
  input Integer bound;
  output Integer y=0;
algorithm
  for i in 1:3 loop
    assert(i <> bound, "interior iteration");
    y := y + i;
  end for;
  assert(y <> 6, "after the loop");
end checkedSum;

model SampledCheck
  parameter Integer bound=2;
  Integer result(start=-1, fixed=true);
algorithm
  when sample(0.0625, 0.125) then
    result := checkedSum(bound);
  end when;
end SampledCheck;
"#;
    for (bound, expected) in [(2, "interior iteration"), (4, "after the loop")] {
        let model = source.replace("bound=2", &format!("bound={bound}"));
        let error = run_portable(&model, "SampledCheck").expect_err("a check must fail");
        assert!(error.contains(expected), "{error}");
    }
}

fn run_portable(source: &str, name: &str) -> Result<rumoca_solver::SimResult, String> {
    let mut session = rumoca_compile::Session::new(Default::default());
    session.update_document("asserted_call.mo", source);
    let compiled = session.compile_model(name).unwrap();
    let opts = rumoca_solver::SimOptions {
        t_end: 0.1,
        ..Default::default()
    };
    let lowered =
        crate::lower_correlated_for_simulation_with_overrides(&compiled.dae, &opts).unwrap();
    let backend = admitted_native_execution_backend(&opts, lowered.model())
        .unwrap()
        .expect("the portable backend admits the model");
    let receipt = execution_receipt(&opts, lowered.model());
    let component = rumoca_phase_solve::fmi::finish_fmi_component(lowered).unwrap();
    let artifact =
        rumoca_solver::fmi_me::MeModelArtifact::new(component).with_execution_receipt(receipt);
    crate::rk45::simulate_artifact(artifact, &opts, Some(backend))
        .map_err(|error| error.to_string())
}
