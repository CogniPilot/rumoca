//! MLS 3.7 §§8.3.5, 11.2.7, 12.4.7. A function call without receivers
//! still executes on its when activation.

use rumoca::Compiler;
use rumoca_ir_dae::Dae;
use rumoca_sim::{SimOptions, SimResult, SimulationDiagnosticError, simulate_dae_with_diagnostics};

fn compile(declarations: &str, body: &str) -> std::sync::Arc<Dae> {
    compile_in("algorithm", declarations, body)
}

fn compile_in(section: &str, declarations: &str, body: &str) -> std::sync::Arc<Dae> {
    let source = format!(
        r#"model Observer
  function check
    input Real x;
    input Real limit = 0.4;
    output Boolean valid;
  algorithm
    valid := x < limit;
    assert(valid, "over limit", AssertionLevel.warning);
  end check;
  Real x(start=0, fixed=true);
  {declarations}
equation
  der(x) = 1;
{section}
  {body}
end Observer;"#,
    );
    Compiler::new()
        .model("Observer")
        .compile_str(&source, "Observer.mo")
        .expect("a when activation can discard every function result")
        .dae
}

fn simulate(dae: &Dae) -> Result<SimResult, SimulationDiagnosticError> {
    simulate_dae_with_diagnostics(
        dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.125),
            ..SimOptions::default()
        },
    )
}

fn warnings(result: &SimResult) -> Vec<(f64, &str)> {
    result
        .diagnostics
        .iter()
        .filter(|diagnostic| diagnostic.code == "WX001")
        .map(|diagnostic| (diagnostic.time, diagnostic.message.as_str()))
        .collect()
}

#[test]
fn a_when_equation_can_discard_a_result_and_retain_the_warning() {
    let dae = compile_in("", "", "when time >= 0.5 then check(x); end when;");
    assert_eq!(warnings(&simulate(&dae).unwrap()), [(0.5, "over limit")]);
}

fn procedure_file_names(model: &Dae) -> Vec<String> {
    model.inspect(|view| {
        let mut names = Vec::new();
        for (_, action) in view.event_actions() {
            let rumoca_ir_dae::EventActionOperation::Procedure { arguments, .. } =
                action.operation()
            else {
                continue;
            };
            let argument = view.expression(arguments.get(0).unwrap()).unwrap();
            let rumoca_ir_dae::ExpressionOperation::Literal(rumoca_ir_dae::DaeLiteral::String(
                file,
            )) = argument.operation()
            else {
                panic!("the procedure lost its literal argument")
            };
            names.push(file.clone());
        }
        names
    })
}

#[test]
fn no_result_calls_preserve_their_own_arguments_through_reconstruction() {
    for section in ["", "algorithm"] {
        let dae = compile_in(
            section,
            r#"impure function release
    input String fileName;
    external "C" ModelicaStreams_closeFile(fileName);
  end release;
  function index
    input Integer n;
    output Integer k;
  algorithm
    k := n + 1;
  end index;"#,
            r#"when sample(0.25, 0.5) then
    release("a.txt");
    check(x + index(1));
    release("b.txt");
  end when;"#,
        );
        let wire = serde_json::to_value(&*dae).unwrap();
        let replayed: Dae = serde_json::from_value(wire).unwrap();
        let rebuilt = rumoca_phase_structural::fold_constant_values(&replayed).unwrap();
        let model = rebuilt
            .as_ref()
            .expect("constant inner call forces a rebuild");
        assert_eq!(procedure_file_names(model), ["a.txt", "b.txt"]);
        let error = simulate(model).expect_err("Solve may not drop a file operation");
        assert_eq!(error.diagnostic_code(), "EL001");
        assert!(
            error.to_string().contains("ModelicaStreams_closeFile"),
            "{error}"
        );
    }
}

#[test]
fn sampled_call_reads_the_reaching_definition_on_the_selected_tick() {
    let dae = compile(
        "discrete Real held(start=0, fixed=true);",
        r#"when sample(0, 0.25) then
    held := x;
    if held > 0.6 then
      check(held);
    end if;
    held := 0;
  end when;"#,
    );
    let result = simulate(&dae).unwrap();
    assert_eq!(warnings(&result), [(0.75, "over limit")]);
}

#[test]
fn rising_edge_checks_arguments_even_if_the_body_ignores_the_input() {
    let dae = compile(
        r#"function ignore
    input Boolean b;
    output Real y;
  algorithm
    y := 1;
  end ignore;"#,
        "when time >= 0.5 then ignore(check(x)); end when;",
    );
    let result = simulate(&dae).unwrap();
    assert_eq!(warnings(&result), [(0.5, "over limit")]);
}

#[test]
fn a_constant_result_still_owns_its_sampled_invocation() {
    let dae = compile(
        r#"function ignore
    input Boolean b;
    output Integer y;
  algorithm
    y := 1;
  end ignore;"#,
        "when sample(0.25, 0.5) then ignore(ignore(true) == 1); ignore(check(1)); end when;",
    );
    let rebuilt = rumoca_phase_structural::fold_constant_values(&dae).unwrap();
    let folded = rebuilt.as_ref().expect("the inner value call folds");
    folded.inspect(|view| {
        let calls = (0..view.event_action_count())
            .map(|i| view.event_action(view.event_action_id(i).unwrap()).unwrap())
            .filter(|action| {
                matches!(
                    action.operation(),
                    rumoca_ir_dae::EventActionOperation::Invoke { .. }
                )
            })
            .count();
        assert_eq!(calls, 2);
    });
    // The runtime reports a warning once per site, on its first activation.
    assert_eq!(warnings(&simulate(folded).unwrap()), [(0.25, "over limit")]);
}

#[test]
fn a_rising_edge_does_not_keep_observing_a_warning() {
    let dae = compile("", "when time >= 0.25 then check(x); end when;");
    let result = simulate(&dae).unwrap();
    assert!(warnings(&result).is_empty());
}

#[test]
fn fatal_assertion_in_the_second_result_waits_for_the_next_sample() {
    let dae = compile(
        r#"function requireLow
    input Real u;
    output Boolean good;
  algorithm
    good := u < 0.375;
    assert(good, "sample too high");
  end requireLow;
  function pair
    input Real u;
    output Real y;
    output Boolean good;
  algorithm
    y := u * 2;
    good := requireLow(u);
  end pair;"#,
        "when sample(0, 0.5) then pair(x); end when;",
    );
    let error = simulate(&dae).expect_err("the next call observes the failure");
    assert_eq!(error.diagnostic_code(), "EX001");
    assert!(
        error.to_string().contains("t=0.500000000: sample too high"),
        "{error}"
    );
}

#[test]
fn replay_requires_the_original_call_occurrence() {
    let dae = compile("", "when initial() then check(limit=-1, x=x); end when;");
    let mut wire = serde_json::to_value(&dae).unwrap();
    let replayed: Dae = serde_json::from_value(wire.clone()).unwrap();
    assert_eq!(serde_json::to_value(&replayed).unwrap(), wire);
    let result = simulate(&replayed).unwrap();
    assert_eq!(warnings(&result), [(0.0, "over limit")]);
    let storage = &mut wire["storage"];
    let value = storage["expressions"]["nodes"]
        .as_array()
        .unwrap()
        .iter()
        .position(|node| node["coordinate"]["state"].is_number())
        .expect("the state is an ordinary closed value");
    storage["event_actions"][0]["kind"]["invoke"]["call"] = value.into();
    let error = serde_json::from_value::<Dae>(wire).unwrap_err();
    assert!(error.to_string().contains("event invocation"), "{error}");
}
