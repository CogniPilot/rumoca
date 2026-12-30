//! MLS 3.7 §12.9 terminal prints in `when` equations and statements.
//!
//! `Modelica.Utilities.Streams.print` is an impure external function whose
//! foreign body, `ModelicaInternal_print`, writes a line to the terminal when
//! its file name is empty. A model algorithm calls it in a `when` statement
//! (`Modelica.Utilities.Examples.ReadRealMatrixFromFile` prints at
//! `initial()`); each activation reports the rendered message once as
//! SPEC_0008 `WX002` and leaves the trace unchanged. A print to a file and a
//! print outside a `when` statement are refused.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

const STREAMS: &str = r#"
package Streams
  impure function print
    input String string = "";
    input String fileName = "";
  external "C" ModelicaInternal_print(string, fileName);
  end print;
end Streams;
"#;

fn compile(model: &str) -> Result<rumoca::CompilationResult, String> {
    let source = format!("{STREAMS}\n{model}");
    Compiler::new()
        .model("Messages")
        .compile_str(&source, "Messages.mo")
        .map_err(|error| format!("{error:?}"))
}

fn simulate(model: &str) -> SimResult {
    let compiled = compile(model).expect("the model compiles");
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.125),
            ..SimOptions::default()
        },
    )
    .expect("the model simulates")
}

#[test]
fn each_activation_of_a_terminal_print_reports_its_message() {
    let result = simulate(
        r#"
model Messages
  parameter Integer k = 2;
  Real x(start = 1, fixed = true);
equation
  der(x) = -x;
algorithm
  when initial() then
    Streams.print("start k = " + String(k));
  end when;
  when sample(0.5, 0.5) then
    Streams.print("tick");
  end when;
end Messages;
"#,
    );
    let messages = result
        .diagnostics
        .iter()
        .filter(|diagnostic| diagnostic.code == "WX002")
        .map(|diagnostic| (diagnostic.time, diagnostic.message.as_str()))
        .collect::<Vec<_>>();
    assert_eq!(
        messages,
        vec![(0.0, "start k = 2"), (0.5, "tick"), (1.0, "tick")],
        "one report per activation, in time order"
    );
    let x = result
        .names
        .iter()
        .position(|name| name == "x")
        .expect("x is recorded");
    let final_x = result.data[x].last().copied().expect("x has samples");
    assert!(
        (final_x - (-1.0_f64).exp()).abs() < 1e-5,
        "prints leave the trace unchanged: x(1) = {final_x}"
    );
}

#[test]
fn a_print_to_a_file_is_refused() {
    let compiled = compile(
        r#"
model Messages
  Real x(start = 1, fixed = true);
equation
  der(x) = -x;
algorithm
  when initial() then
    Streams.print("start", "log.txt");
  end when;
end Messages;
"#,
    )
    .expect("the event retains the full file call");
    let error = simulate_dae_with_diagnostics(&compiled.dae, &SimOptions::default())
        .expect_err("the runtime has no file write capability");
    assert_eq!(error.diagnostic_code(), "EL001");
    assert!(
        error.to_string().contains("ModelicaInternal_print"),
        "the unsupported write must identify the checked callee: {error}"
    );
}

#[test]
fn equation_calls_keep_their_alias_and_only_print_on_the_active_branch() {
    let model = r#"
model Messages
  import Output = Streams;
  Real x(start = 0, fixed = true);
equation
  der(x) = 1;
  when sample(0, 0.5) then
    if x > 0.25 then
      Output.print("after");
    else
      Output.print("before");
    end if;
  end when;
end Messages;"#;
    assert_eq!(
        reports(model),
        at(&[(0.0, "before"), (0.5, "after"), (1.0, "after")])
    );
}

#[test]
fn instances_keep_their_arguments_and_triggers_at_a_shared_call_site() {
    let model = r#"
model Notify
  parameter String label;
  parameter Real instant;
equation
  when time >= instant then
    Streams.print(string = label);
  end when;
end Notify;
model Messages
  Notify a(label="A", instant=0.25), b(label="B", instant=0.50);
  Real x(start=0, fixed=true);
equation
  der(x)=1;
end Messages;"#;
    assert_eq!(reports(model), at(&[(0.25, "A"), (0.50, "B")]));
}

#[test]
fn a_print_outside_a_when_statement_is_refused() {
    let error = compile(
        r#"
model Messages
  Real x(start = 1, fixed = true);
  Real y;
equation
  der(x) = -x;
algorithm
  y := x;
  Streams.print("every step");
end Messages;
"#,
    )
    .expect_err("MLS 3.7 §12.3 confines impure calls");
    assert!(
        error.contains("IllegalImpureCallContext") || error.contains("impure"),
        "refused as an impure call context: {error}"
    );
}

fn reports(model: &str) -> Vec<(f64, String)> {
    printed_messages(&simulate(model))
}

fn printed_messages(result: &SimResult) -> Vec<(f64, String)> {
    result
        .diagnostics
        .iter()
        .filter(|diagnostic| diagnostic.code == "WX002")
        .map(|diagnostic| (diagnostic.time, diagnostic.message.clone()))
        .collect()
}

fn activation_reports(body: &str) -> Vec<(f64, String)> {
    reports(&format!(
        "model Messages\n  Real x(start = 1, fixed = true);\nequation\n  der(x) = -x;\nalgorithm\n{body}\nend Messages;\n"
    ))
}

fn at(entries: &[(f64, &str)]) -> Vec<(f64, String)> {
    entries
        .iter()
        .map(|(time, message)| (*time, (*message).to_string()))
        .collect()
}

#[test]
fn sampled_messages_see_the_definition_at_each_statement() {
    let result = simulate(
        r#"
model Messages
  Integer n(start=2, fixed=true);
algorithm
  when sample(0.25, 0.5) then
    Streams.print("before=" + String(n));
    n := pre(n) + 1;
    Streams.print("previous=" + String(pre(n)) + " mid=" + String(n));
    n := n * 2;
    Streams.print("after=" + String(n));
  end when;
end Messages;
"#,
    );
    assert_eq!(
        printed_messages(&result),
        at(&[
            (0.25, "before=2"),
            (0.25, "previous=2 mid=3"),
            (0.25, "after=6"),
            (0.75, "before=6"),
            (0.75, "previous=6 mid=7"),
            (0.75, "after=14"),
        ])
    );
    let n = result.names.iter().position(|name| name == "n").unwrap();
    assert_eq!(result.data[n].last(), Some(&14.0));
}

#[test]
fn a_time_event_reports_the_settled_calls_once_in_source_order() {
    let result = simulate(
        r#"
model Messages
  Integer n(start=2, fixed=true);
algorithm
  when time > 0.25 then
    Streams.print("strict");
  end when;
  when time >= 0.25 then
    Streams.print("before=" + String(n));
    n := pre(n) + 1;
    Streams.print("previous=" + String(pre(n)) + " mid=" + String(n));
    n := 2*n;
    Streams.print("after=" + String(n));
    Streams.print("after=" + String(n));
  end when;
end Messages;
"#,
    );
    assert_eq!(
        printed_messages(&result),
        at(&[
            (0.25, "strict"),
            (0.25, "before=2"),
            (0.25, "previous=2 mid=3"),
            (0.25, "after=6"),
            (0.25, "after=6"),
        ])
    );
    let n = result.names.iter().position(|name| name == "n").unwrap();
    assert_eq!(result.data[n].last(), Some(&6.0));
}

#[test]
fn an_action_keeps_the_edge_that_scheduled_its_next_deadline() {
    let model = r#"
model Messages
  Integer n(start=2, fixed=true);
algorithm
  when time >= (pre(n)-1)*0.25 then
    n := pre(n) + 1;
    if n == 3 then
      Streams.print("first");
    else
      Streams.print(String(pre(n)) + " -> " + String(n));
    end if;
  end when;
end Messages;
"#;
    assert_eq!(
        reports(model),
        at(&[
            (0.25, "first"),
            (0.5, "3 -> 4"),
            (0.75, "4 -> 5"),
            (1.0, "5 -> 6")
        ])
    );
}

#[test]
fn a_later_pass_can_activate_a_message_with_its_own_pre_values() {
    let model = r#"
model Messages
  Boolean go(start=false, fixed=true);
  Integer n(start=2, fixed=true);
algorithm
  when time >= 0.25 then
    go := true;
  end when;
algorithm
  when pre(go) then
    n := pre(n) + 1;
    Streams.print(String(pre(n)) + " -> " + String(n, minimumLength=n));
  end when;
end Messages;
"#;
    assert_eq!(reports(model), at(&[(0.25, "2 -> 3  ")]));
}

#[test]
fn a_sampled_print_uses_the_branch_chosen_before_commit() {
    let model = r#"
model Messages
  Integer tick(start=0, fixed=true);
algorithm
  when sample(0, 0.25) then
    tick := pre(tick) + 1;
    if tick == 1 then
      Streams.print("first");
    elseif tick == 3 then
      Streams.print("third");
    else
      Streams.print("other");
    end if;
  end when;
end Messages;
"#;
    assert_eq!(
        reports(model),
        at(&[
            (0.0, "first"),
            (0.25, "other"),
            (0.5, "third"),
            (0.75, "other"),
            (1.0, "other"),
        ])
    );
}

/// MLS 3.7 §8.6: `initial()` holds for the initialization instant only, and
/// the event iteration after it acts on the edges since that instant. A
/// phase-zero tick acts once, after initialization, and a vector activation
/// with `initial()` acts at both (as OpenModelica reports these models).
#[test]
fn initialization_event_actions_act_once_per_instant() {
    let tick = "  when sample(0, 0.5) then\n    Streams.print(\"tick\");\n  end when;";
    assert_eq!(
        activation_reports(tick),
        at(&[(0.0, "tick"), (0.5, "tick"), (1.0, "tick")]),
        "a phase-zero tick prints once at the start"
    );
    let initial_only = "  when sample(0, 0.5) then\n    if initial() then\n      Streams.print(\"init\");\n    end if;\n  end when;";
    assert_eq!(
        activation_reports(initial_only),
        at(&[]),
        "the phase-zero tick acts after initialization"
    );
    let both = "  when {initial(), sample(0, 0.5)} then\n    Streams.print(\"both\");\n  end when;";
    assert_eq!(
        activation_reports(both),
        at(&[(0.0, "both"), (0.0, "both"), (0.5, "both"), (1.0, "both")]),
        "initialization and the phase-zero tick are two activations"
    );
}

/// A condition `not initial()` makes false at the initialization instant and
/// true right after it rises in the event iteration at the start.
#[test]
fn a_not_initial_guard_acts_after_initialization() {
    let post = "  when time >= 0 and not initial() then\n    Streams.print(\"post\");\n  end when;\n  when initial() then\n    Streams.print(\"init\");\n  end when;";
    assert_eq!(
        activation_reports(post),
        at(&[(0.0, "init"), (0.0, "post")]),
        "one report at initialization, one after it"
    );
}
