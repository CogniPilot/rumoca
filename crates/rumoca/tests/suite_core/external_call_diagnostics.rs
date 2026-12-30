//! Issue489: unsupported foreign calls are source features, not broken Solve IR.
//! Acceptance stays with ordinary Modelica bodies and compiler-owned native
//! bodies (SPEC_0040 DAE-C30); an unused foreign declaration is not executed.
use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

fn check_foreign_call(qualifier: &str, external: &str, equations: &str, call: &str) {
    let source = format!(
        "model E\n  {qualifier} function f\n    input Real x;\n    output Real y;\n    {external}\n  end f;\n  {equations}\nend E;\n"
    );
    let compiled = Compiler::new()
        .model("E")
        .compile_str(&source, "issue489.mo")
        .expect("the external declaration is valid Modelica");
    let error = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.01,
            ..Default::default()
        },
    )
    .expect_err("this foreign implementation has no checked native body");
    assert_eq!(error.diagnostic_code(), "EL001", "{error}");
    let message = error.to_string();
    for word in ["external C function", "f", "sin"] {
        assert!(message.contains(word), "missing {word:?}: {message}");
    }
    assert!(!message.contains("invalid Solve IR contract"), "{message}");
    let span = error
        .source_span()
        .expect("the refusal retains source identity");
    assert!(!span.is_dummy());
    let call_start = source.rfind(call).expect("fixture call exists");
    let line_start = source[..call_start].rfind('\n').map_or(0, |p| p + 1);
    let line_end = source[call_start..]
        .find('\n')
        .map_or(source.len(), |p| call_start + p);
    assert!(
        line_start <= span.start.0
            && span.end.0 <= line_end
            && span.start.0 <= call_start
            && span.end.0 >= call_start + call.len(),
        "call-site span {:?} does not cover {call:?} on its own line",
        span
    );
}

#[test]
fn external_c_algebraic_call_names_the_function_at_its_source() {
    check_foreign_call(
        "pure",
        "external \"C\" y = sin(x);",
        "Real z;\nequation\n  z = f(time);",
        "f(time)",
    );
}

#[test]
fn external_c_state_derivative_call_keeps_its_source_diagnostic() {
    check_foreign_call(
        "pure",
        "external \"C\" y = sin(x);",
        "Real z(start=0,fixed=true);\nequation\n  der(z) = f(time);",
        "f(time)",
    );
}

#[test]
fn bare_external_c_call_is_not_an_internal_contract_error() {
    check_foreign_call(
        "",
        "external \"C\" y = sin(x);",
        "Real z;\nequation\n  z = f(time);",
        "f(time)",
    );
}

#[test]
fn external_c_include_does_not_change_the_diagnostic_category() {
    check_foreign_call(
        "pure",
        "external \"C\" y = sin(x) annotation(Include=\"/* diagnostic fixture */\");",
        "Real z;\nequation\n  z = f(time);",
        "f(time)",
    );
}

#[test]
fn discarded_event_call_retains_the_foreign_call_site() {
    check_foreign_call(
        "impure",
        "external \"C\" y = sin(x);",
        r#"function report
  input Real t;
  output Real value;
algorithm
  value := f(t);
end report;
Real x(start=0, fixed=true);
equation
  der(x) = 1;
algorithm
  when sample(0, 0.5) then
    report(x);
  end when;"#,
        "f(t)",
    );
}

#[test]
fn a_text_argument_with_no_numeric_slot_still_checks_its_foreign_call() {
    check_foreign_call(
        "impure",
        "external \"C\" y = sin(x);",
        r#"function report
  input String text;
  output Boolean accepted;
algorithm
  accepted := true;
end report;
Real x(start=0, fixed=true);
equation
  der(x) = 1;
algorithm
  when initial() then
    report(String(f(x)));
  end when;"#,
        "f(x)",
    );
}

#[test]
fn nested_external_c_call_names_the_foreign_leaf_not_the_wrapper() {
    check_foreign_call(
        "pure",
        "external \"C\" y = sin(x);",
        "function wrapper\n  input Real t;\n  output Real value;\nalgorithm\n  value := f(t);\nend wrapper;\nReal z;\nequation\n  z = wrapper(time);",
        "f(t)",
    );
}

#[test]
fn record_projection_preserves_the_foreign_leaf_and_its_call_site() {
    check_foreign_call(
        "pure",
        "external \"C\" y = sin(x);",
        r#"record Cell
    Real value;
  end Cell;
  function fetch
    input Real t;
    output Cell entry;
  algorithm
    entry.value := f(t);
  end fetch;
  Cell entry = fetch(time);
  Real result = entry.value;"#,
        "f(t)",
    );
}

#[test]
fn initial_residual_preserves_the_foreign_call_site() {
    check_foreign_call(
        "pure",
        "external \"C\" y = sin(x);",
        "Real x(fixed=false);\ninitial equation\n  x = f(0);\nequation\n  der(x) = 1;",
        "f(0)",
    );
}

fn replay_function_wire(wire: &serde_json::Value) -> rumoca_ir_dae::Dae {
    let rebuilt = serde_json::from_value(wire.clone()).unwrap();
    assert_eq!(serde_json::to_value(&rebuilt).unwrap(), *wire);
    rebuilt
}

#[test]
fn a_resultless_procedure_keeps_its_place_and_inputs_across_replay() {
    let source = r#"model Ordered
  impure function send
    input Real data;
    input String label;
    external "C" send_packet(data, label);
  end send;
  function report
    input Real t;
    output Boolean done;
  protected
    Real stage;
  algorithm
    stage := t;
    send(stage, "first");
    stage := t + 1;
    send(stage, "second");
    done := stage > 0;
  end report;
  Real x(start=0, fixed=true);
equation
  der(x) = 1;
algorithm
  when sample(0, 0.5) then
    report(x);
  end when;
end Ordered;"#;
    let compiled = Compiler::new()
        .model("Ordered")
        .compile_str(source, "Ordered.mo")
        .expect("a procedure occupies a statement without defining a result");
    let wire = serde_json::to_value(&compiled.dae).unwrap();
    let functions = wire["storage"]["functions"].as_array().unwrap();
    let report = functions
        .iter()
        .position(|f| f["statements"].as_array().unwrap().len() == 5)
        .expect("the five ordered statements survive construction");
    let calls = &functions[report]["statements"];
    for i in [0, 2, 4] {
        assert!(calls[i]["assignment"].is_object());
    }
    let first = &calls[1]["procedure"];
    let second = &calls[3]["procedure"];
    assert_eq!(first["function"], second["function"]);
    let callee = &functions[first["function"].as_u64().unwrap() as usize];
    assert_eq!(callee["outputs"], serde_json::json!([]));
    assert_eq!(first["arguments"].as_array().unwrap().len(), 2);
    assert_ne!(first["arguments"][0], second["arguments"][0]);
    let rebuilt = replay_function_wire(&wire);
    for forged in [
        serde_json::json!([]),
        serde_json::json!([first["arguments"][1], first["arguments"][0]]),
        second["arguments"].clone(),
    ] {
        let mut bad = wire.clone();
        bad["storage"]["functions"][report]["statements"][1]["procedure"]["arguments"] = forged;
        assert!(serde_json::from_value::<rumoca_ir_dae::Dae>(bad).is_err());
    }
    let err = simulate_dae_with_diagnostics(&rebuilt, &SimOptions::default())
        .expect_err("a procedure without an execution owner must refuse before evaluation");
    assert_eq!(err.diagnostic_code(), "EL001", "{err}");
    let span = err.source_span().unwrap();
    assert_eq!(span.start.0, source.find("send(stage").unwrap());
    assert_eq!(&source[span.start.0..span.end.0], "send");
    assert!(err.to_string().contains("send_packet"), "{err}");
}

#[test]
fn a_guarded_sequence_of_procedures_keeps_its_order_without_any_assignments() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("guarded.mat");
    std::fs::write(&path, "original").unwrap();
    let source = format!(
        r#"model Guarded
  type Kind = enumeration(NoFile, RegularFile, Directory, SpecialFile);
  impure function inspectPath
    input String path;
    output Kind status;
    external "C" status = ModelicaInternal_stat(path);
  end inspectPath;
  impure function release
    input String path;
    external "C" ModelicaStreams_closeFile(path);
  end release;
  impure function unlink
    input String path;
    external "C" ModelicaInternal_removeFile(path);
  end unlink;
  impure function cleanup
    input String path;
  protected
    Kind status = inspectPath(path);
  algorithm
    if status == Kind.RegularFile then
      release(path);
      unlink(path);
    end if;
  end cleanup;
  function report
    input Real t;
    output Boolean done;
  algorithm
    cleanup("{}");
    done := true;
  end report;
  Real x(start=0, fixed=true);
equation
  der(x) = 1;
algorithm
  when sample(0, 0.5) then
    report(x);
  end when;
end Guarded;"#,
        path.to_string_lossy().replace('\\', "/")
    );
    let compiled = Compiler::new()
        .model("Guarded")
        .compile_str(&source, "Guarded.mo")
        .expect("a branch may contain only procedures");
    let wire = serde_json::to_value(&compiled.dae).unwrap();
    let rebuilt = replay_function_wire(&wire);
    rebuilt.inspect(assert_guarded_cleanup);
    let err = simulate_dae_with_diagnostics(&rebuilt, &SimOptions::default())
        .expect_err("the outer procedure cannot be elided even for a constant result");
    assert_eq!(err.diagnostic_code(), "EL001", "{err}");
    assert_eq!(
        err.source_span().unwrap().start.0,
        source.find("cleanup(\"").unwrap()
    );
    assert_eq!(std::fs::read_to_string(path).unwrap(), "original");
}

fn guarded_body<'dae>(
    view: rumoca_ir_dae::DaeView<'dae>,
    name: &str,
) -> rumoca_ir_dae::FunctionStatements<'dae> {
    use rumoca_ir_dae::FunctionStatementView;
    let function = (0..view.function_count())
        .filter_map(|index| view.function(view.function_id(index)?))
        .find(|f| f.name().last_segment() == name)
        .unwrap();
    let [
        FunctionStatementView::Assignment { .. },
        FunctionStatementView::Conditional { conditional },
    ] = function.statements().collect::<Vec<_>>()[..]
    else {
        panic!("the procedure remains guarded");
    };
    assert_eq!(conditional.fallback().statements().len(), 0);
    assert_eq!(conditional.branches().len(), 1);
    conditional.branches().next().unwrap().statements()
}

fn assert_guarded_cleanup(view: rumoca_ir_dae::DaeView<'_>) {
    use rumoca_ir_dae::{FunctionStatementView, IoInterface};
    let calls = guarded_body(view, "cleanup")
        .map(|statement| {
            let FunctionStatementView::Procedure {
                function,
                provenance,
                ..
            } = statement
            else {
                panic!("only procedures run in the true branch");
            };
            let external = view.function(function).unwrap().external().unwrap();
            (view.source_text(provenance), external.io_interface())
        })
        .collect::<Vec<_>>();
    assert_eq!(
        calls,
        [
            (Some("release"), Some(IoInterface::CloseFile)),
            (Some("unlink"), Some(IoInterface::RemoveFile)),
        ]
    );
}

#[test]
fn success_message_keeps_the_path_lookup_and_print_on_replay() {
    use rumoca_ir_dae::{DaeLiteral, ExpressionOperation, FunctionStatementView, IoInterface};
    let source = r#"model Saved
  impure function resolve
    input String name;
    output String file;
    external "C" file = ModelicaInternal_fullPathName(name);
  end resolve;
  impure function note
    input String text;
    input String file = "";
    external "C" ModelicaInternal_print(text, file);
  end note;
  function report
    input Boolean done;
    input String name;
    output Boolean ok;
  algorithm
    ok := done;
    if ok then
      note("saved " + resolve(name));
    end if;
  end report;
  Real x(start=0, fixed=true);
equation
  der(x) = 1;
algorithm
  when sample(0.25, 0.25) then
    report(x > 0, "data.mat");
  end when;
end Saved;"#;
    let compiled = Compiler::new()
        .model("Saved")
        .compile_str(source, "Saved.mo")
        .unwrap();
    let rebuilt = replay_function_wire(&serde_json::to_value(&compiled.dae).unwrap());
    rebuilt.inspect(|view| {
        let mut body = guarded_body(view, "report");
        assert_eq!(body.len(), 1);
        let Some(FunctionStatementView::Procedure {
            function,
            arguments,
            ..
        }) = body.next()
        else {
            panic!("the success branch must call the printer");
        };
        let interface = |id| {
            view.function(id)
                .unwrap()
                .external()
                .unwrap()
                .io_interface()
        };
        assert_eq!(interface(function), Some(IoInterface::Print));
        let message = view.expression(arguments.get(0).unwrap()).unwrap();
        let destination = view.expression(arguments.get(1).unwrap()).unwrap();
        assert!(matches!(destination.operation(),
            ExpressionOperation::Literal(DaeLiteral::String(path)) if path.is_empty()));
        let ExpressionOperation::Binary { rhs, .. } = message.operation() else {
            panic!("the message must retain the path suffix");
        };
        let ExpressionOperation::Call { function, .. } = view.expression(rhs).unwrap().operation()
        else {
            panic!("the suffix must resolve the path at the call");
        };
        assert_eq!(interface(function), Some(IoInterface::FullPathName));
    });
    let error = simulate_dae_with_diagnostics(&rebuilt, &SimOptions::default())
        .expect_err("a nested print cannot be promoted to an unconditional terminal action");
    assert_eq!(error.diagnostic_code(), "EL001", "{error}");
    assert!(error.to_string().contains("ordered print"), "{error}");
    assert_eq!(
        error.source_span().unwrap().start.0,
        source.find("note(\"saved").unwrap()
    );
}

#[test]
fn message_calls_report_the_unsupported_external_at_its_own_span() {
    let lookup = r#"resolve("file" + String(x))"#;
    for (symbol, local) in [
        ("ModelicaInternal_fullPathName", false),
        ("ModelicaInternal_fullPathName", true),
        ("custom_path", false),
    ] {
        let message = format!(r#""path " + {lookup}"#);
        let (body, invocation) = if local {
            (format!("assert(ok, {message});"), "check(x);".to_owned())
        } else {
            (
                String::new(),
                format!("assert(x > 0, {message}, AssertionLevel.warning);"),
            )
        };
        let source = format!(
            r#"model CheckPath
  impure function resolve
    input String name;
    output String file;
    external "C" file = {symbol}(name);
  end resolve;
  function check
    input Real x;
    output Boolean ok;
  algorithm
    ok := x > 0;
    {body}
  end check;
  Real x(start=0, fixed=true);
equation
  der(x) = 1;
algorithm
  when sample(0.25, 0.25) then
    {invocation}
  end when;
end CheckPath;"#
        );
        let compiled = Compiler::new()
            .model("CheckPath")
            .compile_str(&source, "CheckPath.mo")
            .unwrap();
        let error = simulate_dae_with_diagnostics(&compiled.dae, &SimOptions::default())
            .expect_err("the message needs an unavailable external call");
        let span = error.source_span().unwrap();
        assert_eq!(error.diagnostic_code(), "EL001", "{error}");
        assert_eq!(&source[span.start.0..span.end.0], lookup);
        let reason = error.to_string();
        assert!(reason.contains(symbol), "{reason}");
        assert_eq!(
            reason.contains("runtime path lookup"),
            symbol == "ModelicaInternal_fullPathName"
        );
    }
}

#[test]
fn replayed_file_procedures_cannot_mutate_host_paths() {
    let dir = tempfile::tempdir().unwrap();
    let folder = dir.path().join("empty");
    let existing = dir.path().join("existing.mat");
    let missing = dir.path().join("absent");
    std::fs::create_dir(&folder).unwrap();
    std::fs::write(&existing, b"original").unwrap();
    for (symbol, target) in [
        ("ModelicaInternal_removeFile", &existing),
        ("ModelicaInternal_rmdir", &folder),
        ("ModelicaInternal_mkdir", &missing),
    ] {
        let source = format!(
            r#"model Event
  impure function operation
    input String name;
    external "C" {symbol}(name);
  end operation;
  Real x(start=0, fixed=true);
equation
  der(x) = 1;
algorithm
  when terminal() then
    operation("{}");
  end when;
end Event;"#,
            target.to_string_lossy().replace('\\', "/")
        );
        let compiled = Compiler::new()
            .model("Event")
            .compile_str(&source, "Event.mo")
            .expect("the foreign declaration is valid Modelica");
        let rebuilt = replay_function_wire(&serde_json::to_value(&compiled.dae).unwrap());
        let error = simulate_dae_with_diagnostics(&rebuilt, &SimOptions::default())
            .expect_err("an external declaration cannot grant filesystem access");
        assert_eq!(error.diagnostic_code(), "EL001", "{error}");
        assert!(error.to_string().contains(symbol), "{error}");
        assert_eq!(std::fs::read(&existing).unwrap(), b"original");
        assert!(folder.is_dir());
        assert!(!missing.exists());
    }
}

#[test]
fn mat_writer_declarations_cannot_create_or_truncate_files() {
    let dir = tempfile::tempdir().unwrap();
    for (axes, checked, existing) in [
        ([1, 2], true, false),
        ([2, 1], false, false),
        ([1, 2], true, true),
    ] {
        let path = dir.path().join("event.mat");
        if existing {
            std::fs::write(&path, b"original").unwrap();
        }
        let [row, col] = axes;
        let source = format!(
            r#"model Writer
  impure function store
    input String path;
    input String key;
    input Real data[:,:];
    input Boolean more = false;
    input String version = "4";
    output Boolean ok;
    external "C" ok = ModelicaIO_writeRealMatrix(path, key, data,
      size(data,{row}), size(data,{col}), more, version);
  end store;
  output Boolean accepted;
algorithm
  when initial() then
    accepted := store("{}", "data", [1.5,time,0.5;3.0,-1.0,1.0]);
  end when;
end Writer;"#,
            path.to_string_lossy().replace('\\', "/")
        );
        let compiled = Compiler::new()
            .model("Writer")
            .compile_str(&source, "writer.mo")
            .expect("the foreign declaration is valid Modelica");
        let rebuilt = replay_function_wire(&serde_json::to_value(&compiled.dae).unwrap());
        let error = simulate_dae_with_diagnostics(&rebuilt, &SimOptions::default())
            .expect_err("declaring an interface cannot enable a file write");
        assert_eq!(error.diagnostic_code(), "EL001", "{error}");
        let message = error.to_string();
        assert!(message.contains("ModelicaIO_writeRealMatrix"), "{message}");
        assert_eq!(message.contains("ordered MAT write"), checked, "{message}");
        assert_eq!(message.contains("in-memory MAT v4"), checked, "{message}");
        let span = error.source_span().unwrap();
        assert!(source[span.start.0..span.end.0].starts_with("store("));
        if existing {
            assert_eq!(std::fs::read(path).unwrap(), b"original");
        } else {
            assert!(!path.exists());
        }
    }
}

#[test]
fn reading_only_the_text_still_requires_the_complete_line_reader() {
    for (number, checked) in [("lineNumber", true), ("lineNumber + 1", false)] {
        let source = format!(
            r#"model Lines
  impure function fetch
    input String path;
    input Integer lineNumber;
    output String text;
    output Boolean done;
    external "C" text = ModelicaInternal_readLine(path, {number}, done);
  end fetch;
  function receive
    input String text;
    output Boolean accepted;
  algorithm
    accepted := true;
  end receive;
  Real x(start=0, fixed=true);
equation
  der(x) = 1;
algorithm
  when initial() then
    receive(fetch("no-input.txt", 1));
  end when;
end Lines;"#
        );
        let compiled = Compiler::new()
            .model("Lines")
            .compile_str(&source, "lines.mo")
            .expect("the mixed external return and output are legal");
        let error = simulate_dae_with_diagnostics(&compiled.dae, &SimOptions::default())
            .expect_err("declaring an interface cannot execute a file read");
        assert_eq!(error.diagnostic_code(), "EL001", "{error}");
        let message = error.to_string();
        assert!(message.contains("ModelicaInternal_readLine"), "{message}");
        assert_eq!(message.contains("numbered line read"), checked, "{message}");
        let span = error.source_span().unwrap();
        assert!(source[span.start.0..span.end.0].starts_with("fetch("));
    }
}

#[test]
fn external_return_uses_the_selected_output_declaration() {
    let source = r#"model Result
  type State = enumeration(Off, On);
  type Alias = State;
  pure function readState
    input Real x;
    output Real y;
    output Alias state;
    external "C" state = read_state(x, y);
  end readState;
  Real v;
equation
  v = readState(time);
end Result;"#;
    let compiled = Compiler::new()
        .model("Result")
        .compile_str(source, "result.mo")
        .expect("the external return may be a later output");
    compiled.dae.inspect(|view| {
        let function = view.function(view.function_id(0).unwrap()).unwrap();
        let external = function.external().unwrap();
        let declaration = external.result_enumeration().unwrap();
        assert_eq!(declaration.name, "Result.State");
        assert_eq!(declaration.literals, ["Off", "On"]);
        assert!(external.io_interface().is_none());
    });
}

#[test]
fn file_status_requires_the_return_enumeration_in_declaration_order() {
    for (literals, path, checked) in [
        ("NoFile, RegularFile, Directory, SpecialFile", "path", true),
        ("NoFile, Directory, RegularFile, SpecialFile", "path", false),
        (
            "NoFile, RegularFile, Directory, SpecialFile",
            "\"other\"",
            false,
        ),
    ] {
        let source = format!(
            r#"model Status
  type Kind = enumeration({literals});
  type Alias = Kind;
  impure function inspectPath
    input String path;
    output Alias kind;
    external "C" kind = ModelicaInternal_stat({path});
  end inspectPath;
  discrete Boolean directory(start=false, fixed=true);
algorithm
  when initial() then
    directory := inspectPath("no-input") == Kind.Directory;
  end when;
end Status;"#
        );
        let compiled = Compiler::new()
            .model("Status")
            .compile_str(&source, "status.mo")
            .expect("an external return can have a derived enumeration type");
        let error = simulate_dae_with_diagnostics(&compiled.dae, &SimOptions::default())
            .expect_err("the declaration cannot authorize a file query");
        assert_eq!(error.diagnostic_code(), "EL001", "{error}");
        let message = error.to_string();
        assert!(message.contains("ModelicaInternal_stat"), "{message}");
        assert_eq!(message.contains("file status query"), checked, "{message}");
        let span = error.source_span().unwrap();
        assert!(source[span.start.0..span.end.0].starts_with("inspectPath("));
    }
}

#[test]
fn integer_scanner_requires_direct_inputs_and_ordered_outputs() {
    for (index, outputs, checked) in [
        ("start", "next, value", true),
        ("start", "value, next", false),
        ("start + 1", "next, value", false),
    ] {
        let source = format!(
            r#"model Scanner
  pure function scan
    input String text;
    input Integer start;
    input Boolean unsigned = false;
    output Integer next;
    output Integer value;
    external "C" ModelicaStrings_scanInteger(text, {index}, unsigned, {outputs});
  end scan;
  function read
    input Integer start;
    output Integer value;
  protected
    Integer next;
  algorithm
    (next, value) := scan(" 14", start);
    assert(next > start, "expected an integer");
  end read;
  Integer result;
equation
  result = read(1 + integer(time));
end Scanner;"#
        );
        let compiled = Compiler::new()
            .model("Scanner")
            .compile_str(&source, "scanner.mo")
            .expect("the external declaration is legal");
        let error = simulate_dae_with_diagnostics(&compiled.dae, &SimOptions::default())
            .expect_err("recognizing a scanner cannot execute foreign code");
        let message = error.to_string();
        assert_eq!(error.diagnostic_code(), "EL001", "{message}");
        assert!(message.contains("ModelicaStrings_scanInteger"), "{message}");
        assert_eq!(message.contains("text scanner"), checked, "{message}");
        let span = error.source_span().unwrap();
        let callee = source.find("scan(\" 14\"").unwrap();
        assert_eq!(span.start.0..span.end.0, callee..callee + "scan".len());
    }
}

#[test]
fn unused_external_declaration_does_not_reject_a_modelica_body() {
    let source = r#"model UnusedForeign
  pure function foreign
    input Real x;
    output Real y;
    external "C" y = sin(x);
  end foreign;
  function twice
    input Real x;
    output Real y;
  algorithm
    y := 2*x;
  end twice;
  Real x(start=1,fixed=true);
  Real y;
equation
  der(x) = 1;
  y = twice(x);
end UnusedForeign;"#;
    let compiled = Compiler::new()
        .model("UnusedForeign")
        .compile_str(source, "UnusedForeign.mo")
        .expect("ordinary Modelica body and unused declaration compile");
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.01,
            ..Default::default()
        },
    )
    .expect("an unused foreign declaration does not require execution");
    let y = result
        .names
        .iter()
        .position(|n| n == "y")
        .expect("y is recorded");
    for (time, value) in result.times.iter().zip(&result.data[y]) {
        assert!((value - 2.0 * (1.0 + time)).abs() < 1e-8);
    }
}

#[test]
fn nested_foreign_diagnostic_keeps_the_leaf_identity_and_symbol() {
    let source = r#"model NamedLeaf
  pure function leaf
    input Real x;
    output Real y;
    external "C" y = sin(x);
  end leaf;
  function wrapper
    input Real x;
    output Real y;
  algorithm
    y := leaf(x);
  end wrapper;
  Real z;
equation
  z = wrapper(time);
end NamedLeaf;"#;
    let compiled = Compiler::new()
        .model("NamedLeaf")
        .compile_str(source, "NamedLeaf.mo")
        .expect("the external declaration and wrapper are valid Modelica");
    let error = simulate_dae_with_diagnostics(&compiled.dae, &SimOptions::default())
        .expect_err("the nested foreign implementation has no checked native body");
    assert_eq!(error.diagnostic_code(), "EL001", "{error}");
    let message = error.to_string();
    assert!(
        message.contains("function `NamedLeaf.leaf`") || message.contains("function `leaf`"),
        "the diagnostic must identify the foreign leaf: {message}"
    );
    assert!(message.contains("calls `sin`"), "{message}");
}
