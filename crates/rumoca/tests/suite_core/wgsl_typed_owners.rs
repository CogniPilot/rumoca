//! wgsl-ode prints Solve's typed owners as WGSL functions: a function with
//! loops and arrays keeps its loops, its arrays live in one per-lane storage
//! workspace at the frame cells Solve issues, and the staged refresh calls
//! the owner. An operation the printer has no form for, or a recursion,
//! is refused at the call that needs it.

use rumoca::Compiler;
use rumoca_compile::codegen::targets::RenderedTargetFile;

const SOURCE: &str = r#"
package TypedOwners
  function influence "A dense Cauchy-kernel influence matrix over n panels"
    input Integer n;
    input Real x[8];
    output Real A[8, 8];
  algorithm
    for i in 1:8 loop
      for j in 1:8 loop
        A[i, j] := if i == j then 2.0 + abs(x[i]) else 1.0 / (1.0 + (x[i] - x[j])^2 + n);
      end for;
    end for;
  end influence;

  function lu_solve "Doolittle LU without pivoting, then forward and back substitution"
    input Real A[8, 8];
    input Real b[8];
    output Real v[8];
  protected
    Real L[8, 8];
    Real U[8, 8];
    Real z[8];
    Real s;
  algorithm
    U := A;
    L := zeros(8, 8);
    for k in 1:8 loop
      L[k, k] := 1.0;
      for i in k + 1:8 loop
        L[i, k] := U[i, k] / U[k, k];
        U[i, :] := U[i, :] - L[i, k] * U[k, :];
      end for;
    end for;
    z := zeros(8);
    for i in 1:8 loop
      z[i] := b[i] - L[i, :] * z;
    end for;
    v := zeros(8);
    for r in 1:8 loop
      s := z[9 - r];
      for c in 10 - r:8 loop
        s := s - U[9 - r, c] * v[c];
      end for;
      v[9 - r] := s / U[9 - r, 9 - r];
    end for;
  end lu_solve;

  function lift "Solve the panel system and sum the circulation"
    input Integer n;
    input Real alpha;
    output Real cl;
    output Real steps;
  protected
    Real x[8];
    Real g[8];
    Real e;
    Integer k;
  algorithm
    for i in 1:8 loop
      x[i] := sin(i * alpha) + cos(i);
    end for;
    g := lu_solve(influence(n, x), fill(alpha, 8));
    cl := sum(g) + max(g) * min(x);
    e := 1.0;
    k := 0;
    while e > 1e-3 and k < 40 loop
      e := e / 2.0;
      k := k + 1;
    end while;
    steps := k;
  end lift;

  model Wing
    parameter Integer n = 3;
    parameter Real alpha = 0.1;
    output Real cl;
    output Real steps;
    output Real q;
  equation
    (cl, steps) = lift(n, alpha);
    q = 1.225 * cl;
  end Wing;

  model Subscripted "A run-time subscript a lane checks"
    parameter Integer n = 7;
    parameter Integer m = 2;
    output Real y;
  protected
    function share
      input Integer n;
      input Integer m;
      output Real y;
    protected
      Real x[4];
      Real e;
      Integer k;
    algorithm
      x := {1, 2, 3, 4};
      e := 1.0;
      k := 0;
      while e > 1e-3 and k < 40 loop
        e := e / 2.0;
        k := k + 1;
      end while;
      y := k + x[n];
    end share;
  equation
    y = share(n, m);
  end Subscripted;
  model Plain "An algebraic model that calls no function"
    Real x(start = 1);
    output Real q;
  equation
    der(x) = -x;
    q = 1.225 * x;
  end Plain;
  model Transposed "An operation wgsl-ode cannot print"
    parameter Integer n = 3;
    output Real y;
  protected
    function flip
      input Integer n;
      input Real a[2, 3];
      output Real s;
    protected
      Real b[3, 2];
    algorithm
      b := transpose(a);
      s := b[1, 2] * n;
    end flip;
  equation
    y = flip(n, {{1, 2, 3}, {4, 5, 6}});
  end Transposed;
  model Counted "An Integer matrix product, which wgsl-ode does not print"
    parameter Integer n = 2;
    output Real y;
  protected
    function count
      input Integer n;
      input Integer a[2, 2];
      output Real s;
    protected
      Integer c[2, 2];
    algorithm
      c := a * a;
      s := c[1, 2] * n;
    end count;
  equation
    y = count(n, {{1, 2}, {3, 4}});
  end Counted;
  model Recursive "A recursive function, which WGSL cannot call"
    parameter Integer n = 4;
    output Real y;
  protected
    function fact
      input Integer n;
      output Real f;
    algorithm
      f := if n <= 1 then 1.0 else n * fact(n - 1);
    end fact;
  equation
    y = fact(n);
  end Recursive;
end TypedOwners;
"#;

fn render(model: &str) -> anyhow::Result<Vec<RenderedTargetFile>> {
    render_source(SOURCE, model)
}

fn render_source(source: &str, model: &str) -> anyhow::Result<Vec<RenderedTargetFile>> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, "TypedOwners.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    rumoca::render_target_files(&compiled, model, "wgsl-ode", None)
}

/// `TypedOwners.mo:line:column` of `needle`'s one occurrence in `source`.
fn location(source: &str, needle: &str) -> String {
    assert_eq!(source.matches(needle).count(), 1, "`{needle}` occurs once");
    let before = &source[..source.find(needle).expect("the needle")];
    let line = before.matches('\n').count() + 1;
    let column = before.len() - before.rfind('\n').map_or(0, |newline| newline + 1) + 1;
    format!("TypedOwners.mo:{line}:{column}")
}

fn lane_status(files: &[RenderedTargetFile]) -> (Vec<String>, Vec<String>) {
    let layout: serde_json::Value =
        serde_json::from_str(file(files, "_layout.json")).expect("the layout is JSON");
    let strings = |key: &str| -> Vec<String> {
        serde_json::from_value(layout["lane_status"][key].clone())
            .unwrap_or_else(|error| panic!("lane_status.{key}: {error}"))
    };
    (strings("fault_sites"), strings("rows"))
}

/// Every check a typed owner prints returns an issued fault site: no check
/// has an empty body, and an owner returns only success (0), a callee's
/// status, or a site the layout lists.
fn assert_checks_return_sites(shader: &str, sites: &[String]) {
    for empty in [") { }", ") {  }"] {
        assert!(
            !shader.contains(empty),
            "an empty check `{empty}`\n{shader}"
        );
    }
    let owners = shader
        .split("\nfn ")
        .filter(|function| function.starts_with("rmc_pure_"))
        .collect::<Vec<_>>();
    assert!(!owners.is_empty(), "a typed owner is printed\n{shader}");
    for owner in owners {
        for returned in owner.split("return ").skip(1) {
            let (value, _) = returned
                .split_once(';')
                .unwrap_or_else(|| panic!("a return statement `return {returned}`"));
            if value == "0" || value == "status" {
                continue;
            }
            let id = value
                .parse::<usize>()
                .unwrap_or_else(|_| panic!("an owner returns `{value}`, not a site"));
            assert!(
                (1..=sites.len()).contains(&id),
                "return {id} names no issued site of {}",
                sites.len()
            );
        }
    }
}

fn file<'a>(files: &'a [RenderedTargetFile], suffix: &str) -> &'a str {
    &files
        .iter()
        .find(|file| file.path.ends_with(suffix))
        .unwrap_or_else(|| panic!("a `{suffix}` file"))
        .content
}

#[test]
fn typed_tensor_selections_preserve_checked_row_major_order() {
    let source = r#"
model FixedSubscripts
  function sampleMatrix
    input Real vertices[2, 3];
    input Real scale;
    output Real sampled;
  protected
    Real reordered[2, 3];
  algorithm
    reordered := cat(2, vertices[:, 2:3], vertices[:, 1:1]);
    sampled := reordered[2, 1] + scale * reordered[1, 3];
  end sampleMatrix;
  parameter Real vertices[2, 3] = {{1, 2, 3}, {4, 5, 6}};
  output Real sampled = sampleMatrix(vertices, time);
end FixedSubscripts;
"#;
    let files = render_source(source, "FixedSubscripts").expect("tensor selections render");
    let shader = file(&files, "_ode.wgsl");
    let module = naga::front::wgsl::parse_str(shader)
        .unwrap_or_else(|error| panic!("{}", error.emit_to_string(shader)));
    naga::valid::Validator::new(
        naga::valid::ValidationFlags::all(),
        naga::valid::Capabilities::empty(),
    )
    .validate(&module)
    .unwrap_or_else(|error| panic!("{}", error.emit_to_string(shader)));
    for offset in [2, 3] {
        let suffix = format!(" + {offset}u);");
        assert!(
            shader.lines().any(|line| {
                line.split_once(" = rmc_ldf(r")
                    .is_some_and(|(_, rhs)| rhs.ends_with(&suffix))
            }),
            "missing fixed subscript {offset} in\n{shader}"
        );
    }
    assert!(shader.contains("at += (1u + rest % 2u) * 1u;"));
    assert!(shader.contains("row * 3u + 2u + k"));
}

#[test]
fn typed_calls_stage_tensor_arguments_and_results_in_order() {
    let source = r#"
model PackedCall
  function packet
    input Real factor;
    input Real a[3];
    input Real b[3];
    output Real values[3];
  algorithm
    for i in 1:3 loop
      values[i] := factor*a[i] + b[i];
    end for;
  end packet;
  parameter Real a[3]={2,3,4};
  parameter Real b[3]={5,6,7};
  output Real values[3] = packet(time, a, b);
end PackedCall;
"#;
    let files = render_source(source, "PackedCall").expect("tensor call renders");
    let shader = file(&files, "_ode.wgsl");
    let module = naga::front::wgsl::parse_str(shader)
        .unwrap_or_else(|error| panic!("{}", error.emit_to_string(shader)));
    naga::valid::Validator::new(
        naga::valid::ValidationFlags::all(),
        naga::valid::Capabilities::empty(),
    )
    .validate(&module)
    .unwrap_or_else(|error| panic!("{}", error.emit_to_string(shader)));

    let refresh = shader.split_once("fn rmc_refresh(").unwrap().1;
    let argument_cells = refresh
        .lines()
        .filter_map(|line| line.trim().strip_prefix("rmc_stf(work_base + "))
        .map(|args| args.split_once("u,").unwrap().0)
        .collect::<Vec<_>>();
    let result_cells = refresh
        .lines()
        .filter_map(|line| line.split_once(" = rmc_ldf(work_base + "))
        .map(|(_, args)| args.strip_suffix("u);").unwrap())
        .collect::<Vec<_>>();
    assert_eq!(argument_cells, ["0", "1", "2", "3", "4", "5"]);
    assert_eq!(result_cells, ["6", "7", "8"]);
}

#[test]
fn nested_typed_calls_emit_only_the_lane_workspace_owner() {
    let source = r#"
model NestedTypedCall
  function pairValues
    input Real x;
    input Boolean copyExtra;
    output Real first;
    output Real extra[2];
  algorithm
    first := sin(x) + 3;
    for i in 1:2 loop
      extra[i] := if copyExtra then x*i else -x*i;
    end for;
  end pairValues;

  function firstOnly
    input Real x;
    output Real y;
  algorithm
    y := pairValues(x, false);
  end firstOnly;

  input Real x=1;
  output Real y=firstOnly(x);
end NestedTypedCall;
"#;
    let files = render_source(source, "NestedTypedCall").expect("nested typed call renders");
    let shader = file(&files, "_ode.wgsl");
    let module = naga::front::wgsl::parse_str(shader)
        .unwrap_or_else(|error| panic!("{}", error.emit_to_string(shader)));
    naga::valid::Validator::new(
        naga::valid::ValidationFlags::all(),
        naga::valid::Capabilities::empty(),
    )
    .validate(&module)
    .unwrap_or_else(|error| panic!("{}", error.emit_to_string(shader)));
    assert_eq!(shader.matches("fn rmc_pure_0(").count(), 1);
    assert!(shader.contains("let status = rmc_pure_0(cf,"));
}

/// An LU solve of a Map-built influence matrix and a while loop print as
/// WGSL functions with their loops, which naga accepts, and the refresh
/// calls the owner on the published workspace.
#[test]
fn typed_owners_print_as_wgsl_functions_over_a_lane_workspace() {
    let files = render("TypedOwners.Wing").expect("wgsl-ode prints the typed owners");
    let shader = file(&files, "_ode.wgsl");
    let module = naga::front::wgsl::parse_str(shader)
        .unwrap_or_else(|error| panic!("{}", error.emit_to_string(shader)));
    naga::valid::Validator::new(
        naga::valid::ValidationFlags::all(),
        naga::valid::Capabilities::empty(),
    )
    .validate(&module)
    .unwrap_or_else(|error| panic!("{}", error.emit_to_string(shader)));
    assert!(
        shader.contains("var<storage, read_write> rmc_work: array<u32>"),
        "the typed workspace is bound"
    );
    for loops in ["_map(cf", "_fold(cf", "_continue(cf"] {
        assert!(shader.contains(loops), "a `{loops}` region call is printed");
    }
    assert!(
        shader.contains("for (var k = 0u; k < 64u; k++)"),
        "an 8x8 matrix is copied by a loop, not unrolled"
    );
    let refresh = shader
        .split("fn rmc_refresh(")
        .nth(1)
        .expect("a refresh entry");
    assert!(refresh.contains("rmc_pure_"), "the refresh calls an owner");
    assert!(
        refresh.contains("solved_y[y_base + 0u] = "),
        "the refresh assigns `cl`"
    );
    // Solve issues the row constant 1.225 in binary32, so the literal is the
    // value the device uses, not one the WGSL compiler rounds either way.
    let issued = format!("f32({})", f64::from(1.225_f32));
    assert!(refresh.contains(&issued), "{issued} in the refresh");
    assert!(!refresh.contains("f32(1.225)"), "no binary64 row constant");
    let (sites, _) = lane_status(&files);
    assert_checks_return_sites(shader, &sites);
    let layout = file(&files, "_layout.json");
    assert!(
        layout.contains("\"typed_workspace\": {\"binding\": 6, \"cells_per_lane\": "),
        "the layout reports the workspace:\n{layout}"
    );
    let layout: serde_json::Value = serde_json::from_str(layout).expect("the layout is JSON");
    let batch = &layout["algebraic_batch"];
    assert_eq!(batch["entry"], "refresh_algebraics_batch");
    assert_eq!(batch["workgroup_size"], 64);
    let workspace_cells = &layout["typed_workspace"]["cells_per_lane"];
    let batch = shader.split_once("fn refresh_algebraics_batch(").unwrap().1;
    assert!(batch.contains("sample >= arrayLength(&solved_y) / Y_LEN"));
    assert!(batch.contains("sample >= arrayLength(&p) / P_LEN"));
    assert!(batch.contains(&format!(
        "sample >= arrayLength(&rmc_work) / {workspace_cells}u"
    )));
    assert!(batch.contains("rmc_refresh(sample * Y_LEN, sample * P_LEN, work_base)"));
}

/// The message of `model`'s lane refusal and the source it is located at.
fn refusal(model: &str) -> (String, &'static str) {
    let error = render(model).expect_err("wgsl-ode refuses the model");
    let diagnostic = error
        .chain()
        .find_map(
            |cause| match cause.downcast_ref::<rumoca::CompilerError>() {
                Some(rumoca::CompilerError::SourceDiagnosticsError { diagnostics, .. }) => {
                    diagnostics.first()
                }
                _ => None,
            },
        )
        .unwrap_or_else(|| panic!("a source diagnostic: {error:#}"));
    let span = diagnostic.labels.first().expect("a located refusal").span;
    (
        diagnostic.message.clone(),
        &SOURCE[span.start.0..span.end.0],
    )
}

/// A checked operation returns its issued fault site, which the layout
/// locates; the refresh keeps the first faulted call in the lane status.
#[test]
fn a_checked_fault_returns_its_located_site() {
    let files = render("TypedOwners.Subscripted")
        .unwrap_or_else(|_| panic!("{:?}", refusal("TypedOwners.Subscripted")));
    let shader = file(&files, "_ode.wgsl");
    let (sites, rows) = lane_status(&files);
    let sum = sites
        .iter()
        .position(|site| *site == location(SOURCE, "x[n]"))
        .unwrap_or_else(|| panic!("the subscript is a fault site: {sites:?}"));
    assert!(
        shader.contains(&format!("return {};", sum + 1)),
        "the subscript returns its site\n{shader}"
    );
    assert!(shader.contains("fn rmc_fault(work_base: u32, site: u32, row: u32)"));
    assert!(shader.contains("rmc_fault(work_base, site, 0u)"));
    assert_checks_return_sites(shader, &sites);
    assert_eq!(rows, [location(SOURCE, "y = share(n, m)")]);
}

/// Site ids run past a byte: a caller that narrowed the status to eight bits
/// would read site 256 as no fault.
#[test]
fn fault_site_ids_run_past_a_byte() {
    let sums = (1..=300)
        .map(|row| format!("    y := y + x[{row}, n];\n"))
        .collect::<String>();
    let source = format!(
        "model Many\n  parameter Integer n = 1;\n  output Real y;\nprotected\n  \
         function total\n    input Integer n;\n    output Real y;\n  protected\n    \
         Real x[300, 2];\n    Real e;\n    Integer k;\n  algorithm\n    \
         x := fill(1.0, 300, 2);\n    e := 1.0;\n    k := 0;\n    \
         while e > 1e-3 and k < 40 loop\n      e := e / 2.0;\n      k := k + 1;\n    \
         end while;\n    y := k;\n{sums}  end total;\nequation\n  y = total(n);\nend Many;\n"
    );
    let files = render_source(&source, "Many").unwrap_or_else(|error| panic!("{error:?}"));
    let (sites, _) = lane_status(&files);
    assert!(sites.len() > 256, "{} sites", sites.len());
    let shader = file(&files, "_ode.wgsl");
    for id in [256, sites.len()] {
        assert!(
            shader.contains(&format!("return {id};")),
            "site {id} returns its id"
        );
    }
    assert_checks_return_sites(shader, &sites);
}

/// An operation Solve proves cannot fault prints no check: `j + 1` and the
/// subscript `x[j]` hold constants Solve bounds, so only the loop counter's
/// `k + 1` is checked.
#[test]
fn a_proven_operation_prints_no_check() {
    let source = "model Proven\n  parameter Integer n = 2;\n  output Real y;\nprotected\n  \
         function total\n    input Integer n;\n    output Real y;\n  protected\n    \
         Real x[3];\n    Real e;\n    Integer k;\n    Integer j;\n  algorithm\n    \
         x := {1.0, 2.0, 3.0};\n    e := 1.0;\n    k := 0;\n    \
         while e > 1e-3 and k < 40 loop\n      e := e / 2.0;\n      k := k + 1;\n    \
         end while;\n    j := 1;\n    j := j + 1;\n    \
         y := e + x[j];\n  end total;\nequation\n  y = total(n);\nend Proven;\n";
    let files = render_source(source, "Proven").unwrap_or_else(|error| panic!("{error:?}"));
    let shader = file(&files, "_ode.wgsl");
    let (sites, _) = lane_status(&files);
    assert_eq!(
        sites,
        [location(source, "k + 1")],
        "only the counter can fault"
    );
    let checks = shader
        .lines()
        .filter(|line| {
            line.trim_start().starts_with("if")
                && (line.contains("RMC_I32_MAX") || line.contains(" < 1 || "))
        })
        .count();
    assert_eq!(checks, 1, "only `k + 1` is checked\n{shader}");
    assert_checks_return_sites(shader, &sites);
}

/// wgsl-ode issues every row in binary32, with or without functions: the
/// algebraic row of a function-free model holds the binary32 value of its
/// constant.
#[test]
fn a_function_free_model_prints_binary32_rows() {
    let files = render("TypedOwners.Plain").expect("wgsl-ode prints a function-free model");
    let shader = file(&files, "_ode.wgsl");
    let module = naga::front::wgsl::parse_str(shader)
        .unwrap_or_else(|error| panic!("{}\n{shader}", error.emit_to_string(shader)));
    naga::valid::Validator::new(
        naga::valid::ValidationFlags::all(),
        naga::valid::Capabilities::empty(),
    )
    .validate(&module)
    .unwrap_or_else(|error| panic!("{error:?}\n{shader}"));
    let issued = f64::from(1.225_f32).to_string();
    assert!(shader.contains(&issued), "{issued} in\n{shader}");
    assert!(
        !shader.contains("1.225)"),
        "no binary64 constant in\n{shader}"
    );
}

/// `transpose` is not among the kinds wgsl-ode prints: the target refuses at
/// the call that needs it, naming the operation.
#[test]
fn an_unprintable_typed_operation_is_refused_at_its_call() {
    let (message, located) = refusal("TypedOwners.Transposed");
    assert!(
        message.contains("lane.op.transpose") && message.contains("Target 'wgsl-ode'"),
        "{message}"
    );
    assert_eq!(located, "flip(n, {{1, 2, 3}, {4, 5, 6}})");
}

/// A kind's variant the template lacks is a kind of its own, refused at the
/// call before anything prints.
#[test]
fn an_unprinted_operation_variant_is_refused_at_its_call() {
    let (message, located) = refusal("TypedOwners.Counted");
    assert!(
        message.contains("lane.op.matrix_multiply.non_real"),
        "{message}"
    );
    assert_eq!(located, "count(n, {{1, 2}, {3, 4}})");
}

/// WGSL functions cannot recurse: a recursive function is refused at its
/// recursive call.
#[test]
fn a_recursive_typed_owner_is_refused_at_its_call() {
    let (message, located) = refusal("TypedOwners.Recursive");
    assert!(message.contains("lane.recursion"), "{message}");
    assert_eq!(located, "fact(n - 1)");
}
