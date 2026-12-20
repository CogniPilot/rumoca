//! The FMI target prints a call with literal index tables through its
//! checked packed substitution and keeps the generic call for runtime
//! tables (SOLVE-C147). Rendering needs no C toolchain; the compiled
//! factor's behaviour is checked in the template runtime suite.

use rumoca::Compiler;

/// The rendered `sources/<path>` of `files`.
fn source<'f>(
    files: &'f [rumoca_compile::codegen::targets::RenderedTargetFile],
    path: &str,
) -> &'f str {
    &files.iter().find(|file| file.path == path).unwrap().content
}

/// Both a packed and a generic scalar call are printed.
fn assert_packed_and_generic_calls(assignments: &str) {
    for packed in [true, false] {
        assert!(
            assignments.lines().any(|line| {
                line.contains("status=rumoca_scalar_pure_") && line.contains("_packed") == packed
            }),
            "packed={packed}:\n{assignments}"
        );
    }
}

#[test]
fn fmi_selects_checked_nested_packed_substitution_only_for_literal_inputs() {
    let blas = include_str!("../../../../modelica/Rumoca/Benchmarks/MuJoCo/Native/BLAS.mo")
        .replace("within Rumoca.Benchmarks.MuJoCo.Native;", "");
    let route = include_str!("../fixtures/packed_substitution/PackedRoute.mo");
    let result = Compiler::new()
        .model("PackedRoute")
        .compile_str(&format!("{blas}\n{route}"), "PackedRoute.mo")
        .unwrap();
    let files = rumoca::render_target_files(&result, "PackedRoute", "fmi3", None).unwrap();
    assert_packed_and_generic_calls(source(&files, "sources/rmc_assign.c"));
    let functions = source(&files, "sources/rmc_functions.c");
    assert!(functions.contains("void rmc_packed_substitution_"));
    assert!(functions.lines().any(|line| {
        line.contains("rumoca_pure_")
            && line.contains("_packed")
            && line.contains("RMC_TYPED_CHILD")
    }));
}

#[test]
fn fmi_renders_checked_packed_inertia_loops_from_the_modelica_function() {
    let inertia = include_str!("../../../../modelica/Rumoca/MultiBodyLie/TreeInertia.mo");
    let (_, functions) = inertia.split_once("  function factor ").unwrap();
    let route = include_str!("../fixtures/packed_substitution/AncestryRoute.mo");
    let source_text = format!("package TreeInertia\n  function factor {functions}\n{route}");
    let result = Compiler::new()
        .model("AncestryRoute")
        .compile_str(&source_text, "AncestryRoute.mo")
        .unwrap();
    let files = rumoca::render_target_files(&result, "AncestryRoute", "fmi3", None).unwrap();
    let functions = source(&files, "sources/rmc_functions.c");
    assert!(functions.contains("void rmc_packed_ancestry_factor_"));
    assert!(functions.contains("void rmc_packed_ancestry_solve_"));
    assert!(functions.contains("static const int64_t a2[9]"));
    assert!(functions.contains("static const int64_t a3[36]"));
    assert!(functions.contains("trunc(in[3][k])"));
    assert_packed_and_generic_calls(source(&files, "sources/rmc_assign.c"));
}

const GATHER_ROUTE: &str = r#"
function pick
  input Real x[4];
  input Integer order[3];
  output Real y[3];
algorithm
  for k in 1:3 loop
    y[k] := x[order[k]];
  end for;
end pick;

model GatherRoute
  constant Integer order[3] = {4, 1, 3};
  input Integer runtimeOrder[3];
  input Real x[4];
  output Real specialized[3];
  output Real generic[3];
equation
  specialized = pick(x, order);
  generic = pick(x, runtimeOrder);
end GatherRoute;
"#;

/// A call that only moves input cells through a literal table prints as one
/// gather through a literal address table (SOLVE-C147).
#[test]
fn fmi_prints_a_literal_table_move_as_a_checked_gather() {
    let result = Compiler::new()
        .model("GatherRoute")
        .compile_str(GATHER_ROUTE, "GatherRoute.mo")
        .unwrap();
    let files = rumoca::render_target_files(&result, "GatherRoute", "fmi3", None).unwrap();
    let functions = source(&files, "sources/rmc_functions.c");
    assert!(
        functions.contains("void rmc_packed_literal_gather_"),
        "{functions}"
    );
    assert_packed_and_generic_calls(source(&files, "sources/rmc_assign.c"));
}
