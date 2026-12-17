use rumoca::Compiler;

const SOURCE: &str = r#"
function packedOrIdentity
  input Real factor[10];
  input Integer columns[10];
  input Integer ends[4];
  input Real inverse[4];
  input Real rhs[4];
  input Boolean solve;
  output Real result[4];
algorithm
  if solve then
    result := BLAS.solveLD(factor, columns, ends, inverse, rhs);
  else
    result := rhs;
  end if;
end packedOrIdentity;

model PackedRoute
  constant Integer columns[10] = {1,1,2,1,2,3,1,2,3,4};
  constant Integer ends[4] = {1,3,6,10};
  input Integer runtimeColumns[10];
  input Boolean solve;
  input Real factor[10];
  input Real inverse[4];
  input Real rhs[4];
  output Real specialized[4];
  output Real generic[4];
equation
  specialized = packedOrIdentity(factor, columns, ends, inverse, rhs, solve);
  generic = packedOrIdentity(factor, runtimeColumns, ends, inverse, rhs, solve);
end PackedRoute;
"#;

#[test]
fn fmi_selects_checked_nested_packed_substitution_only_for_literal_inputs() {
    let blas = include_str!("../../../../modelica/Rumoca/Benchmarks/MuJoCo/Native/BLAS.mo")
        .replace("within Rumoca.Benchmarks.MuJoCo.Native;", "");
    let result = Compiler::new()
        .model("PackedRoute")
        .compile_str(&format!("{blas}\n{SOURCE}"), "PackedRoute.mo")
        .unwrap();
    let files = rumoca::render_target_files(&result, "PackedRoute", "fmi3", None).unwrap();
    let source = |path| &files.iter().find(|file| file.path == path).unwrap().content;
    let assignments = source("sources/rmc_assign.c");
    assert!(
        assignments.lines().any(|line| {
            line.contains("status=rumoca_scalar_pure_") && line.contains("_packed")
        })
    );
    assert!(
        assignments.lines().any(|line| {
            line.contains("status=rumoca_scalar_pure_") && !line.contains("_packed")
        })
    );
    let functions = source("sources/rmc_functions.c");
    assert!(functions.contains("static int rmc_packed_substitution_"));
    assert!(functions.lines().any(|line| {
        line.contains("rumoca_pure_")
            && line.contains("_packed")
            && line.contains("RMC_TYPED_CHILD")
    }));
}
