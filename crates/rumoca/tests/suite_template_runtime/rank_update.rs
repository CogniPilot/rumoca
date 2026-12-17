use rumoca::Compiler;
use rumoca_compile::codegen::targets::RenderedTargetFile;
use std::{fs, path::Path, process::Command};

const MODEL: &str = r#"
model RankUpdateProbe
  input Real lower[7,7];
  input Real vector[7];
  input Boolean add;
  output Real factor[7,7];
  output Integer rank;
equation
  (factor, rank) = update(lower, vector, add);
end RankUpdateProbe;
"#;

fn source() -> String {
    let library = include_str!("../../../../modelica/Rumoca/Benchmarks/MuJoCo/Native/Cholesky.mo");
    let (_, update) = library.split_once("  function update ").unwrap();
    let (update, _) = update.split_once("  end update;").unwrap();
    format!("function update {update}\nend update;\n{MODEL}")
}

fn render(source: &str) -> Vec<RenderedTargetFile> {
    let compiled = Compiler::new()
        .model("RankUpdateProbe")
        .compile_str(source, "RankUpdateProbe.mo")
        .unwrap();
    rumoca::render_target_files(&compiled, "RankUpdateProbe", "fmi3", None).unwrap()
}

fn kernel(files: &[RenderedTargetFile]) -> Option<&str> {
    let source = &files
        .iter()
        .find(|f| f.path == "sources/rmc_functions.c")?
        .content;
    source.lines().find_map(|line| {
        line.strip_prefix("static int64_t rmc_rank_update_")
            .and_then(|rest| rest.split_once('(').map(|(name, _)| name))
    })
}

#[test]
fn rank_update_specialization_requires_the_evolving_guard_and_operation_order() {
    let source = source();
    assert!(kernel(&render(&source)).is_some());
    for altered in [
        source.replace("if work[column] <> 0 then", "if vector[column] <> 0 then"),
        source.replace("*inverseCosine;", "/cosine;"),
    ] {
        assert_ne!(altered, source);
        assert!(kernel(&render(&altered)).is_none());
    }
}

#[test]
fn odd_rank_update_emission_matches_the_sequential_recurrence() {
    let files = render(&source());
    let symbol = kernel(&files).expect("the emitted checked rank update");
    let work = tempfile::tempdir().unwrap();
    for file in &files {
        if let Some(name) = file.path.strip_prefix("sources/") {
            fs::write(work.path().join(name), &file.content).unwrap();
        }
    }
    let entry = work.path().join("rmc_functions.c");
    let mut functions = fs::read_to_string(&entry).unwrap();
    functions.push_str(&format!(
        "\n#define ENTRY rmc_rank_update_{symbol}\n{}",
        include_str!("rank_update_driver.c"),
    ));
    fs::write(entry, functions).unwrap();

    let headers = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers");
    let output = Command::new("cc")
        .current_dir(work.path())
        .args([
            "-std=c11",
            "-O3",
            "-ffp-contract=off",
            "-fno-math-errno",
            "-I",
        ])
        .arg(headers)
        .args([
            "model.c",
            "rmc_functions.c",
            "rmc_rows.c",
            "rmc_assign.c",
            "rmc_isolators.c",
            "rmc_jacobian.c",
            "-lm",
            "-o",
            "rank-update",
        ])
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let output = Command::new(work.path().join("rank-update"))
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}
