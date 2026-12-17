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

const RETAINED: &str = r#"
function carryUpdate
  input Real seed[7,7];
  input Real updateVector[7];
  input Integer steps;
  input Boolean alternate;
  input Boolean useResult;
  output Real factor[7,7];
  output Real observed;
protected
  Real current[7,7];
  Real candidate[7,7];
  Real work[7];
  Integer rank;
algorithm
  current := seed;
  observed := 0;
  for pass in 1:4 loop
    if pass > steps then
      break;
    end if;
    if alternate then
      work := 2*updateVector;
      (candidate, rank) := update(current, work, true);
      OBSERVATION
      if rank == 7 then
        current := candidate;
      else
        current := seed;
      end if;
    else
      observed := 0;
    end if;
  end for;
  if useResult then
    factor := current;
  else
    factor := seed;
  end if;
end carryUpdate;

model RankUpdateProbe
  input Real seed[7,7];
  input Real updateVector[7];
  input Integer steps;
  input Boolean alternate;
  input Boolean useResult;
  output Real factor[7,7];
  output Real observed;
equation
  (factor, observed) = carryUpdate(seed, updateVector, steps, alternate, useResult);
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
fn retained_rank_result_shares_storage_only_after_the_last_seed_read() {
    let control = source();
    for (observation, expect_bound, expect_work) in [
        ("observed := rank;", true, true),
        ("observed := work[if rank == 7 then 1 else 2];", true, false),
        (
            "observed := current[if rank == 7 then 1 else 2, 1];",
            false,
            false,
        ),
    ] {
        let model = RETAINED.replace("OBSERVATION", observation);
        let files = render(&control.replace(MODEL, &model));
        let source = &files
            .iter()
            .find(|file| file.path == "sources/rmc_functions.c")
            .unwrap()
            .content;
        assert!(!source.lines().any(|line| {
            line.trim_start()
                .starts_with("{ int status=rumoca_pure_directional_")
                && (line.contains("_with_result(") || line.contains("_with_rank_work("))
        }));
        let bound = retained_rank_destinations(source);
        assert!(!bound.is_empty());
        assert!(
            bound
                .into_iter()
                .all(|plan| plan == (expect_bound, expect_work))
        );
    }
}

fn retained_rank_destinations(source: &str) -> Vec<(bool, bool)> {
    let mut bindings = std::collections::BTreeSet::new();
    let mut destinations = Vec::new();
    for line in source.lines().map(str::trim) {
        if let Some(name) = line.strip_prefix("#undef ") {
            bindings.remove(name);
        }
        if let Some((name, address)) = line
            .strip_prefix("#define ")
            .and_then(|line| line.split_once(' '))
            && address.contains("RMC_TYPED_OUTPUT(out[")
        {
            bindings.insert(name);
        }
        if line.starts_with("{ int status=rumoca_pure_")
            && !line.starts_with("{ int status=rumoca_pure_directional_")
            && (line.contains("_with_result(") || line.contains("_with_rank_work("))
            && let Some((_, outputs)) = line.split_once("(void*[]){")
            && let Some((factor, _)) = outputs.trim_start().split_once(',')
        {
            destinations.push((bindings.contains(factor), line.contains("_with_rank_work(")));
        }
    }
    destinations
}

#[test]
fn retained_rank_borrows_read_only_work_vectors() {
    let control = source();
    for work in [
        "fill(0.0, 20)",
        "{1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0, \
          11.0, 12.0, 13.0, 14.0, 15.0, 16.0, 17.0, 18.0, 19.0, 20.0}",
    ] {
        let model = RETAINED
            .replace('7', "20")
            .replace("2*updateVector", work)
            .replace("OBSERVATION", "observed := rank;");
        let files = render(&control.replace(MODEL, &model));
        let source = &files
            .iter()
            .find(|file| file.path == "sources/rmc_functions.c")
            .unwrap()
            .content;
        let plans = retained_rank_destinations(source);
        assert!(!plans.is_empty());
        assert!(plans.into_iter().all(|plan| plan == (true, false)));
        assert!(
            source
                .lines()
                .any(|line| { line.starts_with("static const double r") && line.contains("[20]") })
        );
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
        "\n#define ENTRY rmc_rank_update_{symbol}_staged\n{}",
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
