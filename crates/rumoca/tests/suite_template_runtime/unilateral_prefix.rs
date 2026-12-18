use rumoca::Compiler;
use std::{fs, process::Command};

fn model(rows: usize) -> String {
    let library =
        include_str!("../../../../modelica/Rumoca/Benchmarks/MuJoCo/Native/LineSearch.mo");
    let functions: String = [
        "frictionZone",
        "frictionCost",
        "frictionTerms",
        "laneSum",
        "unilateralTerms",
        "scalarPrefixTerms",
    ]
    .into_iter()
    .map(|name| {
        let (_, body) = library.split_once(&format!("  function {name} ")).unwrap();
        let (body, _) = body.split_once(&format!("  end {name};")).unwrap();
        format!("function {name} {body}end {name};\n")
    })
    .collect();
    format!(
        "{functions}
model PrefixProbe
  input Real alpha, residual[{rows}], direction[{rows}], weights[{rows}];
  input Real regularization[{rows}], loss[{rows}], smooth[2];
  input Integer first, friction, active;
  output Real totals[3], remaining[2];
equation
  (totals, remaining) = scalarPrefixTerms(
    alpha, residual, direction, weights, regularization, loss, smooth,
    first, friction, active);
end PrefixProbe;"
    )
}

fn prefix_driver(rows: usize, accepts_offset: bool) -> String {
    let compiled = Compiler::new()
        .model("PrefixProbe")
        .compile_str(&model(rows), "PrefixProbe.mo")
        .unwrap();
    let files = rumoca::render_target_files(&compiled, "PrefixProbe", "fmi3", None).unwrap();
    let functions = &files
        .iter()
        .find(|file| file.path == "sources/rmc_functions.c")
        .unwrap()
        .content;
    let (_, leaf) = functions
        .split_once("static bool rmc_unilateral_prefix_")
        .expect("the guard is rendered for the checked prefix");
    let (suffix, _) = leaf.split_once('(').unwrap();
    let (body, _) = leaf.split_once("\n}\n").unwrap();
    let dispatch = if accepts_offset { "true" } else { "false" };
    format!(
        "#include <assert.h>
#include <stdbool.h>
#include <stdint.h>
#include <string.h>
static bool rmc_unilateral_prefix_{body}
}}
int main(void) {{
    double alpha = 0.0, data[{rows}] = {{0.0}}, smooth[2] = {{4.0, 1.0}};
    double totals[3], remaining[2];
    int64_t first = 0, friction = 0, limit = 0;
    const void *input[] = {{&alpha, data, data, data, data, data, smooth, &first, &friction, &limit}};
    void *output[] = {{totals, remaining}};
    for (limit = 0; limit <= {rows}; ++limit) {{
        assert(rmc_unilateral_prefix_{suffix}(input, output));
        assert(totals[1] == (limit < 4 ? 0.0 : 4.0));
        assert(remaining[0] == (limit < 4 ? 4.0 : 0.0));
    }}
    assert(!rmc_unilateral_prefix_{suffix}(input, output));
    limit = 4;
    first = 1;
    assert(rmc_unilateral_prefix_{suffix}(input, output) == {dispatch});
    first = 0;
    friction = 1;
    assert(!rmc_unilateral_prefix_{suffix}(input, output));
    return 0;
}}
"
    )
}

#[test]
fn larger_unilateral_prefix_requires_zero_start() {
    for (rows, accepts_offset) in [(8, true), (9, false), (13, false)] {
        let work = tempfile::tempdir().unwrap();
        fs::write(
            work.path().join("prefix.c"),
            prefix_driver(rows, accepts_offset),
        )
        .unwrap();
        let build = Command::new("cc")
            .current_dir(work.path())
            .args(["-std=c11", "-O2", "prefix.c", "-o", "prefix"])
            .output()
            .unwrap();
        assert!(
            build.status.success(),
            "{rows} rows: {}",
            String::from_utf8_lossy(&build.stderr)
        );
        assert!(
            Command::new(work.path().join("prefix"))
                .status()
                .unwrap()
                .success(),
            "compiled prefix guard for {rows} rows"
        );
    }
}
