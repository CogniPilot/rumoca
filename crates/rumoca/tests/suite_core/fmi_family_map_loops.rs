//! The C targets render a synthesized family owner's maps as loop nests whose
//! trip counts follow MLS §10.4.1 for every Integer step (SPEC_0040 SOLVE-C70).
//!
//! The count is computed in the template from the binder's lower bound, upper
//! bound, and step, so the cases below cover a negative step, a bound the step
//! does not divide, and an empty range. The check reads the rendered C and
//! needs no C toolchain or FMI importer. A loop is rendered either with a
//! counter (`for (size_t i0=0; i0<COUNT; ++i0)`, the index advanced after the
//! first pass) or, when the axis provably ends without overflow, as signed
//! induction on the index itself (`for (; b0[0] > END; b0[0] += STEP)`); the
//! check counts the passes of either.

use rumoca::Compiler;

const SOURCE: &str = r#"
model MapLoops
  function descending
    input Real x;
    output Real y[3];
  algorithm
    y := {x*k for k in 8:-3:1};
  end descending;
  function ascending
    input Real x;
    output Real y[2];
  algorithm
    y := {x*k for k in 0:4:7};
  end ascending;
  function grid
    input Real x;
    output Real y[2,3];
  algorithm
    y := {{x*(10*r + c) for c in 9:-4:1} for r in 3:-2:1};
  end grid;
  Real x(start = 1, fixed = true);
  Real d[3] = descending(x);
  Real a[2] = ascending(x);
  Real g[2,3] = grid(x);
equation
  der(x) = -x;
end MapLoops;
"#;

fn rendered_functions(target: &str) -> String {
    let compiled = Compiler::new()
        .model("MapLoops")
        .compile_str(SOURCE, "fmi_family_map_loops.mo")
        .unwrap_or_else(|error| panic!("MapLoops compiles: {error:?}"));
    let files = rumoca::render_target_files(&compiled, "MapLoops", target, None)
        .unwrap_or_else(|error| panic!("render {target}: {error:#}"));
    let functions = files
        .iter()
        .find(|file| file.path.ends_with("rmc_functions.c"))
        .unwrap_or_else(|| panic!("{target} renders its function sources"));
    functions.content.clone()
}

/// An integer literal as the template renders it: `INT64_C(8)` or
/// `(-INT64_C(3))`.
fn literal(text: &str) -> i64 {
    let text = text.trim();
    let text = text
        .strip_prefix('(')
        .and_then(|inner| inner.strip_suffix(')'))
        .unwrap_or(text);
    let (sign, text) = match text.strip_prefix('-') {
        Some(rest) => (-1, rest),
        None => (1, text),
    };
    let digits = text
        .strip_prefix("INT64_C(")
        .and_then(|inner| inner.strip_suffix(')'))
        .unwrap_or(text);
    sign * digits.parse::<i64>().expect("a literal bound")
}

/// The passes of `for (; b0[0] CMP END; b0[0] += STEP)` from LOWER, by running
/// it. A loop that would not end within a bound no source range here reaches
/// counts as `usize::MAX`, so a comparison that points the wrong way is caught.
fn induction_passes(lower: i64, comparison: &str, end: i64, step: i64) -> usize {
    let continues = |index: i64| match comparison {
        "<" => index < end,
        ">" => index > end,
        other => panic!("an induction comparison, not {other}"),
    };
    let (mut index, mut passes) = (lower, 0);
    while continues(index) {
        passes += 1;
        if passes > 1_000 {
            return usize::MAX;
        }
        index += step;
    }
    passes
}

/// A signed-induction loop at `position`: its header and, on the line before,
/// the index's declaration with the lower bound.
fn induction_loop(lines: &[&str], position: usize) -> Option<(usize, i64)> {
    let header = lines[position].trim().strip_prefix("for (; b0[0] ")?;
    let (comparison, header) = header.split_at(1);
    let (end, update) = header.split_once(';')?;
    let end = end.split(" && ").next()?;
    let step = update
        .trim()
        .strip_prefix("b0[0] += ")?
        .strip_suffix(") {")
        .expect("an induction step");
    let lower = lines
        .get(position.checked_sub(1)?)?
        .trim()
        .strip_prefix("int64_t b0[1]={ ")?
        .strip_suffix(" };")
        .expect("the induction index's lower bound");
    let step = literal(step);
    Some((
        induction_passes(literal(lower), comparison, literal(end), step),
        step,
    ))
}

/// Count source-family Maps before the first directional function definition.
fn map_loops(functions: &str) -> Vec<(usize, i64)> {
    let lines = functions
        .lines()
        .take_while(|line| {
            let definition = line
                .strip_prefix("static RMC_ALWAYS_INLINE int ")
                .or_else(|| line.strip_prefix("static int "));
            !(definition.is_some_and(|name| name.starts_with("rumoca_pure_directional_"))
                && line.ends_with(" {"))
        })
        .collect::<Vec<_>>();
    let mut loops = Vec::new();
    for (position, line) in lines.iter().enumerate() {
        if let Some(found) = induction_loop(&lines, position) {
            loops.push(found);
            continue;
        }
        let Some(count) = line
            .trim()
            .strip_prefix("for (size_t i0=0; i0<")
            .and_then(|rest| rest.split(';').next())
        else {
            continue;
        };
        let Some(step) = lines.get(position + 1).and_then(|next| {
            next.trim()
                .strip_prefix("if (i0) b0[0]+=")
                .map(|rest| rest.trim_end_matches(';'))
        }) else {
            continue;
        };
        let step = step
            .trim_start_matches('(')
            .trim_end_matches(')')
            .replace("INT64_C(", "")
            .replace(')', "");
        loops.push((
            count.parse().expect("a literal trip count"),
            step.parse().expect("a literal step"),
        ));
    }
    loops.sort_unstable();
    loops
}

/// `8:-3:1` visits 8, 5, 2; `0:4:7` visits 0, 4; the nested grid visits
/// rows 3, 1 and columns 9, 5, 1.
#[test]
fn map_loops_count_negative_and_non_divisible_steps_exactly() {
    for target in ["fmi2", "fmi3"] {
        assert_eq!(
            map_loops(&rendered_functions(target)),
            [(2, -2), (2, 4), (3, -4), (3, -3)],
            "{target}"
        );
    }
}

#[test]
fn directional_prototypes_precede_source_map_loops_and_bodies_follow_them() {
    let functions = "static int rumoca_pure_directional_0(void);\n\
                     for (size_t i0=0; i0<3; ++i0) {\n\
                     if (i0) b0[0]+=(-INT64_C(3));\n\
                     static int rumoca_pure_directional_0_region_2_map(void) {\n\
                     for (size_t i0=0; i0<3; ++i0) {\n\
                     if (i0) b0[0]+=(-INT64_C(3));";
    assert_eq!(map_loops(functions), [(3, -3)]);
}

#[test]
fn source_maps_keep_exact_count_step_and_presence_checks() {
    let functions = rendered_functions("fmi3");
    for (before, after) in [
        // The end of 8:-3:1 (and 3:-2:1).
        ("b0[0] > (-INT64_C(1));", "b0[0] > INT64_C(2);"),
        // The step of 8:-3:1.
        ("b0[0] += (-INT64_C(3))) {", "b0[0] += (-INT64_C(2))) {"),
        // Each comparison turned the other way.
        ("for (; b0[0] > ", "for (; b0[0] < "),
        ("for (; b0[0] < ", "for (; b0[0] > "),
        ("for (; b0[0] ", "for (; removed[0] "),
    ] {
        assert!(
            functions.contains(before),
            "the rendered witness has {before}"
        );
        assert_ne!(
            map_loops(&functions.replace(before, after)),
            [(2, -2), (2, 4), (3, -4), (3, -3)],
            "changing {before} must invalidate the source-map check"
        );
    }
}

#[test]
#[should_panic(expected = "a literal trip count")]
fn malformed_source_map_conditions_are_not_skipped() {
    map_loops("for (size_t i0=0; i0<bad; ++i0) {\nif (i0) b0[0]+=INT64_C(1);");
}

/// Both directions of the induction form: `>` with a negative step and `<`
/// with a positive one, and a comparison that points the wrong way.
#[test]
fn induction_loops_count_their_passes_in_both_directions() {
    let functions = "int64_t b0[1]={ INT64_C(8) };\n\
                     for (; b0[0] > (-INT64_C(1)); b0[0] += (-INT64_C(3))) {\n\
                     int64_t b0[1]={ INT64_C(0) };\n\
                     for (; b0[0] < INT64_C(8); b0[0] += INT64_C(4)) {";
    assert_eq!(map_loops(functions), [(2, 4), (3, -3)]);
    assert_eq!(
        map_loops(&functions.replace("b0[0] < INT64_C(8)", "b0[0] > INT64_C(8)")),
        [(0, 4), (3, -3)]
    );
    assert_eq!(
        map_loops(&functions.replace("b0[0] > (-INT64_C(1))", "b0[0] < (-INT64_C(1))")),
        [(0, -3), (2, 4)]
    );
}
