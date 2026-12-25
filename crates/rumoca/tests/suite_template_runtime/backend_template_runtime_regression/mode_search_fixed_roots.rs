//! SPEC_0044 ME-EVENT-008: Solve IR lists the relations whose side is fixed
//! for a whole event pass, and the mode search of each generated executor
//! leaves exactly those out of a cycle's candidates.
//!
//! In `FixedForThePass`, `c` reads only `pre(k)`, which a pass holds, while
//! `a` reads the state `x` and `b` the algebraic `y`. The fmi3 C profile
//! refuses a discrete row that reads `pre` (the friction-target gap), so no
//! model it accepts lists a relation yet: its test checks the empty issued
//! list and the walk the template emits for it.

use rumoca_sim::{SimOptions, lower_dae_for_simulation};

use super::*;

const FIXED_FOR_THE_PASS: &str = r#"
model FixedForThePass
  Real x(start = 0, fixed = true);
  Real y;
  Boolean a;
  Boolean b;
  discrete Real k(start = 0, fixed = true);
  Boolean c;
equation
  der(x) = 1;
  y = if b then 2 * x else x;
  a = x > 0.5;
  b = y > 0.5;
  when a then
    k = pre(k) + 1;
  end when;
  c = pre(k) > 0.5;
end FixedForThePass;
"#;

const NONE_FIXED: &str = r#"
model NoneFixed
  Real x(start = 0, fixed = true);
  Real y;
  Boolean a;
  Boolean b;
equation
  der(x) = 1;
  y = if b then 2 * x else x;
  a = x > 0.5;
  b = y > 0.5;
end NoneFixed;
"#;

fn compiled(model: &str, source: &str) -> rumoca::CompilationResult {
    Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .expect("the model compiles")
}

/// The list Solve IR issues, after checking how many relations it names.
fn issued_list(result: &rumoca::CompilationResult, expected: usize) -> Vec<usize> {
    let model =
        lower_dae_for_simulation(&result.dae, &SimOptions::default()).expect("the model lowers");
    let list = model.problem.events.pass_fixed_relation_roots.clone();
    assert_eq!(list.len(), expected, "{list:?}");
    list
}

fn body<'a>(source: &'a str, signature: &str) -> &'a str {
    let start = source
        .find(signature)
        .unwrap_or_else(|| panic!("emits {signature}"));
    let end = source[start..].find("\n}\n").expect("the function ends") + start;
    &source[start..end]
}

#[test]
fn rust_fixed_ode_mode_search_leaves_out_the_issued_fixed_relations() {
    let result = compiled("FixedForThePass", FIXED_FOR_THE_PASS);
    let list = issued_list(&result, 1);
    let (_directory, files) = rendered_model_target(&result, "FixedForThePass", "rust-fixed-ode");
    let module = &files
        .iter()
        .find(|file| file.path.ends_with(".rs"))
        .expect("rust-fixed-ode emits a module")
        .content;
    let start = "const PASS_FIXED_ROOTS: &[usize] = &[";
    let tail = &module[module.find(start).expect("emits PASS_FIXED_ROOTS") + start.len()..];
    let emitted = tail[..tail.find(']').expect("the list ends")]
        .split(',')
        .map(str::trim)
        .filter(|entry| !entry.is_empty())
        .map(|entry| entry.parse::<usize>().expect("a root index"))
        .collect::<Vec<_>>();
    assert_eq!(emitted, list);
    let search = body(module, "fn ev_mode_candidates(");
    assert!(
        search.contains("for &root in PASS_FIXED_ROOTS {\n        cycling[root] = false;")
            && search.contains("for &root in PASS_FIXED_ROOTS {\n        joined[root] = false;"),
        "{search}"
    );
}

#[test]
fn fmi3_mode_search_walks_the_issued_fixed_relation_list() {
    let result = compiled("NoneFixed", NONE_FIXED);
    issued_list(&result, 0);
    let (_directory, files) = rendered_model_target(&result, "NoneFixed", "fmi3");
    let model = &files
        .iter()
        .find(|file| file.path.ends_with("sources/model.c"))
        .expect("fmi3 emits model.c")
        .content;
    assert!(
        model.contains("#define RMC_PASS_FIXED_COUNT 0\n"),
        "the issued list is empty"
    );
    let search = body(model, "static size_t rmc_mode_candidates(");
    assert!(
        search.contains("for (size_t k = 0; k != RMC_PASS_FIXED_COUNT; ++k) cycling[rmc_pass_fixed_roots[k]] = false;")
            && search.contains("for (size_t k = 0; k != RMC_PASS_FIXED_COUNT; ++k) joined[rmc_pass_fixed_roots[k]] = false;"),
        "{search}"
    );
}
