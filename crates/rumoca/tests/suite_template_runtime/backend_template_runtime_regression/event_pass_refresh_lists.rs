//! SPEC_0044 ME-EVENT-006: Solve IR issues the relations the later event pass
//! refreshes before its relation settle, and each generated executor walks
//! that list. Here root 0 (`x > 0.5`) reads only a state, and root 1
//! (`y > 0.5`) reads the projected algebraic `y`: the first pass refreshes
//! both, and the pass after `pre` advances refreshes root 0 alone.
//!
//! Neither the fmi3 C profile nor rust-fixed-ode can build a friction model
//! yet, so the friction behaviour itself is proven in the linked runtime only
//! (suite_core friction_mode_after_pre_advance).

use rumoca_sim::{SimOptions, lower_dae_for_simulation};

use super::*;

const SOURCE: &str = r#"
model RefreshRoles
  Real x(start = 0, fixed = true);
  Real y;
  Boolean a;
  Boolean b;
equation
  der(x) = 1;
  y = if b then 2 * x else x;
  a = x > 0.5;
  b = y > 0.5;
end RefreshRoles;
"#;

fn compiled() -> rumoca::CompilationResult {
    Compiler::new()
        .model("RefreshRoles")
        .compile_str(SOURCE, "RefreshRoles.mo")
        .expect("the refresh-role model compiles")
}

/// The list Solve IR issues, checked against the two roots' roles: the state
/// relation is in it and the algebraic relation is not.
fn issued_list(result: &rumoca::CompilationResult) -> Vec<usize> {
    let model = lower_dae_for_simulation(&result.dae, &SimOptions::default())
        .expect("the refresh-role model lowers");
    let events = &model.problem.events;
    assert_eq!(
        events.root_relation_refresh_roles,
        [
            rumoca_ir_solve::RootRelationRefreshRole::Frozen,
            rumoca_ir_solve::RootRelationRefreshRole::AlgebraicDependent
        ],
        "root 0 reads the state, root 1 the algebraic"
    );
    assert!(
        events
            .root_relation_memory_targets
            .iter()
            .all(Option::is_some)
    );
    let list = events.frozen_refresh_roots();
    assert_eq!(
        list,
        [0],
        "the later pass refreshes the state relation only"
    );
    list
}

/// The indices between `start` and the next `end` of `text`, after `start`.
fn listed(text: &str, start: &str, end: &str) -> Vec<usize> {
    let tail = &text[text.find(start).unwrap_or_else(|| panic!("emits {start}")) + start.len()..];
    tail[..tail.find(end).expect("the list ends")]
        .split(',')
        .map(str::trim)
        .filter(|entry| !entry.is_empty())
        .map(|entry| entry.parse().expect("a root index"))
        .collect()
}

/// The body of the C function whose definition starts with `signature`.
fn c_body<'a>(source: &'a str, signature: &str) -> &'a str {
    let start = source
        .find(signature)
        .unwrap_or_else(|| panic!("emits {signature}"));
    let end = source[start..].find("\n}\n").expect("the function ends") + start;
    &source[start..end]
}

#[test]
fn fmi3_walks_the_issued_refresh_list_after_pre_advances() {
    let result = compiled();
    let list = issued_list(&result);
    let (_directory, files) = rendered_model_target(&result, "RefreshRoles", "fmi3");
    let model = &files
        .iter()
        .find(|file| file.path.ends_with("sources/model.c"))
        .expect("fmi3 emits model.c")
        .content;
    assert_eq!(listed(model, "rmc_frozen_refresh_roots[1] = {", "}"), list);
    let first = c_body(model, "Status rmc_event_pass(ModelInstance* m");
    let later = c_body(model, "Status rmc_advanced_event_pass(ModelInstance* m");
    assert!(
        first.contains("rmc_relation_refresh(m, false, &step)"),
        "{first}"
    );
    assert!(!first.contains("rmc_frozen_relation_refresh"), "{first}");
    assert!(
        later.contains("rmc_frozen_relation_refresh(m, &step)"),
        "{later}"
    );
    assert!(!later.contains("rmc_relation_refresh("), "{later}");
}

#[test]
fn rust_fixed_ode_walks_the_issued_refresh_list_after_pre_advances() {
    let result = compiled();
    let list = issued_list(&result);
    let (_directory, files) = rendered_model_target(&result, "RefreshRoles", "rust-fixed-ode");
    let module = &files
        .iter()
        .find(|file| file.path.ends_with(".rs"))
        .expect("rust-fixed-ode emits a module")
        .content;
    assert_eq!(
        listed(module, "const FROZEN_REFRESH_ROOTS: &[usize] = &[", "]"),
        list
    );
    let pass = |name: &str| {
        let line = module
            .lines()
            .find(|line| line.starts_with(&format!("const {name}: &[EventStep]")))
            .unwrap_or_else(|| panic!("emits {name}"));
        line.to_string()
    };
    let (first, later) = (pass("EVENT_PASS"), pass("ADVANCED_EVENT_PASS"));
    assert!(first.contains("EventStep::RelationRefresh,"), "{first}");
    assert!(!first.contains("FrozenRelationRefresh"), "{first}");
    assert!(
        later.contains("EventStep::FrozenRelationRefresh,"),
        "{later}"
    );
    assert!(!later.contains("EventStep::RelationRefresh,"), "{later}");
}
