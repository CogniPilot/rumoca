//! Concrete numerical-plugin dependency boundary (SPEC_0041 §4).

use super::*;

/// Concrete solver backends consume only `rumoca-solver`'s opaque FMI ME
/// importer/host contract. Target encoders are banned from every dependency
/// table. Backend tests exercise the ME interface directly; Solve IR and its
/// evaluator are not backend fixture dependencies.
#[test]
fn concrete_solver_backends_consume_the_me_contract_only() {
    let root = workspace_root();
    let offenders = [
        "rumoca-solver-bdf",
        "rumoca-solver-rk45",
        "rumoca-solver-semiimplicit",
        "rumoca-solver-velimplicit",
    ]
    .iter()
    .flat_map(|crate_name| solver_backend_boundary_offenders(&root, crate_name))
    .collect::<Vec<_>>();

    assert!(
        offenders.is_empty(),
        "concrete solver backends consume only rumoca-solver's opaque FMI ME importer/host \
contract; phase, compiler IR/evaluator, facade, and rumoca-exec-* dependencies are forbidden \
in every dependency table: {offenders:?}"
    );
}

fn solver_backend_boundary_offenders(root: &Path, crate_name: &str) -> Vec<String> {
    let cargo_toml = root.join(format!("crates/{crate_name}/Cargo.toml"));
    let content = fs::read_to_string(&cargo_toml).expect("read solver backend Cargo.toml");
    all_manifest_dependency_names(&content)
        .into_iter()
        .filter(|(section, dependency)| solver_backend_dep_is_banned(section, dependency))
        .map(|(section, dependency)| format!("{crate_name} {section} {dependency}"))
        .collect()
}

pub(super) fn solver_backend_dep_is_banned(_section: &str, dependency: &str) -> bool {
    const BANNED_EXACT: &[&str] = &[
        "rumoca-compile",
        "rumoca-ir-ast",
        "rumoca-ir-flat",
        "rumoca-ir-dae",
        "rumoca-eval-ast",
        "rumoca-eval-flat",
        "rumoca-eval-dae",
        "rumoca-sim",
    ];

    matches!(dependency, "rumoca-ir-solve" | "rumoca-eval-solve")
        || dependency.starts_with("rumoca-phase-")
        || dependency.starts_with("rumoca-exec-")
        || dependency == "rumoca-phase-codegen"
        || BANNED_EXACT.contains(&dependency)
}

/// Cargo locks optional, build, dev and target-specific dependencies too,
/// including renamed dependencies under their actual package names.
#[test]
fn diffsol_is_exclusive_to_the_standalone_solver_benchmark() {
    let root = workspace_root();
    let locked = |file: &str| {
        fs::read_to_string(root.join(file))
            .expect("read checked-in lockfile")
            .lines()
            .any(|line| line == "name = \"diffsol\"")
    };
    assert!(
        !locked("Cargo.lock"),
        "Diffsol entered the Rumoca workspace"
    );
    assert!(
        locked("benches/solvers/diffsol/Cargo.lock"),
        "keep the comparison pinned independently from the Rumoca workspace"
    );
}
