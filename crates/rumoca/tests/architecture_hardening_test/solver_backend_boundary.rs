//! Concrete numerical-plugin dependency boundary (SPEC_0041 §4).

use super::*;

pub(super) fn standalone_backends(root: &Path) -> Vec<String> {
    let mut names = Vec::new();
    for entry in fs::read_dir(root.join("crates")).expect("read crates") {
        let entry = entry.expect("read crate entry");
        let name = entry.file_name().into_string().expect("crate name");
        if name.starts_with("rumoca-solver-") && entry.path().join("Cargo.toml").is_file() {
            names.push(name);
        }
    }
    names.sort();
    names
}

pub(super) fn solver_crates() -> impl Iterator<Item = String> {
    std::iter::once(String::from("rumoca-solver")).chain(standalone_backends(&workspace_root()))
}

pub(super) fn numerical_driver_files(root: &Path) -> Vec<std::path::PathBuf> {
    let mut files = Vec::new();
    for stem in [
        "numerics",
        "fmi_me/bdf",
        "fmi_me/embedded",
        "fixed_step/driver",
        "fixed_step/cartesian",
        "fixed_step/linearly_implicit",
    ] {
        let module = root.join("crates/rumoca-solver/src").join(stem);
        files.push(module.with_extension("rs"));
        collect_rs_files(&module, &mut files);
    }
    files
}

pub(super) fn backend_files(root: &Path) -> Vec<std::path::PathBuf> {
    let mut files = numerical_driver_files(root);
    for name in standalone_backends(root) {
        collect_rs_files(&root.join("crates").join(name).join("src"), &mut files);
    }
    files
}

/// Concrete solver backends consume only `rumoca-solver`'s opaque FMI ME
/// importer/host contract. Target encoders are banned from every dependency
/// table. Backend tests exercise the ME interface directly; Solve IR and its
/// evaluator are not backend fixture dependencies.
#[test]
fn concrete_solver_backends_consume_the_me_contract_only() {
    let root = workspace_root();
    let offenders = standalone_backends(&root)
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

/// Resolve transitive references from lockfiles. A standalone tool can have
/// an ignored lockfile, so also check its declared dependencies on a fresh checkout.
#[test]
fn numerical_reference_libraries_stay_out_of_the_workspace() {
    let root = workspace_root();
    let check = |path: &Path, names: BTreeSet<String>| {
        for package in ["diffsol", "nalgebra", "faer", "faer-traits"] {
            assert!(
                !names.contains(package),
                "{package} entered {}",
                path.display()
            );
        }
    };
    let lock = root.join("Cargo.lock");
    check(&lock, locked_packages(&lock));
    for dir in workspace_crate_dirs(&root) {
        let lock = dir.join("Cargo.lock");
        if lock.is_file() {
            check(&lock, locked_packages(&lock));
        }
        let manifest = dir.join("Cargo.toml");
        if manifest.is_file() {
            let content = fs::read_to_string(&manifest).expect("read crate manifest");
            let names = all_manifest_dependency_names(&content)
                .into_iter()
                .map(|(_, name)| name)
                .collect();
            check(&manifest, names);
        }
    }
}

#[test]
fn matrix_references_have_their_own_benchmark_lock() {
    let names = locked_packages(
        &workspace_root().join("examples/benchmarks/solvers/linear-algebra/Cargo.lock"),
    );
    assert!(names.contains("faer") && names.contains("nalgebra"));
    assert!(!names.contains("diffsol"));
}

#[test]
fn standalone_solver_reference_has_no_faer_dependency() {
    let names =
        locked_packages(&workspace_root().join("examples/benchmarks/solvers/diffsol/Cargo.lock"));
    assert!(
        names.contains("diffsol"),
        "keep the independent reference pinned"
    );
    assert!(!names.contains("faer") && !names.contains("faer-traits"));
}

fn locked_packages(path: &Path) -> BTreeSet<String> {
    let contents =
        fs::read_to_string(path).unwrap_or_else(|error| panic!("read {}: {error}", path.display()));
    let lock = contents
        .parse::<toml::Table>()
        .expect("valid Cargo lockfile");
    lock["package"]
        .as_array()
        .expect("locked packages")
        .iter()
        .map(|p| p["name"].as_str().expect("package name").to_owned())
        .collect()
}
