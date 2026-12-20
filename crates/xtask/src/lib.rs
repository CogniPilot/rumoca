// Identity only; no migration authorization is issued here.
pub mod web_assets;

mod path_case_check;
mod traversal_policy_check;

pub fn run_traversal_policy_check() -> anyhow::Result<()> {
    traversal_policy_check::run()
}

/// Fails when two tracked paths differ only in case (#1062).
pub fn run_path_case_check(root: &std::path::Path) -> anyhow::Result<()> {
    path_case_check::run(root)
}
