// Identity only; no migration authorization is issued here.
pub mod web_assets;

mod path_case_check;
mod traversal_policy_check;

/// Run Git in the selected worktree even when a hook exports its own index.
pub fn git_at(root: &std::path::Path) -> std::process::Command {
    let mut command = std::process::Command::new("git");
    for variable in ["GIT_DIR", "GIT_INDEX_FILE", "GIT_WORK_TREE"] {
        command.env_remove(variable);
    }
    command.arg("-C").arg(root);
    command
}

pub fn run_traversal_policy_check() -> anyhow::Result<()> {
    traversal_policy_check::run()
}

/// Fails when two tracked paths differ only in case (#1062).
pub fn run_path_case_check(root: &std::path::Path) -> anyhow::Result<()> {
    path_case_check::run(root)
}
