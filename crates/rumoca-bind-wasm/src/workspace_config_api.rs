use std::path::{Path, PathBuf};

use indexmap::IndexMap;
use rumoca_compile::workspace::{
    WorkspaceConfig, is_workspace_config_filename, workspace_source_plan_from_files,
};
use wasm_bindgen::prelude::*;

use crate::WasmError;

fn parse_workspace_config_files(
    workspace_sources_json: &str,
) -> Result<Vec<(PathBuf, String)>, WasmError> {
    let trimmed = workspace_sources_json.trim();
    if trimmed.is_empty() {
        return Ok(Vec::new());
    }
    let map: IndexMap<String, String> = serde_json::from_str(trimmed)
        .map_err(|e| WasmError::new(format!("Invalid workspace sources JSON: {e}")))?;
    Ok(map
        .into_iter()
        .filter(|(path, _)| {
            Path::new(path)
                .file_name()
                .and_then(|name| name.to_str())
                .is_some_and(is_workspace_config_filename)
        })
        .map(|(path, content)| (PathBuf::from(path), content))
        .collect())
}

#[wasm_bindgen]
pub fn workspace_effective_source_roots(
    workspace_sources_json: &str,
    focus_path: &str,
) -> Result<String, WasmError> {
    let focus_path = Path::new(focus_path.trim());
    let config = WorkspaceConfig::load_from_files(
        Path::new(""),
        focus_path,
        parse_workspace_config_files(workspace_sources_json)?,
    )
    .map_err(|e| WasmError::new(format!("Workspace config error: {e}")))?;
    let roots = config.effective_source_roots_for(focus_path);
    serde_json::to_string(&roots).map_err(|e| WasmError::new(format!("JSON error: {e}")))
}

/// Compiler-owned catalogue and exact focused load plan, including valid
/// named scenario roots. The browser only assembles files according to it.
#[wasm_bindgen]
pub fn workspace_source_plan(
    workspace_sources_json: &str,
    focus_path: &str,
) -> Result<String, WasmError> {
    let map: IndexMap<String, String> = serde_json::from_str(workspace_sources_json)
        .map_err(|error| WasmError::new(format!("Invalid workspace sources JSON: {error}")))?;
    let files = map
        .into_iter()
        .map(|(path, text)| (PathBuf::from(path), text))
        .collect::<Vec<_>>();
    let plan = workspace_source_plan_from_files(Path::new(""), Path::new(focus_path), &files)
        .map_err(|error| WasmError::new(format!("Workspace source plan: {error}")))?;
    serde_json::to_string(&plan).map_err(|error| WasmError::new(format!("JSON error: {error}")))
}
