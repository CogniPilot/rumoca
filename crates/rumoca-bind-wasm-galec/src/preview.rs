//! Source previews use flat names so model and kernel includes resolve together.
//! Container directories, manifests and archives belong to native packaging.
use std::path::Path;

use rumoca_compile::codegen::targets::{
    RenderedTargetFile, TargetBundle, TargetManifest, TargetTemplateSource, safe_target_join,
};
use serde_json::{Value, json};

pub(super) enum Selection {
    Model,
    // The editor already owns the input Algorithm Code, even for a production target.
    EditedC,
}

pub(super) fn render(
    bundle: &TargetBundle,
    manifest: &TargetManifest,
    model: &str,
    target: &str,
    selection: Selection,
    render_template: impl Fn(&str, bool) -> Result<String, String>,
) -> Result<Value, String> {
    let alg = matches!(selection, Selection::Model) && target != super::EMBEDDED_C_GALEC_TARGET;
    let c = target != super::GALEC_TARGET;
    let mut files = Vec::<RenderedTargetFile>::new();
    for entry in &manifest.files {
        let path = render_template(&entry.path, c)?;
        let path = Path::new(path.trim());
        let is_c = match path.extension().and_then(|ext| ext.to_str()) {
            Some("alg") if alg => false,
            Some("h" | "c") if c => true,
            _ => continue,
        };
        safe_target_join(Path::new("."), path).map_err(|error| error.to_string())?;
        let name = path
            .file_name()
            .and_then(|name| name.to_str())
            .ok_or_else(|| format!("Invalid GALEC preview path: {}", path.display()))?;
        if name.contains(['\\', ':', '\0']) || name.trim() != name {
            return Err(format!("Invalid GALEC source name: {name}"));
        }
        if files.iter().any(|file| file.path == name) {
            return Err(format!("Duplicate GALEC source name: {name}"));
        }
        let template = bundle
            .template_source(&entry.template)
            .map_err(|error| error.to_string())?;
        let content = render_template(template.as_ref(), is_c)?;
        if content.trim().is_empty() {
            return Err(format!("Empty GALEC source: {name}"));
        }
        files.push(RenderedTargetFile {
            path: name.to_owned(),
            content,
        });
    }

    // The caller opens the first file. Keep manifest order for all other files.
    let index = |ext: &str| {
        let name = format!("{model}.{ext}");
        files
            .iter()
            .position(|file| file.path == name)
            .ok_or_else(|| format!("Missing GALEC source: {name}"))
    };
    let first = index(if alg { "alg" } else { "c" })?;
    // Derive the legacy model-only fields from the same checked source list.
    let mut result = json!({
        "ok": true, "target": target, "model_identifier": model,
        "c_header": if c { &files[index("h")?].content } else { "" },
        "c_source": if c { &files[index("c")?].content } else { "" },
    });
    if matches!(selection, Selection::Model) {
        result["alg"] = json!(if alg { &files[first].content } else { "" });
    }
    files[..=first].rotate_right(1);
    result["files"] = json!(files);
    Ok(result)
}
