//! Host path normalization for the translation-time full-path operation.

use std::path::Path;

/// Windows canonicalization returns verbatim paths (`\\?\D:\x`, `\\?\UNC\host\x`),
/// which are not Modelica path names; map them back to the drive and UNC forms
/// a user would write. Input uses `/` separators.
pub(super) fn strip_verbatim_prefix(path: String) -> String {
    if let Some(unc) = path.strip_prefix("//?/UNC/") {
        format!("//{unc}")
    } else if let Some(rest) = path.strip_prefix("//?/") {
        rest.to_string()
    } else {
        path
    }
}

/// The Modelica path name of a host path: `/` separators and no Windows
/// verbatim prefix.
pub(super) fn path_name_text(path: &Path) -> String {
    strip_verbatim_prefix(path.to_string_lossy().replace('\\', "/"))
}

/// `ModelicaInternal_fullPathName`: the canonical absolute path of an
/// existing file or directory, otherwise the name joined to the current
/// directory unless it is absolute. A trailing separator of the name is kept.
pub(super) fn full_path_name(path: &Path, name: &str) -> String {
    let full = std::fs::canonicalize(path).unwrap_or_else(|_| {
        if path.is_absolute() {
            path.to_path_buf()
        } else {
            std::env::current_dir()
                .map(|cwd| cwd.join(path))
                .unwrap_or_else(|_| path.to_path_buf())
        }
    });
    let mut full = path_name_text(&full);
    if name.ends_with('/') && !full.ends_with('/') {
        full.push('/');
    }
    full
}
