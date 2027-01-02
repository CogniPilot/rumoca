//! Ownership of local Python compiler inputs. A directory scan can withdraw
//! files it loaded from disk, never inline documents or a library source set.

use std::collections::BTreeSet;
use std::fs;
use std::path::Path;

use rumoca_compile::compile::{Session, SessionChange, SessionConfig};
use rumoca_compile::parsing::collect_compile_unit_source_files;
use rumoca_compile::source_roots::{canonical_path_key, source_root_source_set_key};

use crate::PyRuntimeStringError;

pub(crate) enum Source<'a> {
    File(&'a str),
    Inline(&'a str),
}

/// File-backed tasks cannot see unrelated documents from Session.loads or
/// a previous scenario. Keep one bounded incremental session for the active
/// model file. Switching files still benefits from the parsed root disk cache.
pub(crate) struct FileOperations {
    pub(crate) numerics: bool,
    active: Option<(String, Box<CompileSession>)>,
}

impl FileOperations {
    pub(crate) fn new(numerics: bool) -> Self {
        Self {
            numerics,
            active: None,
        }
    }

    pub(crate) fn for_file(&mut self, path: &str) -> &mut CompileSession {
        let key = canonical_path_key(path);
        if self.active.as_ref().is_some_and(|(old, _)| old != &key) {
            self.active = None;
        }
        let (_, session) = self.active.get_or_insert_with(|| {
            let config = SessionConfig {
                user_numerics: self.numerics,
                ..SessionConfig::default()
            };
            (key, Box::new(CompileSession::new(config)))
        });
        session
    }
}

pub(crate) struct CompileSession {
    pub(crate) compiler: Session,
    disk_files: BTreeSet<String>,
    selected_sets: Vec<String>,
}

impl CompileSession {
    pub(crate) fn new(config: SessionConfig) -> Self {
        Self {
            compiler: Session::new(config),
            disk_files: BTreeSet::new(),
            selected_sets: Vec::new(),
        }
    }

    /// Reconcile at the load boundary, after merging session and operation
    /// roots. Record membership before any fallible load so the next request
    /// also withdraws partially loaded roots. Inline libraries are separate.
    pub(crate) fn select_roots(&mut self, paths: &[String]) {
        let next = paths
            .iter()
            .map(|path| source_root_source_set_key(path))
            .collect::<Vec<_>>();
        let shared = self
            .selected_sets
            .iter()
            .zip(&next)
            .take_while(|(a, b)| a == b)
            .count();
        for key in &self.selected_sets[shared..] {
            self.compiler.remove_source_set(key);
        }
        self.selected_sets = next;
    }

    pub(crate) fn load_local(
        &mut self,
        input: Source<'_>,
        source: &str,
    ) -> Result<String, PyRuntimeStringError> {
        let (filename, on_disk) = match input {
            Source::File(path) => (path, true),
            Source::Inline(path) => (path, false),
        };
        let uri = canonical_path_key(filename);
        let mut change = SessionChange::default();
        if Path::new(filename).is_file() {
            self.scan_siblings(&uri, &mut change)?;
        }
        if on_disk {
            self.disk_files.insert(uri.clone());
        } else {
            self.disk_files.remove(&uri);
        }
        self.queue_if_changed(&mut change, &uri, source);
        self.compiler.apply_change(change);
        Ok(uri)
    }

    fn scan_siblings(
        &mut self,
        requested: &str,
        change: &mut SessionChange,
    ) -> Result<(), PyRuntimeStringError> {
        let files = collect_compile_unit_source_files(Path::new(requested))
            .map_err(|e| PyRuntimeStringError(format!("Compile-unit error: {e}")))?;
        let mut seen = BTreeSet::new();
        for path in files {
            let uri = canonical_path_key(&path.to_string_lossy());
            if uri == requested
                || (self.compiler.get_document(&uri).is_some() && !self.disk_files.contains(&uri))
            {
                continue;
            }
            let text = fs::read_to_string(&path)
                .map_err(|e| PyRuntimeStringError(format!("Failed to read {uri}: {e}")))?;
            self.queue_if_changed(change, &uri, &text);
            seen.insert(uri);
        }
        // Other compile units stay loaded. Only withdraw paths absent on disk.
        let mut removed = Vec::new();
        for uri in self.disk_files.difference(&seen) {
            if uri != requested
                && !Path::new(uri)
                    .try_exists()
                    .map_err(|e| PyRuntimeStringError(format!("Failed to inspect {uri}: {e}")))?
            {
                change.remove_file(uri);
                removed.push(uri.clone());
            }
        }
        for uri in removed {
            self.disk_files.remove(&uri);
        }
        self.disk_files.extend(seen);
        Ok(())
    }

    // apply_change processes every entry if any part of the batch changed.
    fn queue_if_changed(&self, change: &mut SessionChange, uri: &str, text: &str) {
        if self
            .compiler
            .get_document(uri)
            .is_none_or(|doc| doc.content.as_ref() != text)
        {
            change.set_file_text(uri, text);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::compile_source_in_session;
    use rumoca_compile::compile::{RecomputePhase, capture_recomputes};
    use std::time::{SystemTime, UNIX_EPOCH};

    #[test]
    fn sibling_edits_reuse_unchanged_documents_and_removals_drop_old_classes() {
        let stamp = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        let root = std::env::temp_dir().join(format!("rumoca-py-{}-{stamp}", std::process::id()));
        fs::create_dir(&root).unwrap();
        let main = root.join("Main.mo");
        let dependency = root.join("Part.mo");
        let independent = root.join("Other.mo");
        let source = "model Main Part part; end Main;";
        let part = "model Part Real x; equation x = 1; end Part;";
        fs::write(&main, source).unwrap();
        fs::write(&dependency, part).unwrap();
        fs::write(&independent, "model Other end Other;").unwrap();
        let load = |inputs: &mut CompileSession| {
            compile_source_in_session(
                inputs,
                source,
                Some("Main"),
                Source::File(main.to_str().unwrap()),
                &[],
            )
        };
        let mut inputs = CompileSession::new(SessionConfig::default());
        let (_, cold) = capture_recomputes(|| load(&mut inputs).unwrap());
        assert!(
            cold.iter()
                .any(|event| matches!(event.phase, RecomputePhase::Model(_)))
        );
        let (_, warm) = capture_recomputes(|| load(&mut inputs).unwrap());
        assert!(warm.is_empty(), "{warm:?}");

        fs::write(&independent, "model Other Real y = 2; end Other;").unwrap();
        let (_, edited) = capture_recomputes(|| load(&mut inputs).unwrap());
        assert_eq!(
            edited
                .iter()
                .filter(|e| e.phase == RecomputePhase::Parse)
                .count(),
            1
        );
        assert!(
            !edited
                .iter()
                .any(|e| matches!(e.phase, RecomputePhase::Model(_))),
            "{edited:?}"
        );

        fs::remove_file(&dependency).unwrap();
        assert!(load(&mut inputs).is_err());
        fs::write(&dependency, part).unwrap();
        load(&mut inputs).unwrap();
        // An inline overlay now owns the former disk URI.
        inputs
            .load_local(Source::Inline(dependency.to_str().unwrap()), part)
            .unwrap();
        fs::remove_file(&dependency).unwrap();
        load(&mut inputs).unwrap();
        fs::remove_dir_all(root).unwrap();
    }

    /// A file that is a source root and is also loaded by path is one
    /// document, however the root's path is spelled. The inline model is the
    /// first source that needs the root, so the root is loaded beside the
    /// copy the earlier load left.
    #[test]
    fn a_file_loaded_by_path_and_as_a_source_root_is_one_document() {
        let stamp = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        let root =
            std::env::temp_dir().join(format!("rumoca-py-root-{}-{stamp}", std::process::id()));
        fs::create_dir(&root).unwrap();
        let library = root.join("Lib.mo");
        let text = "package Lib\n  function twice\n    input Real u;\n    output Real y;\n  \
                    algorithm\n    y := 2*u;\n  end twice;\n  model Part\n    Real x;\n  \
                    equation\n    x = Lib.twice(1);\n  end Part;\nend Lib;\n";
        fs::write(&library, text).unwrap();
        let user = "model Use\n  Lib.Part part;\nend Use;\n";
        // The same file, spelled so that it differs from its canonical path.
        let spelled = root.join(".").join("Lib.mo");
        for root_path in [&library, &spelled] {
            let roots = [root_path.to_str().unwrap().to_string()];
            let mut inputs = CompileSession::new(SessionConfig::default());
            compile_source_in_session(
                &mut inputs,
                text,
                Some("Lib.Part"),
                Source::File(library.to_str().unwrap()),
                &roots,
            )
            .unwrap();
            let (_, name) = compile_source_in_session(
                &mut inputs,
                user,
                Some("Use"),
                Source::Inline("input.mo"),
                &roots,
            )
            .unwrap_or_else(|error| panic!("root {}: {}", root_path.display(), error.0));
            assert_eq!(name, "Use");
        }
        fs::remove_dir_all(root).unwrap();
    }
}
