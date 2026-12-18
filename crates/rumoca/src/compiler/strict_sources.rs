//! Native compilation reuses the resolution's source selection between processes.

use std::fs;
use std::path::{Path, PathBuf};

use rumoca_compile::compile::Session;
use rumoca_compile::source_roots::{StrictSourceCache, StrictSourceSelection};

use super::{Compiler, local_compile_unit_siblings, report_compile_warnings};

pub(super) struct StrictSourceInputs {
    pub(super) cache: StrictSourceCache,
    local: Vec<(String, String)>,
}

impl Compiler {
    pub(super) fn strict_source_inputs(
        &self,
        source: &str,
        file_name: &str,
        model_name: &str,
    ) -> Option<StrictSourceInputs> {
        let entry = Path::new(file_name);
        if self.source_root_paths.is_empty() || self.numerics || !entry.is_file() {
            return None;
        }
        let roots = self
            .source_root_paths
            .iter()
            .map(fs::canonicalize)
            .collect::<std::io::Result<Vec<PathBuf>>>()
            .ok()?;
        let siblings = local_compile_unit_siblings(entry).ok()?;
        if std::iter::once(entry)
            .chain(siblings.iter().map(PathBuf::as_path))
            .any(|file| file_belongs_to_root(file, &roots))
        {
            // Files served by library roots have different local compile-unit
            // rules. Use the usual root-first load in that case.
            return None;
        }
        let mut local = Vec::with_capacity(siblings.len() + 1);
        for sibling in siblings {
            let text = fs::read_to_string(&sibling).ok()?;
            local.push((sibling.to_string_lossy().into_owned(), text));
        }
        local.push((file_name.to_owned(), source.to_owned()));
        let cache = StrictSourceCache::open(
            &self.source_root_paths,
            &local,
            model_name,
            self.retain_parameter_guards,
        )
        .ok()?;
        Some(StrictSourceInputs { cache, local })
    }

    pub(super) fn replay_strict_sources<T>(
        &self,
        inputs: &StrictSourceInputs,
        model_name: &str,
        compile: impl FnOnce(&mut Session, &str, StrictSourceSelection) -> Option<T>,
    ) -> Option<T> {
        let mut session = Session::new(self.session_config());
        let selection = inputs.cache.restore(&mut session, &inputs.local).ok()?;
        let file_count = selection.file_count();
        let result = compile(&mut session, model_name, selection)?;
        self.log_verbose(format!(
            "[rumoca] Reused strict source closure: {file_count} files"
        ));
        report_compile_warnings(&mut session, model_name);
        Some(result)
    }

    pub(super) fn publish_strict_sources(
        &self,
        inputs: Option<&StrictSourceInputs>,
        session: &mut Session,
        source: &str,
        file_name: &str,
        model_name: &str,
    ) {
        if let Some(inputs) = inputs
            && let Some(selection) = session.strict_compile_source_selection(model_name)
            && let Some(checked) = self.strict_source_inputs(source, file_name, model_name)
        {
            let _ = inputs.cache.publish(&checked.cache, &selection);
        }
    }
}

fn file_belongs_to_root(file: &Path, roots: &[PathBuf]) -> bool {
    file.canonicalize()
        .map_or(true, |file| roots.iter().any(|root| file.starts_with(root)))
}
