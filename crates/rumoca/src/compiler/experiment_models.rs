//! The models a library means to be run as they stand.

use std::fs;

use rumoca_compile::compile::Session;

use crate::error::CompilerError;

use super::Compiler;
use super::libraries::SourceRootLoadMode;

impl Compiler {
    /// The qualified names of the classes that declare an `experiment`
    /// annotation, from `path` and the source roots it loads: the models a
    /// library means to be run as they stand. With a model set, only that
    /// class and the classes nested in it are listed. Nothing is compiled.
    pub fn experiment_models_file(&self, path: &str) -> Result<Vec<String>, CompilerError> {
        let source =
            fs::read_to_string(path).map_err(|e| CompilerError::io_error(path, e.to_string()))?;
        let mut session = Session::new(self.session_config());
        let load_mode = SourceRootLoadMode::ParsedDocuments;
        self.load_required_source_roots(&mut session, &source, load_mode)?;
        self.load_local_compile_unit(&mut session, &source, path)?;
        self.load_required_libraries(&mut session, &source, load_mode)?;
        let names = session
            .experiment_class_names()
            .map_err(|e| CompilerError::ResolveError(format!("{e:#}")))?;
        Ok(match &self.model_name {
            Some(scope) => names
                .into_iter()
                .filter(|name| {
                    name == scope
                        || name
                            .strip_prefix(scope.as_str())
                            .is_some_and(|rest| rest.starts_with('.'))
                })
                .collect(),
            None => names,
        })
    }
}
