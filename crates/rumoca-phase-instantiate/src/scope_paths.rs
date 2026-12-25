//! Which path each scope Instantiate writes has (MLS §7.2.4).
//!
//! A modification is read in the body it was written in. Instantiate writes
//! that body's id, and registers the body's path when it allocates the id, so
//! a body still being built answers as well as a finished one. A lexical
//! class answers from the class nesting. A scope nobody knows is a fault in
//! the writer: evaluation stops, the fault is kept, and the class being
//! instantiated is refused by name.

use std::cell::Cell;

use rumoca_core::DefId;
use rumoca_ir_ast as ast;
use rustc_hash::FxHashMap;

use super::{InstantiateContext, SourceScopeIndex};

/// The bodies Instantiate has allocated, the ones it is building, and the
/// first scope evaluation asked for that none of them is.
#[derive(Debug, Default)]
pub(crate) struct BodyRegistry {
    paths: FxHashMap<ast::BodyId, ast::QualifiedName>,
    active: Vec<ast::BodyId>,
    fault: Cell<Option<ast::UnknownScope>>,
}

impl BodyRegistry {
    /// Record a body's path when its id is allocated.
    pub(crate) fn register(&mut self, body: ast::BodyId, path: ast::QualifiedName) {
        self.paths.insert(body, path);
    }

    pub(crate) fn enter(&mut self, body: ast::BodyId) {
        self.active.push(body);
    }

    pub(crate) fn leave(&mut self) {
        let _ = self.active.pop();
    }

    /// The body being built whose path is `path`, innermost first. A
    /// modification written at `path` was written in that body.
    pub(crate) fn active_at(&self, path: &ast::QualifiedName) -> Option<ast::BodyId> {
        self.active
            .iter()
            .rev()
            .copied()
            .find(|body| self.paths.get(body) == Some(path))
    }

    /// The first unknown scope since the last call, if any.
    pub(crate) fn take_fault(&self) -> Option<ast::UnknownScope> {
        self.fault.take()
    }

    fn note(&self, scope: ast::SourceScope) {
        if self.fault.get().is_none() {
            self.fault.set(Some(ast::UnknownScope(scope)));
        }
    }
}

/// Scope paths during instantiation.
pub(crate) struct InstantiateScopePaths<'a> {
    bodies: &'a BodyRegistry,
    classes: &'a SourceScopeIndex,
}

impl ast::ScopePaths for InstantiateScopePaths<'_> {
    fn body_path(&self, body: ast::BodyId) -> Option<ast::QualifiedName> {
        let path = self.bodies.paths.get(&body).cloned();
        if path.is_none() {
            self.bodies.note(ast::SourceScope::Occurrence(body));
        }
        path
    }

    fn class_path(&self, class: DefId) -> Option<ast::QualifiedName> {
        let path = self.classes.class_path(class).cloned();
        if path.is_none() {
            self.bodies.note(ast::SourceScope::Lexical(class));
        }
        path
    }
}

impl InstantiateContext {
    /// The paths of the scopes this instantiation has written.
    pub(crate) fn scope_paths(&self) -> InstantiateScopePaths<'_> {
        InstantiateScopePaths {
            bodies: &self.bodies,
            classes: &self.source_scope_index,
        }
    }

    /// Start building `body` at `path`.
    pub(crate) fn open_body(&mut self, body: ast::BodyId, path: ast::QualifiedName) {
        self.bodies.register(body, path);
        self.bodies.enter(body);
    }

    /// Stop building the current body of `class`. Evaluation stops at a scope
    /// nobody knows and keeps the fault; the class it happened in is refused
    /// instead of instantiated with a value read somewhere else.
    pub(crate) fn finish_class_body(
        &mut self,
        class: &ast::ClassDef,
        result: super::InstantiateResult<()>,
    ) -> super::InstantiateResult<()> {
        self.bodies.leave();
        self.pop_inner_scope();
        self.exit_instantiation_class(class);
        // A kept fault outranks the error it caused: it names the class.
        match self.bodies.take_fault() {
            Some(fault) => Err(Box::new(super::InstantiateError::missing_source_context(
                format!(
                    "class `{}` at `{}` reads a modification in a scope Instantiate did not write: {fault}",
                    class.name.text,
                    self.current_path(),
                ),
            ))),
            None => result,
        }
    }

    /// The scope a modification written at `path` is read in: the body being
    /// built there.
    pub(crate) fn written_scope_at(&self, path: &ast::QualifiedName) -> Option<ast::SourceScope> {
        self.bodies
            .active_at(path)
            .map(ast::SourceScope::Occurrence)
    }
}

/// The error for a scope Instantiate wrote but cannot place: a bug in the
/// writer, so the class is refused rather than read somewhere else. The class
/// body it was read in replaces it with an error that names the class.
impl From<ast::UnknownScope> for Box<super::InstantiateError> {
    fn from(fault: ast::UnknownScope) -> Self {
        Box::new(super::InstantiateError::missing_source_context(format!(
            "a modification names a scope Instantiate did not write: {fault}"
        )))
    }
}

/// The path a modification's value is read in, if it names a scope.
pub(crate) fn written_path(
    paths: &(impl ast::ScopePaths + ?Sized),
    scope: Option<ast::SourceScope>,
) -> super::InstantiateResult<Option<ast::QualifiedName>> {
    scope
        .map(|scope| ast::scope_path(paths, scope).map_err(Into::into))
        .transpose()
}

/// The scope a record binding is read in: where its modifier was written, or
/// for a declaration binding the body enclosing the component.
pub(crate) fn binding_scope_for_record_expansion(
    ctx: &InstantiateContext,
    qualified_name: &ast::QualifiedName,
    binding_from_modification: bool,
    binding_source_scope: Option<ast::SourceScope>,
) -> crate::InstantiateResult<Option<ast::SourceScope>> {
    if binding_from_modification {
        return Ok(binding_source_scope);
    }
    crate::mod_env::body_scope_at(ctx, &parent_instance_scope(qualified_name)).map(Some)
}

fn parent_instance_scope(qualified_name: &ast::QualifiedName) -> ast::QualifiedName {
    if qualified_name.parts.len() <= 1 {
        ast::QualifiedName::new()
    } else {
        ast::QualifiedName {
            parts: qualified_name.parts[..qualified_name.parts.len() - 1].to_vec(),
        }
    }
}

#[cfg(test)]
impl InstantiateContext {
    /// A body at `dotted` for unit tests that write scopes by hand; the
    /// empty path is the root.
    pub(crate) fn test_body(&mut self, dotted: &str) -> ast::SourceScope {
        if dotted.is_empty() {
            return ast::SourceScope::Root;
        }
        let path = ast::QualifiedName::from_dotted(dotted);
        if let Some((body, _)) = self.bodies.paths.iter().find(|(_, known)| **known == path) {
            return ast::SourceScope::Occurrence(*body);
        }
        let index = u32::try_from(self.bodies.paths.len()).expect("few test bodies");
        let body = ast::BodyId(rumoca_core::InstanceId(1_000_000 + index));
        self.bodies.register(body, path);
        ast::SourceScope::Occurrence(body)
    }
}

#[cfg(test)]
pub(crate) mod test_support {
    use std::cell::RefCell;

    use rumoca_core::{DefId, InstanceId};
    use rumoca_ir_ast as ast;

    /// Bodies for unit tests that write scopes by hand: each path asked for
    /// gets a body of its own, and the empty path is the root.
    #[derive(Default)]
    pub(crate) struct TestBodies {
        paths: RefCell<Vec<ast::QualifiedName>>,
    }

    impl TestBodies {
        /// The scope of the body at `dotted`.
        pub(crate) fn scope(&self, dotted: &str) -> ast::SourceScope {
            if dotted.is_empty() {
                return ast::SourceScope::Root;
            }
            let path = ast::QualifiedName::from_dotted(dotted);
            let mut paths = self.paths.borrow_mut();
            let index = paths
                .iter()
                .position(|known| *known == path)
                .unwrap_or_else(|| {
                    paths.push(path);
                    paths.len() - 1
                });
            ast::SourceScope::Occurrence(ast::BodyId(InstanceId(
                u32::try_from(index).expect("few test bodies") + 1,
            )))
        }

        /// The path `scope` renders to, for assertions.
        pub(crate) fn render(&self, scope: ast::SourceScope) -> String {
            ast::scope_path(self, scope)
                .expect("a test scope is known")
                .to_flat_string()
        }
    }

    impl ast::ScopePaths for TestBodies {
        fn body_path(&self, body: ast::BodyId) -> Option<ast::QualifiedName> {
            let index = usize::try_from(body.0.0).ok()?.checked_sub(1)?;
            self.paths.borrow().get(index).cloned()
        }

        fn class_path(&self, _class: DefId) -> Option<ast::QualifiedName> {
            None
        }
    }
}

#[cfg(test)]
mod tests {
    use rumoca_ir_ast as ast;

    use super::test_support::TestBodies;
    use super::written_path;

    /// A modification that names a class Instantiate never placed is refused
    /// with EI098, naming the class, instead of being read somewhere else.
    #[test]
    fn a_written_scope_with_no_path_is_refused_with_its_class() {
        let bodies = TestBodies::default();
        let known = bodies.scope("a.b");
        assert_eq!(
            written_path(&bodies, Some(known)).expect("a written body has its path"),
            Some(ast::QualifiedName::from_dotted("a.b"))
        );

        let unknown = ast::SourceScope::Lexical(rumoca_core::DefId::new(42));
        let error = written_path(&bodies, Some(unknown))
            .expect_err("a class with no path is a fault in the writer");

        assert!(matches!(
            *error,
            crate::InstantiateError::MissingSourceContext { .. }
        ));
        assert_eq!(
            error.to_string(),
            "missing source context: a modification names a scope Instantiate did not write: \
             no class has definition id 42"
        );
    }
}
