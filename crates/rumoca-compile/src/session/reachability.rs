use indexmap::{IndexMap, IndexSet};
use rumoca_core::ClassType;
use rumoca_ir_ast as ast;

/// What a class can be for compilation, by its specialized-class kind
/// (MLS 3.7 §4.7). The one owner of the rule: the model listing and the
/// requested-root check both ask it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum RootKind {
    /// Listed as a model and compiled when requested: model, block, class.
    Listed,
    /// Compiled when requested, but not listed as a model: a record, which
    /// MLS 3.7 lets be instantiated, as `sim` and flat output already did.
    RequestableOnly,
    /// Never the compiled model: a connector (its flow variables have no
    /// connection equations alone), a type, a package, a function or an
    /// operator.
    Refused,
}

/// The kind of `class_type` for compilation. Exhaustive, so a new class kind
/// must be classified here.
pub(crate) fn root_kind(class_type: &ClassType) -> RootKind {
    match class_type {
        ClassType::Model | ClassType::Block | ClassType::Class => RootKind::Listed,
        ClassType::Record => RootKind::RequestableOnly,
        ClassType::Connector
        | ClassType::Type
        | ClassType::Package
        | ClassType::Function
        | ClassType::Operator => RootKind::Refused,
    }
}

/// Why a requested class cannot be the compiled model.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum RootRefusal {
    /// The class exists, but its kind is refused (see [`RootKind::Refused`]).
    Kind(ClassType),
    /// Span-free: no class of that name exists, so there is no declaration to
    /// point at.
    NotFound,
}

/// The requested class as the compiled model, or why it cannot be one.
pub(crate) fn requested_root(
    tree: &ast::ClassTree,
    requested_model: &str,
) -> Result<String, RootRefusal> {
    let class = tree
        .get_class_by_qualified_name(requested_model)
        .ok_or(RootRefusal::NotFound)?;
    match root_kind(&class.class_type) {
        RootKind::Listed | RootKind::RequestableOnly => Ok(requested_model.to_string()),
        RootKind::Refused => Err(RootRefusal::Kind(class.class_type.clone())),
    }
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) struct ReachableModelClosure {
    pub(crate) reachable_classes: Vec<String>,
    /// The requested class, or why it cannot be compiled. Strict compilation
    /// compiles only this root.
    pub(crate) compile_target: Result<String, RootRefusal>,
}

impl ReachableModelClosure {
    /// The compile targets: the requested root, or none when it is refused.
    pub(crate) fn compile_targets(&self) -> &[String] {
        self.compile_target
            .as_ref()
            .map_or(&[], std::slice::from_ref)
    }
}

/// Reachability planner for strict target compilation.
///
/// The planner traverses class dependency edges starting from the requested
/// target. Strict compilation only compiles the requested model as a root;
/// reachable classes are used to scope diagnostics and closure validity.
pub(crate) struct ReachabilityPlanner<'a> {
    graph: &'a IndexMap<String, IndexSet<String>>,
}

impl<'a> ReachabilityPlanner<'a> {
    pub(crate) fn new(graph: &'a IndexMap<String, IndexSet<String>>) -> Self {
        Self { graph }
    }

    pub(crate) fn reachable_classes(&self, requested_model: &str) -> Vec<String> {
        let mut visited = IndexSet::new();
        let mut stack = vec![requested_model.to_string()];

        while let Some(current) = stack.pop() {
            if !visited.insert(current.clone()) {
                continue;
            }

            let mut deps: Vec<_> = self
                .graph
                .get(&current)
                .map(|set| set.iter().cloned().collect())
                .unwrap_or_default();
            // Stable traversal order for deterministic planning and tests.
            deps.sort_unstable_by(|a, b| b.cmp(a));
            stack.extend(deps.into_iter().filter(|dep| !visited.contains(dep)));
        }

        visited.into_iter().collect()
    }

    pub(crate) fn model_closure(
        &self,
        tree: &ast::ClassTree,
        requested_model: &str,
    ) -> ReachableModelClosure {
        ReachableModelClosure {
            reachable_classes: self.reachable_classes(requested_model),
            compile_target: requested_root(tree, requested_model),
        }
    }
}
