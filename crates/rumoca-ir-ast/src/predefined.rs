//! The declarations Resolve registered for Modelica's predefined names, looked
//! up once per class tree.
//!
//! Every table here depends on the tree alone. [`crate::ClassDefIndex`] owns
//! the one copy; nothing outside this crate can build another.

use rumoca_core::{ComponentPath, DefId};
use rustc_hash::FxHashSet;

use crate::ClassTree;

/// The predefined declarations of one class tree.
pub struct PredefinedIds {
    intrinsics: PredefinedIntrinsicIds,
    callables: FxHashSet<DefId>,
    string: Option<DefId>,
}

impl PredefinedIds {
    pub(crate) fn from_tree(tree: &ClassTree) -> Self {
        let member = |name: &str| {
            tree.scope_tree
                .predefined_member(&ComponentPath::from_flat_path(name))
        };
        Self {
            intrinsics: PredefinedIntrinsicIds::from_tree(tree),
            callables: rumoca_core::BUILTIN_FUNCTIONS
                .iter()
                .chain(rumoca_core::BUILTIN_TYPES.iter())
                .chain(rumoca_core::BUILTIN_VARIABLES.iter())
                .filter_map(|name| member(name))
                .collect(),
            string: member("String"),
        }
    }

    /// The identities of the intrinsic functions.
    pub fn intrinsics(&self) -> PredefinedIntrinsicIds {
        self.intrinsics
    }

    /// Whether `def_id` is one of the predefined operators, types or variables
    /// Resolve registered as a scope member (MLS §3.7).
    ///
    /// Operators such as `inStream`, `actualStream`, `der` or `sample` are not
    /// classes, so the class index never holds them; they are legal callables
    /// with their own typed lowering and take no part in replaceable-function
    /// selection. A user declaration that reuses one of the spellings owns a
    /// different `DefId` and never matches.
    pub fn is_callable(&self, def_id: DefId) -> bool {
        self.callables.contains(&def_id)
    }

    /// The predefined `String` declaration.
    pub fn string(&self) -> Option<DefId> {
        self.string
    }
}

#[derive(Clone, Copy)]
pub struct PredefinedIntrinsicIds {
    /// The predefined declaration of every intrinsic's own spelling (`exp`),
    /// so a call whose name resolves to another declaration (an imported
    /// `Modelica.ComplexMath.exp`) calls that declaration.
    spellings: [Option<DefId>; rumoca_core::BuiltinFunction::ALL.len()],
    array_constructors: [Option<DefId>; Self::ARRAY_CONSTRUCTORS.len()],
    assertion: Option<DefId>,
    termination: Option<DefId>,
    array_function: Option<DefId>,
    graph_operators: [Option<DefId>; 5],
    cardinality: Option<DefId>,
    instance_name: Option<DefId>,
    integer_type: Option<DefId>,
}

impl Default for PredefinedIntrinsicIds {
    fn default() -> Self {
        Self {
            spellings: [None; rumoca_core::BuiltinFunction::ALL.len()],
            array_constructors: Default::default(),
            assertion: None,
            termination: None,
            array_function: None,
            graph_operators: [None; 5],
            cardinality: None,
            instance_name: None,
            integer_type: None,
        }
    }
}

impl PredefinedIntrinsicIds {
    const GRAPH_OPERATORS: [&'static str; 5] =
        ["root", "branch", "potentialRoot", "isRoot", "rooted"];

    const ARRAY_CONSTRUCTORS: [rumoca_core::BuiltinFunction; 6] = [
        rumoca_core::BuiltinFunction::Zeros,
        rumoca_core::BuiltinFunction::Ones,
        rumoca_core::BuiltinFunction::Fill,
        rumoca_core::BuiltinFunction::Identity,
        rumoca_core::BuiltinFunction::Linspace,
        rumoca_core::BuiltinFunction::Cat,
    ];

    fn from_tree(tree: &ClassTree) -> Self {
        Self {
            spellings: std::array::from_fn(|index| {
                tree.scope_tree
                    .predefined_member(&ComponentPath::from_flat_path(
                        rumoca_core::BuiltinFunction::ALL[index].name(),
                    ))
            }),
            array_constructors: std::array::from_fn(|index| {
                tree.scope_tree
                    .predefined_member(&ComponentPath::from_flat_path(
                        Self::ARRAY_CONSTRUCTORS[index].name(),
                    ))
            }),
            assertion: tree
                .scope_tree
                .predefined_member(&ComponentPath::from_flat_path("assert")),
            termination: tree
                .scope_tree
                .predefined_member(&ComponentPath::from_flat_path("terminate")),
            graph_operators: Self::GRAPH_OPERATORS.map(|operator| {
                tree.scope_tree
                    .predefined_member(&ComponentPath::from_parts(["Connections", operator]))
            }),
            cardinality: tree
                .scope_tree
                .predefined_member(&ComponentPath::from_flat_path("cardinality")),
            integer_type: tree
                .scope_tree
                .predefined_member(&ComponentPath::from_flat_path("Integer")),
            instance_name: tree
                .scope_tree
                .predefined_member(&ComponentPath::from_flat_path("getInstanceName")),
            array_function: tree
                .scope_tree
                .predefined_member(&ComponentPath::from_flat_path("array")),
        }
    }

    /// The graph operator identified by Resolve, never by the call's spelling.
    pub fn graph_operator(self, target: Option<DefId>) -> Option<&'static str> {
        let target = target?;
        self.graph_operators
            .into_iter()
            .zip(Self::GRAPH_OPERATORS)
            .find_map(|(identity, operator)| (identity == Some(target)).then_some(operator))
    }

    /// Match a predefined function's declaration even when its name is
    /// shadowed in the lexical source scope.
    pub fn is_predefined(
        self,
        builtin: rumoca_core::BuiltinFunction,
        target: Option<DefId>,
    ) -> bool {
        let Some(target) = target else {
            return false;
        };
        rumoca_core::BuiltinFunction::ALL
            .iter()
            .position(|candidate| *candidate == builtin)
            .is_some_and(|index| self.spellings[index] == Some(target))
    }

    /// The predefined instance-name operator, independent of lexical spelling.
    pub fn is_instance_name(self, target: Option<DefId>) -> bool {
        self.instance_name.is_some() && self.instance_name == target
    }

    pub fn is_cardinality(self, target: Option<DefId>) -> bool {
        self.cardinality.is_some() && self.cardinality == target
    }

    pub fn array_constructor(self, target: Option<DefId>) -> Option<rumoca_core::BuiltinFunction> {
        let target = target?;
        self.array_constructors
            .into_iter()
            .zip(Self::ARRAY_CONSTRUCTORS)
            .find_map(|(identity, intrinsic)| (identity == Some(target)).then_some(intrinsic))
    }

    pub fn resolve(self, target: Option<DefId>) -> Option<rumoca_core::BuiltinFunction> {
        let target = target?;
        if self.integer_type == Some(target) {
            return Some(rumoca_core::BuiltinFunction::Integer);
        }
        self.spellings
            .into_iter()
            .zip(rumoca_core::BuiltinFunction::ALL)
            .find_map(|(identity, intrinsic)| (identity == Some(target)).then_some(*intrinsic))
    }

    /// Whether a call spelled `spelling`, the spelling of intrinsic
    /// `builtin`, resolves to a declaration other than that intrinsic's
    /// predefined one: an imported or enclosing function of the same name
    /// shadows the predefined function (MLS §5.3).
    pub fn shadowed(
        self,
        builtin: rumoca_core::BuiltinFunction,
        spelling: &str,
        target: Option<DefId>,
    ) -> bool {
        let predefined =
            if builtin == rumoca_core::BuiltinFunction::Integer && spelling == "Integer" {
                self.integer_type
            } else if spelling == builtin.name() {
                rumoca_core::BuiltinFunction::ALL
                    .iter()
                    .position(|candidate| *candidate == builtin)
                    .and_then(|index| self.spellings[index])
            } else {
                None
            };
        matches!((predefined, target), (Some(predefined), Some(target)) if target != predefined)
    }

    pub fn is_assertion(self, target: Option<DefId>) -> bool {
        self.assertion.is_some() && self.assertion == target
    }

    /// The predefined termination operator (MLS §8.3.8).
    pub fn termination(self) -> Option<DefId> {
        self.termination
    }

    pub fn is_termination(self, target: Option<DefId>) -> bool {
        self.termination.is_some() && self.termination == target
    }

    /// The predefined array constructor function `array` (MLS §10.4).
    pub fn is_array_function(self, target: Option<DefId>) -> bool {
        self.array_function.is_some() && self.array_function == target
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{ClassDefIndex, ScopeId};

    #[test]
    fn a_user_declaration_never_takes_a_predefined_identity() {
        let mut tree = ClassTree::new();
        let (exp, sample, string) = (DefId::new(1), DefId::new(2), DefId::new(3));
        let (time, connections) = (DefId::new(4), DefId::new(5));
        let user_exp = DefId::new(9);
        for (name, def_id) in [
            ("exp", exp),
            ("sample", sample),
            ("String", string),
            ("Integer", DefId::new(10)),
            ("integer", DefId::new(11)),
            ("time", time),
            ("Connections", connections),
        ] {
            tree.scope_tree
                .add_predefined_member(ComponentPath::from_flat_path(name), def_id);
        }
        tree.scope_tree.add_member(
            ScopeId::GLOBAL,
            ComponentPath::from_flat_path("exp"),
            user_exp,
        );

        let index = ClassDefIndex::from_tree(&tree);
        let predefined = index.predefined();
        for def_id in [exp, sample, string, time, connections] {
            assert!(predefined.is_callable(def_id));
        }
        assert!(!predefined.is_callable(user_exp));
        assert_eq!(predefined.string(), Some(string));
        let intrinsics = predefined.intrinsics();
        let builtin = rumoca_core::BuiltinFunction::Exp;
        assert_eq!(intrinsics.resolve(Some(exp)), Some(builtin));
        assert_eq!(intrinsics.resolve(Some(user_exp)), None);
        assert!(intrinsics.shadowed(builtin, "exp", Some(user_exp)));
        assert!(!intrinsics.shadowed(builtin, "exp", Some(exp)));
        let integer = rumoca_core::BuiltinFunction::Integer;
        assert_eq!(intrinsics.resolve(Some(DefId::new(10))), Some(integer));
        assert_eq!(intrinsics.resolve(Some(DefId::new(11))), Some(integer));
        assert!(intrinsics.shadowed(integer, "Integer", Some(user_exp)));
        assert!(!intrinsics.shadowed(integer, "Integer", Some(DefId::new(10))));
    }
}
