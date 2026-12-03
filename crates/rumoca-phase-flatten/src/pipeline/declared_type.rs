//! The declared type of a parameter or constant, the one fact that decides the
//! inventory its value is written to (MLS 3.7 §4.9).

use super::*;
use rumoca_eval_flat::constant::DeclaredScalar;

/// The type of a declaration, read from its resolved type and never from the
/// spelling or the value of its binding.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum DeclaredType {
    /// A predefined scalar type.
    Scalar(DeclaredScalar),
    /// An enumeration, a record, a clock or an external object.
    Other,
    /// The type is not known here.
    Unknown,
}

impl DeclaredType {
    /// The type of a flat variable.
    pub(crate) fn of_variable(flat: &Model, var: &flat::Variable) -> Self {
        let Some(effective) = flat.effective_types.get(&var.type_id) else {
            return Self::Unknown;
        };
        DeclaredScalar::of(effective, &flat.predefined_types).map_or(Self::Other, Self::Scalar)
    }

    /// The type a type name stands for: the predefined type at the end of its
    /// short type definitions (`type T = Integer`). A predefined type that is
    /// not a scalar (an enumeration such as `StateSelect`, `Clock`,
    /// `ExternalObject`) and every class extending one is `Other`.
    fn of_type(
        mut declared: rumoca_core::DefId,
        class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
        predefined: PredefinedScalars,
        predefined_others: &[rumoca_core::DefId],
    ) -> Self {
        let mut seen = Vec::new();
        loop {
            if let Some(scalar) = predefined.scalar(declared) {
                return Self::Scalar(scalar);
            }
            if predefined_others.contains(&declared) {
                return Self::Other;
            }
            let Some(class) = class_index.get(declared) else {
                return Self::Unknown;
            };
            let [extend] = class.extends.as_slice() else {
                return Self::Other;
            };
            if !class.enum_literals.is_empty() || seen.contains(&declared) {
                return Self::Other;
            }
            seen.push(declared);
            let Some(base) = extend.base_def_id else {
                return Self::Unknown;
            };
            declared = base;
        }
    }

    /// Whether a writer of the inventory of `wanted` may store a value of a
    /// declaration of this type.
    pub(crate) fn is(self, wanted: DeclaredScalar) -> bool {
        self == Self::Scalar(wanted) || self == Self::Unknown
    }
}

/// The declarations of the predefined scalar types (MLS 3.7 §4.9).
#[derive(Clone, Copy, Debug)]
pub(crate) struct PredefinedScalars {
    real: rumoca_core::DefId,
    integer: rumoca_core::DefId,
    boolean: rumoca_core::DefId,
    string: rumoca_core::DefId,
}

impl PredefinedScalars {
    pub(crate) fn from_tree(tree: &ClassTree) -> Option<Self> {
        let declaration = |name: &str| {
            tree.scope_tree
                .predefined_member(&rumoca_core::ComponentPath::from_flat_path(name))
        };
        Some(Self {
            real: declaration("Real")?,
            integer: declaration("Integer")?,
            boolean: declaration("Boolean")?,
            string: declaration("String")?,
        })
    }

    fn declarations(self) -> [(rumoca_core::DefId, DeclaredScalar); 4] {
        [
            (self.real, DeclaredScalar::Real),
            (self.integer, DeclaredScalar::Integer),
            (self.boolean, DeclaredScalar::Boolean),
            (self.string, DeclaredScalar::String),
        ]
    }

    fn scalar(self, declaration: rumoca_core::DefId) -> Option<DeclaredScalar> {
        self.declarations()
            .into_iter()
            .find_map(|(id, scalar)| (id == declaration).then_some(scalar))
    }
}

/// The class a type name reaches through a replaceable package
/// (`Medium.AbsolutePressure`), which Resolve leaves to instantiation and
/// keeps only the first part of. The member is looked up in the package the
/// replaceable declaration currently binds (its default). Every redeclaration
/// is a subtype of the constraining type, and so is that default (MLS 3.7
/// §7.3.2), so the member's predefined type is the same in each of them.
fn type_through_replaceable(
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    type_name: &rumoca_ir_ast::Name,
) -> Option<rumoca_core::DefId> {
    let (_, members) = type_name.name.split_first()?;
    let mut current = type_name.def_id?;
    for member in members {
        let scope = class_index.get(current)?.scope_id?;
        let member = rumoca_core::ComponentPath::from_flat_path(member.text.as_ref());
        current = tree.scope_tree.lookup_member(scope, &member)?;
    }
    Some(current)
}

impl Context {
    /// Record the declared type of every component of every class, and the type
    /// every class stands for.
    pub(crate) fn seed_declared_types(
        &mut self,
        tree: &ClassTree,
        class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    ) {
        let Some(predefined) = PredefinedScalars::from_tree(tree) else {
            return;
        };
        for (declaration, scalar) in predefined.declarations() {
            self.declared_types
                .insert(declaration, DeclaredType::Scalar(scalar));
        }
        // The other predefined types (MLS 3.7 §4.9): ExternalObject, Clock and
        // the predefined enumerations, which have no class in the tree.
        let predefined_others: Vec<rumoca_core::DefId> = rumoca_core::BUILTIN_TYPES
            .iter()
            .filter_map(|name| {
                tree.scope_tree
                    .predefined_member(&rumoca_core::ComponentPath::from_flat_path(name))
            })
            .filter(|declaration| predefined.scalar(*declaration).is_none())
            .collect();
        for &declaration in &predefined_others {
            self.declared_types.insert(declaration, DeclaredType::Other);
        }
        for def_id in class_index.def_ids() {
            let Some(class) = class_index.get(def_id) else {
                continue;
            };
            let of_type = |declared| {
                DeclaredType::of_type(declared, class_index, predefined, &predefined_others)
            };
            self.declared_types.insert(def_id, of_type(def_id));
            let components = class.components.values().filter_map(|component| {
                let declared = component
                    .type_def_id
                    .or_else(|| type_through_replaceable(tree, class_index, &component.type_name))
                    .map_or(DeclaredType::Unknown, of_type);
                Some((component.def_id?, declared))
            });
            self.declared_types.extend(components);
        }
    }

    /// The declared type of `declaration`.
    pub(crate) fn declared_type(&self, declaration: Option<rumoca_core::DefId>) -> DeclaredType {
        declaration
            .and_then(|declaration| self.declared_types.get(&declaration).copied())
            .unwrap_or(DeclaredType::Unknown)
    }
}

#[cfg(test)]
impl Context {
    /// Record `declared` for a test declaration built by hand, which Resolve
    /// never gave an identity, and return the identity it now has.
    pub(crate) fn declared_for_test(
        &mut self,
        id: u64,
        declared: DeclaredType,
    ) -> Option<rumoca_core::DefId> {
        let declaration = rumoca_core::DefId::new(id);
        self.declared_types.insert(declaration, declared);
        Some(declaration)
    }
}
