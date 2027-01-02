//! Exact declaration comparison for merging parsed source units.
//!
//! Token spelling, authored spans and ordered source values participate.
//! Lookup caches and token positions do not participate.

use super::*;
use rumoca_core::{ArrayConstructor, IndexBinderProvenance};

impl ClassDef {
    /// Whether this class is the same declaration for source merging.
    pub fn same_source_declaration(&self, other: &Self) -> bool {
        self.same(other)
    }
}

impl Component {
    /// Whether this component is the same declaration for source merging.
    pub fn same_source_declaration(&self, other: &Self) -> bool {
        self.same(other)
    }
}

trait SourceEq {
    fn same(&self, other: &Self) -> bool;
}

macro_rules! scalar {
    ($($ty:ty),+ $(,)?) => { $(
        impl SourceEq for $ty {
            fn same(&self, other: &Self) -> bool {
                self == other
            }
        }
    )+ };
}

scalar!(
    bool,
    usize,
    String,
    Span,
    DefId,
    TypeId,
    ClassType,
    TerminalType,
    OpUnary,
    OpBinary,
    IndexBinderProvenance,
    ArrayConstructor,
);

impl SourceEq for Token {
    fn same(&self, other: &Self) -> bool {
        let Self {
            text,
            location: _,
            token_number: _,
            token_type: _,
        } = self;
        *text == other.text
    }
}

macro_rules! deref_source {
    ($ty:ty) => {
        impl<T: SourceEq> SourceEq for $ty {
            fn same(&self, other: &Self) -> bool {
                T::same(self, other)
            }
        }
    };
}

deref_source!(&T);
deref_source!(Box<T>);
deref_source!(Arc<T>);

impl<T: SourceEq> SourceEq for Option<T> {
    fn same(&self, other: &Self) -> bool {
        match (self, other) {
            (Some(left), Some(right)) => left.same(right),
            (None, None) => true,
            _ => false,
        }
    }
}

impl<T: SourceEq> SourceEq for Vec<T> {
    fn same(&self, other: &Self) -> bool {
        self.len() == other.len() && self.iter().zip(other).all(|(left, right)| left.same(right))
    }
}

impl<T: SourceEq> SourceEq for AstIndexMap<String, T> {
    fn same(&self, other: &Self) -> bool {
        self.len() == other.len()
            && self
                .iter()
                .all(|(name, value)| other.get(name).is_some_and(|right| value.same(right)))
    }
}

impl SourceEq for IndexSet<String> {
    fn same(&self, other: &Self) -> bool {
        self.iter().eq(other)
    }
}

macro_rules! tuple_source {
    ($($member:ident: $index:tt),+ $(,)?) => {
        impl<$($member: SourceEq),+> SourceEq for ($($member,)+) {
            fn same(&self, other: &Self) -> bool {
                true $(&& self.$index.same(&other.$index))+
            }
        }
    };
}

tuple_source!(A: 0);
tuple_source!(A: 0, B: 1);
tuple_source!(A: 0, B: 1, C: 2);
tuple_source!(A: 0, B: 1, C: 2, D: 3);
tuple_source!(A: 0, B: 1, C: 2, D: 3, E: 4);
tuple_source!(A: 0, B: 1, C: 2, D: 3, E: 4, F: 5);
tuple_source!(A: 0, B: 1, C: 2, D: 3, E: 4, F: 5, G: 6);

// The destructuring is exhaustive so a new AST field must be classified here.
macro_rules! struct_source {
    ($ty:ty { $($field:ident),+ $(; omit $($ignored:ident),+)? }) => {
        impl SourceEq for $ty {
            fn same(&self, other: &Self) -> bool {
                let Self { $($field,)+ $($($ignored: _,)+)? } = self;
                true $(&& $field.same(&other.$field))+
            }
        }
    };
}

macro_rules! enum_source {
    ($ty:ty, unit [$($unit:ident),*], tuple [$($tuple:ident),*],
        fields [$($variant:ident { $($field:ident),+ $(; omit $($ignored:ident),+)? }),* $(,)?]
    ) => {
        impl SourceEq for $ty {
            fn same(&self, other: &Self) -> bool {
                match self {
                    $(Self::$unit => matches!(other, Self::$unit),)*
                    $(Self::$tuple(value) => matches!(other, Self::$tuple(right) if value.same(right)),)*
                    $(Self::$variant { $($field,)+ $($($ignored: _,)+)? } => {
                        let left = ($($field,)+);
                        if let Self::$variant { $($field,)+ $($($ignored: _,)+)? } = other {
                            left.same(&($($field,)+))
                        } else {
                            false
                        }
                    },)*
                }
            }
        }
    };
}

struct_source!(Name { name, absolute; omit def_id, resolved_path });
struct_source!(EnumLiteral { ident, description });
enum_source!(EnumDefinition, unit [Wildcard], tuple [Explicit], fields []);
struct_source!(ExternalFunction {
    language,
    function_name,
    output,
    args,
    annotation
});
struct_source!(PartialDerivative { function, inputs });
struct_source!(Extend { base_name, modifications, break_names, is_protected, annotation; omit base_def_id, location });
struct_source!(AppliedConstraint { arguments, sources });
struct_source!(ConstraintArgument {
    target,
    value,
    each,
    final_
});
struct_source!(ExtendModification {
    expr,
    each,
    final_,
    redeclare
});
struct_source!(ComponentRefPart { ident, subs; omit def_id });
struct_source!(ComponentReference { local, parts, span; omit qualified_display_name });
struct_source!(EquationBlock { cond, eqs });
struct_source!(StatementBlock { cond, stmts });
struct_source!(ForIndex {
    binder,
    ident,
    range
});

struct_source!(Component {
    type_id, type_def_id, type_package_def_id, name, name_token, type_name, variability,
    causality, connection,
    description, start, start_is_modification, start_has_each, has_explicit_binding,
    binding, shape, shape_expr, shape_is_modification, annotation, source_modifications,
    source_modification_each_flags, source_modification_final_flags,
    source_modification_redeclare_flags, modifications, condition, inner, outer,
    final_attributes, each_modifications, is_protected, is_final, is_replaceable,
    is_redeclare, redeclared_by_modification, has_unapplied_redeclare, constrainedby,
    is_structural, constraining_modifications, applied_constraint; omit def_id, location
});

struct_source!(ClassDef {
    name, class_type, class_type_token, encapsulated, partial, expandable, operator_record,
    pure, purity_declared, causality, description, extends, imports, classes, components,
    equations, initial_equations, algorithms, initial_algorithms, equation_keyword,
    initial_equation_keyword, algorithm_keyword, initial_algorithm_keyword,
    end_name_token, enumeration, annotation, is_protected, is_final, is_inner,
    is_outer, is_replaceable, is_redeclare, is_class_extends, redeclare_target_def_id, constrainedby,
    constraining_modifications, array_subscripts, external, partial_derivative;
    omit def_id, scope_id, location
});

enum_source!(Connection, unit [Empty], tuple [Flow, Stream], fields []);
enum_source!(Variability, unit [Empty], tuple [Constant, Parameter, Discrete, Continuous], fields []);
enum_source!(Causality, unit [Empty], tuple [Input, Output], fields []);
enum_source!(
    Subscript,
    unit[Empty],
    tuple[Expression],
    fields[Range { token }]
);
enum_source!(Import, unit [], tuple [], fields [
    Qualified { path, global_scope; omit location },
    Renamed { alias, path, global_scope; omit location },
    Unqualified { path, global_scope; omit location },
    Selective { path, names, global_scope; omit location },
]);
enum_source!(Equation, unit [Empty], tuple [When], fields [
    Simple { lhs, rhs }, Connect { lhs, rhs }, For { indices, equations },
    If { cond_blocks, else_block }, FunctionCall { comp, args, span },
    Assert { condition, message, level },
]);
enum_source!(Statement, unit [Empty], tuple [While, When], fields [
    Assignment { comp, value }, Return { token }, Break { token }, For { indices, equations },
    If { cond_blocks, else_block }, FunctionCall { comp, args, outputs },
    Reinit { variable, value }, Assert { condition, message, level },
]);
enum_source!(Expression, unit [], tuple [ComponentReference], fields [
    Empty { span }, Range { start, step, end, span }, Unary { op, rhs, span },
    Binary { op, lhs, rhs, span }, Terminal { terminal_type, token, span },
    FunctionCall { comp, args, is_partial_application, span },
    ClassModification { target, modifications, each_flags, final_flags, redeclare_flags, binding, span },
    NamedArgument { name, value, span }, Modification { target, value, span },
    Array { elements, kind, span }, Tuple { elements, span }, If { branches, else_branch, span },
    Parenthesized { inner, span }, ArrayComprehension { expr, indices, filter, span },
    ArrayIndex { base, subscripts, span }, FieldAccess { base, field, span; omit field_def_id },
]);

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_member_named_location_remains_part_of_the_declaration() {
        let mut original = ClassDef::default();
        original
            .components
            .insert("location".into(), Component::empty_with_span(Span::DUMMY));
        let mut relocated = original.clone();
        relocated.name.token_number = 22;
        relocated.location.start = 50;
        assert!(original.same_source_declaration(&relocated));
        relocated.components["location"].shape = vec![3];
        assert!(!original.same_source_declaration(&relocated));
    }
}
