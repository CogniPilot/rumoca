//! Equation and reference type/shape compatibility checks (MLS §6.7, §10.5).

use super::*;
use crate::typechecker::late_methods::ComponentReferenceTypeError;

impl TypeChecker {
    /// Check assignment compatibility for a simple equation.
    ///
    /// This currently targets scalar/component identity checks needed for
    /// user-defined type mismatch diagnostics in equations.
    pub(crate) fn check_equation_type_compatibility(
        &mut self,
        lhs: &Expression,
        rhs: &Expression,
        type_table: &TypeTable,
    ) {
        let lhs_ty = self.infer_expression_type(lhs, type_table);
        let rhs_ty = self.infer_expression_type(rhs, type_table);

        let (Some(lhs_ty), Some(rhs_ty)) = (lhs_ty, rhs_ty) else {
            return;
        };
        if lhs_ty.is_unknown() || rhs_ty.is_unknown() {
            return;
        }
        let lhs_root = self.resolve_type_root(type_table, lhs_ty);
        let rhs_root = self.resolve_type_root(type_table, rhs_ty);
        if Self::is_unresolved_alias_root(type_table, lhs_root)
            || Self::is_unresolved_alias_root(type_table, rhs_root)
        {
            return;
        }
        if self.equation_types_compatible(type_table, lhs_ty, rhs_ty) {
            self.check_equation_shape_compatibility(lhs, rhs, type_table);
            return;
        }

        let Some(location) = lhs.get_location().or_else(|| rhs.get_location()) else {
            return;
        };
        self.emit_assignment_type_mismatch(
            lhs_ty,
            rhs_ty,
            location,
            "equation type compatibility",
            "equation assignment here",
            type_table,
        );
    }

    pub(crate) fn check_assignment_type_compatibility(
        &mut self,
        target: &rumoca_ir_ast::ComponentReference,
        value: &Expression,
        type_table: &TypeTable,
    ) {
        let Some(expected) = self.infer_component_ref_type(target, type_table) else {
            return;
        };
        let Some(found) = self.infer_expression_type(value, type_table) else {
            return;
        };
        self.check_expected_expression_type(
            expected,
            found,
            target.get_location().or_else(|| value.get_location()),
            "algorithm assignment type compatibility",
            "algorithm assignment here",
            type_table,
        );
    }

    pub(crate) fn check_expected_expression_type(
        &mut self,
        expected: TypeId,
        found: TypeId,
        location: Option<&rumoca_core::Location>,
        context: &str,
        label: &str,
        type_table: &TypeTable,
    ) {
        if expected.is_unknown() || found.is_unknown() {
            return;
        }
        let expected_root = self.resolve_type_root(type_table, expected);
        let found_root = self.resolve_type_root(type_table, found);
        if Self::is_unresolved_alias_root(type_table, expected_root)
            || Self::is_unresolved_alias_root(type_table, found_root)
            || self.assignment_types_compatible(type_table, expected, found)
        {
            return;
        }
        let Some(location) = location else {
            return;
        };
        self.emit_assignment_type_mismatch(expected, found, location, context, label, type_table);
    }

    fn emit_assignment_type_mismatch(
        &mut self,
        expected: TypeId,
        found: TypeId,
        location: &rumoca_core::Location,
        context: &str,
        label: &str,
        type_table: &TypeTable,
    ) {
        let Some(span) = self.diagnostic_location_span(location, context) else {
            return;
        };
        let expected = Self::format_type_name(type_table, expected);
        let found = Self::format_type_name(type_table, found);
        self.emit_typecheck_error(TypeCheckError::phase_diagnostic(
            "ET002",
            format!("type mismatch: expected `{expected}`, found `{found}`"),
            label,
            span,
        ));
    }

    fn assignment_types_compatible(
        &self,
        type_table: &TypeTable,
        lhs: TypeId,
        rhs: TypeId,
    ) -> bool {
        if lhs == rhs || self.nominal_class_types_compatible(type_table, lhs, rhs) {
            return true;
        }
        let lhs_root = self.resolve_type_root(type_table, lhs);
        let rhs_root = self.resolve_type_root(type_table, rhs);
        if lhs_root == rhs_root
            || self.nominal_class_types_compatible(type_table, lhs_root, rhs_root)
        {
            return true;
        }
        if let (Some(Type::Enumeration(a)), Some(Type::Enumeration(b))) =
            (type_table.get(lhs_root), type_table.get(rhs_root))
        {
            return a.compatible_with(b);
        }
        matches!(
            (type_table.get(lhs_root), type_table.get(rhs_root)),
            (Some(Type::Builtin(_)), Some(Type::Builtin(_)))
        ) && !Self::builtin_roots_incompatible(type_table, lhs_root, rhs_root)
    }

    pub(in crate::typechecker) fn equation_types_compatible(
        &self,
        type_table: &TypeTable,
        lhs: TypeId,
        rhs: TypeId,
    ) -> bool {
        if self.assignment_types_compatible(type_table, lhs, rhs) {
            return true;
        }
        let lhs_root = self.resolve_type_root(type_table, lhs);
        let rhs_root = self.resolve_type_root(type_table, rhs);
        matches!(
            (type_table.get(lhs_root), type_table.get(rhs_root)),
            (
                Some(Type::Builtin(
                    rumoca_ir_ast::BuiltinType::Real | rumoca_ir_ast::BuiltinType::Integer
                )),
                Some(Type::Builtin(
                    rumoca_ir_ast::BuiltinType::Real | rumoca_ir_ast::BuiltinType::Integer
                ))
            )
        )
    }

    fn nominal_class_types_compatible(
        &self,
        type_table: &TypeTable,
        expected: TypeId,
        found: TypeId,
    ) -> bool {
        if let (Some(Type::Class(expected)), Some(Type::Class(found))) =
            (type_table.get(expected), type_table.get(found))
        {
            self.class_extends(found.def_id, expected.def_id)
        } else {
            false
        }
    }

    /// MLS §12.4.1: a record argument of another class agrees with a record
    /// parameter when both have the same named public elements (§6.2), each
    /// of an agreeing type and the same sizes, at every level. A record whose
    /// interface is uncertain does not agree this way.
    pub(in crate::typechecker) fn record_argument_agrees(
        &self,
        type_table: &TypeTable,
        expected: TypeId,
        found: TypeId,
    ) -> bool {
        self.record_interfaces_agree(type_table, expected, found, 0)
    }

    fn record_interfaces_agree(
        &self,
        type_table: &TypeTable,
        expected: TypeId,
        found: TypeId,
        depth: usize,
    ) -> bool {
        const DEEPEST_RECORD: usize = 32;
        if depth > DEEPEST_RECORD {
            return false;
        }
        let expected_root = self.resolve_type_root(type_table, expected);
        let found_root = self.resolve_type_root(type_table, found);
        let (Some(Type::Class(expected_class)), Some(Type::Class(found_class))) =
            (type_table.get(expected_root), type_table.get(found_root))
        else {
            return false;
        };
        let (Some(expected_elements), Some(found_elements)) = (
            self.record_interfaces.get(&expected_class.def_id),
            self.record_interfaces.get(&found_class.def_id),
        ) else {
            return false;
        };
        expected_elements.len() == found_elements.len()
            && expected_elements.iter().all(|(name, expected_element)| {
                found_elements.get(name).is_some_and(|found_element| {
                    found_element.shape == expected_element.shape
                        && self.record_element_types_agree(
                            type_table,
                            expected_element.type_id,
                            found_element.type_id,
                            depth,
                        )
                })
            })
    }

    /// An element agrees when its type is the parameter element's type, or
    /// extends it, or is a record that agrees by its own elements. A builtin
    /// element agrees only with the same builtin: Integer for Real is not
    /// coerced inside a record.
    fn record_element_types_agree(
        &self,
        type_table: &TypeTable,
        expected: TypeId,
        found: TypeId,
        depth: usize,
    ) -> bool {
        if expected == found || self.nominal_class_types_compatible(type_table, expected, found) {
            return true;
        }
        let expected_root = self.resolve_type_root(type_table, expected);
        let found_root = self.resolve_type_root(type_table, found);
        expected_root == found_root
            || self.nominal_class_types_compatible(type_table, expected_root, found_root)
            || self.record_interfaces_agree(type_table, expected, found, depth + 1)
    }

    fn class_extends(&self, found: rumoca_core::DefId, expected: rumoca_core::DefId) -> bool {
        let mut pending = vec![found];
        let mut visited = std::collections::HashSet::new();
        while let Some(current) = pending.pop() {
            if current == expected {
                return true;
            }
            if !visited.insert(current) {
                continue;
            }
            if let Some(bases) = self.class_base_def_ids.get(&current) {
                pending.extend(bases.iter().copied());
            }
        }
        false
    }

    pub(in crate::typechecker) fn validate_component_reference(
        &mut self,
        comp: &rumoca_ir_ast::ComponentReference,
        type_table: &TypeTable,
        active_domains: Option<&[TypeId]>,
    ) {
        if self.is_iterator_reference(comp) {
            return;
        }
        match self.resolve_component_reference_type(comp, type_table) {
            Ok(_) => self.validate_component_subscripts(comp, active_domains, type_table.integer()),
            Err(ComponentReferenceTypeError::MissingMember(missing)) => {
                self.emit_unknown_component_member(missing, type_table);
            }
            Err(ComponentReferenceTypeError::MissingSourceContext(error)) => {
                self.emit_typecheck_error(error);
            }
            Err(ComponentReferenceTypeError::AmbiguousIdentity { reference, span }) => {
                self.emit_typecheck_error(TypeCheckError::phase_diagnostic(
                    "ET001",
                    format!(
                        "ambiguous component identity for `{reference}`; resolved instance candidates disagree"
                    ),
                    "ambiguous component reference",
                    span,
                ));
            }
        }
    }

    /// MLS §10.5: check rank throughout and constant index values on active paths.
    fn validate_component_subscripts(
        &mut self,
        comp: &rumoca_ir_ast::ComponentReference,
        mut active_domains: Option<&[TypeId]>,
        integer: TypeId,
    ) {
        // Absence from the concrete instance-shape index is unknown, not a
        // scalar declaration. A known scalar is represented explicitly as
        // `Some(Vec::new())` by the shape index.
        let mut effective_shape: Option<Vec<usize>> = None;
        for (part_index, part) in comp.parts.iter().enumerate() {
            let prefix = ComponentPath::from_parts(
                comp.parts
                    .iter()
                    .take(part_index + 1)
                    .map(|part| part.ident.text.to_string()),
            );
            match self.lookup_component_reference_prefix_shape(comp, part_index + 1) {
                // MLS §10.4.1: the shape of `a.b` is `size(a)` ++ `size(b)`.
                // The instance shape index stores every path with its own
                // declared extents, so each part contributes all of them. This
                // is the same composition rule the equation-shape walk uses; a
                // member whose extents happen to repeat the owner's must not be
                // mistaken for an owner-inclusive row.
                SemanticLookup::Found(Some(local_shape)) => {
                    effective_shape
                        .get_or_insert_with(Vec::new)
                        .extend_from_slice(&local_shape);
                }
                // Nothing concrete is known about this part's extents:
                // `Found(None)` is a declaration whose dimensions exist but
                // whose extents are not evaluable in this instance,
                // `Ambiguous` is disagreeing candidates, and `Missing` is a
                // path the concrete instance-shape index has no row for at
                // all. Unknown shape is not scalar - a known scalar is
                // `Some(Vec::new())` - so all three abstain.
                //
                // `Missing` must clear the accumulator rather than leave it
                // standing. §10.4.1 composes the reference shape from every
                // part, so a part with unknown extents makes the composition
                // unknown; keeping the enclosing prefix's vector would measure
                // this part's subscripts against extents that belong to an
                // earlier part and are already consumed, and report the
                // leftover count (`has 0 dimension(s)`) as if it were this
                // declaration's rank.
                SemanticLookup::Found(None)
                | SemanticLookup::Ambiguous
                | SemanticLookup::Missing => {
                    effective_shape = None;
                }
            }
            let Some(subscripts) = part.subs.as_ref() else {
                continue;
            };
            let group = active_domains.map(|domains| {
                let (group, rest) = domains.split_at(subscripts.len());
                active_domains = Some(rest);
                group
            });
            let Some(known_shape) = effective_shape.as_mut() else {
                continue;
            };
            self.validate_subscript_group(
                &prefix,
                known_shape,
                subscripts,
                &part.ident.location,
                group,
                integer,
            );
        }
    }

    fn validate_subscript_group(
        &mut self,
        path: &ComponentPath,
        effective_shape: &mut Vec<usize>,
        subscripts: &[rumoca_ir_ast::Subscript],
        location: &rumoca_core::Location,
        active_domains: Option<&[TypeId]>,
        integer: TypeId,
    ) {
        let Some(span) = self.diagnostic_location_span(location, "component subscript validation")
        else {
            return;
        };
        if subscripts.len() > effective_shape.len() {
            self.emit_typecheck_error(TypeCheckError::phase_diagnostic(
                "ET009",
                format!(
                    "`{path}` has {} dimension(s) but is subscripted with {} subscript(s) (MLS §10.5.1)",
                    effective_shape.len(),
                    subscripts.len()
                ),
                "subscripted reference here",
                span,
            ));
            return;
        }
        if let Some(domains) = active_domains {
            self.check_index_bounds(path, effective_shape, subscripts, domains, integer);
        }
        effective_shape.drain(..subscripts.len());
    }

    fn check_index_bounds(
        &mut self,
        path: &ComponentPath,
        shape: &[usize],
        subscripts: &[rumoca_ir_ast::Subscript],
        domains: &[TypeId],
        integer: TypeId,
    ) {
        for ((subscript, &dim), &domain) in subscripts.iter().zip(shape).zip(domains) {
            // Boolean and enumeration end are typed upper bounds, never ordinals.
            if domain != integer {
                continue;
            }
            let rumoca_ir_ast::Subscript::Expression(expr) = subscript else {
                continue;
            };
            if let Some((index, span)) = out_of_bounds_index(expr, dim) {
                self.emit_typecheck_error(TypeCheckError::phase_diagnostic(
                    "ET009",
                    format!(
                        "subscript {index} for `{path}` is out of bounds for dimension of size {dim} (MLS §10.5)"
                    ),
                    "subscripted reference here",
                    span,
                ));
            }
        }
    }

    /// True when two builtin roots cannot appear on the two sides of an
    /// equation. MLS §6.7 permits only the Integer -> Real implicit
    /// conversion among the builtin types; Boolean and String never mix
    /// with the numeric types or each other.
    pub(crate) fn builtin_roots_incompatible(
        type_table: &TypeTable,
        lhs_root: TypeId,
        rhs_root: TypeId,
    ) -> bool {
        use rumoca_ir_ast::BuiltinType;
        let (Some(Type::Builtin(lhs)), Some(Type::Builtin(rhs))) =
            (type_table.get(lhs_root), type_table.get(rhs_root))
        else {
            return false;
        };
        !matches!(
            (lhs, rhs),
            (BuiltinType::Real, BuiltinType::Real | BuiltinType::Integer)
                | (BuiltinType::Integer, BuiltinType::Integer)
                | (BuiltinType::Boolean, BuiltinType::Boolean)
                | (BuiltinType::String, BuiltinType::String)
                | (BuiltinType::Clock, BuiltinType::Clock)
        )
    }
}

/// Only closed Integer arithmetic proves a position here. In particular, a
/// name can denote a modified instance or iterator and a nested reference
/// binds its own end. Neither may borrow the enclosing dimension's value.
fn out_of_bounds_index(expr: &Expression, extent: usize) -> Option<(i64, rumoca_core::Span)> {
    let position = |value: &Expression| {
        rumoca_eval_ast::ast_scalar::eval_integer_index(
            value,
            &|| i64::try_from(extent).ok(),
            &|_| None,
        )
    };
    let invalid =
        |index: i64| !matches!(usize::try_from(index), Ok(i) if (1..=extent).contains(&i));
    let index = match expr {
        Expression::Array { elements, .. } => {
            return elements
                .iter()
                .find_map(|item| out_of_bounds_index(item, extent));
        }
        Expression::Parenthesized { inner, .. } => return out_of_bounds_index(inner, extent),
        Expression::Range {
            start, step, end, ..
        } => {
            let lower = position(start)?;
            let upper = position(end)?;
            if !invalid(lower) && !invalid(upper) {
                return None;
            }
            let step = step.as_deref().map_or(Some(1), position)?;
            selected_extremes(lower, step, upper)?
                .into_iter()
                .find(|&value| invalid(value))?
        }
        _ => position(expr)?,
    };
    invalid(index).then_some((index, expr.span()))
}

/// An empty slice selects no indices and a strided slice need not reach its
/// written stop. Ask the structural domain for its last actual position.
fn selected_extremes(lower: i64, step: i64, upper: i64) -> Option<[i64; 2]> {
    let domain = rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: String::new(),
            lower,
            upper,
            step,
        }],
    };
    let last = domain.scalar_count().ok()?.checked_sub(1)?;
    let tuple = domain.index_tuple_at(last).ok()??;
    Some([lower, *tuple.first()?])
}
