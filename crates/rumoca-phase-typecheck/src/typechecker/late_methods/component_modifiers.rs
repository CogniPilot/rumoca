//! Component-modifier validation for the late typecheck pass: modifier name
//! resolution against builtin attributes and class members (MLS §7.2), and the
//! type/unit-syntax checks applied to each accepted modifier value.

use super::*;

impl TypeChecker {
    pub(crate) fn validate_component_modifier_names(
        &mut self,
        comp_name: &str,
        comp: &Component,
        type_table: &TypeTable,
        type_id: TypeId,
    ) {
        let root_type_id = self.resolve_type_root(type_table, type_id);
        let Some(ty) = type_table.get(root_type_id) else {
            return;
        };

        if matches!(ty, Type::Builtin(_)) {
            self.validate_builtin_component_modifiers(comp_name, comp, type_table, type_id);
            return;
        }
        // MLS 3.7 §4.9.5: the attributes of an enumeration type are predefined
        // like those of Real, and have no elements either.
        if matches!(ty, Type::Enumeration(_)) {
            self.validate_attribute_modifiers(comp_name, comp, "enumeration component");
            return;
        }

        let Type::Class(class_ty) = ty else {
            return;
        };
        let Some(allowed_roots) = self.component_modifier_targets.get(&class_ty.def_id) else {
            return;
        };
        let allowed_roots = allowed_roots.clone();

        for (modifier_name, modifier_expr) in &comp.modifications {
            if modifier_name.starts_with(rumoca_core::CONSTRAINEDBY_MOD_PREFIX) {
                continue;
            }
            let modifier_root = Self::modifier_root_name(modifier_name);
            if modifier_root.is_empty() {
                continue;
            }
            let Some(&protected) = allowed_roots.get(modifier_root.as_str()) else {
                self.emit_unknown_component_modifier(
                    comp_name,
                    comp,
                    modifier_name,
                    modifier_expr,
                    modifier_root.as_str(),
                );
                continue;
            };
            if protected {
                self.emit_protected_component_modifier(
                    comp_name,
                    comp,
                    modifier_expr,
                    modifier_root.as_str(),
                );
                continue;
            }
            let owner = ModifierOwner {
                comp_name,
                comp,
                class_def_id: class_ty.def_id,
                type_table,
            };
            self.validate_class_modifier_path(
                &owner,
                modifier_name,
                modifier_expr,
                UnknownModifierElement::Refuse,
            );
            // `p(sub(k = 2))` names `sub.k` as `p(sub.k = 2)` does (MLS 3.7
            // §7.2), so a protected element inside it is refused by the same
            // path walk. An element this pass can't resolve is not refused
            // here: nested modifications reach elements of types it doesn't
            // see (a record of a replaceable `Medium`, an enumeration's
            // attributes), which the instantiated model checks.
            for (path, nested) in nested_modifier_paths(modifier_name, modifier_expr) {
                self.validate_class_modifier_path(
                    &owner,
                    &path,
                    nested,
                    UnknownModifierElement::Ignore,
                );
            }
        }
    }

    fn validate_class_modifier_path(
        &mut self,
        owner: &ModifierOwner<'_>,
        modifier_name: &str,
        modifier_expr: &Expression,
        unknown: UnknownModifierElement,
    ) {
        let ModifierOwner {
            comp_name,
            comp,
            class_def_id,
            type_table,
        } = *owner;
        let segments = Self::modifier_segments(modifier_name);
        if segments.len() <= 1 {
            return;
        }

        let Some(mut current_type_id) = self
            .component_modifier_member_types
            .get(&class_def_id)
            .and_then(|members| members.get(&segments[0]).copied())
        else {
            return;
        };

        for (idx, segment) in segments.iter().enumerate().skip(1) {
            let is_last = idx == segments.len() - 1;
            match self.advance_modifier_path_segment(current_type_id, segment, is_last, type_table)
            {
                ModifierPathAdvance::Next(next_type_id) => current_type_id = next_type_id,
                ModifierPathAdvance::Complete => return,
                ModifierPathAdvance::Invalid if unknown == UnknownModifierElement::Ignore => return,
                ModifierPathAdvance::Invalid => {
                    self.emit_unknown_component_modifier(
                        comp_name,
                        comp,
                        modifier_name,
                        modifier_expr,
                        segment,
                    );
                    return;
                }
                ModifierPathAdvance::Protected => {
                    self.emit_protected_component_modifier(comp_name, comp, modifier_expr, segment);
                    return;
                }
            }
        }
    }

    fn advance_modifier_path_segment(
        &self,
        current_type_id: TypeId,
        segment: &str,
        is_last: bool,
        type_table: &TypeTable,
    ) -> ModifierPathAdvance {
        if current_type_id.is_unknown() {
            return ModifierPathAdvance::Invalid;
        }
        let current_root = self.resolve_type_root(type_table, current_type_id);
        let Some(current_type) = type_table.get(current_root) else {
            return ModifierPathAdvance::Invalid;
        };

        match current_type {
            Type::Builtin(_) => {
                if is_last && Self::is_allowed_builtin_modifier(segment) {
                    ModifierPathAdvance::Complete
                } else {
                    ModifierPathAdvance::Invalid
                }
            }
            Type::Class(class_type) => {
                let protected = self
                    .component_modifier_targets
                    .get(&class_type.def_id)
                    .and_then(|targets| targets.get(segment))
                    .is_some_and(|protected| *protected);
                if protected {
                    return ModifierPathAdvance::Protected;
                }
                self.component_modifier_member_types
                    .get(&class_type.def_id)
                    .and_then(|members| members.get(segment).copied())
                    .map_or(ModifierPathAdvance::Invalid, ModifierPathAdvance::Next)
            }
            _ => ModifierPathAdvance::Invalid,
        }
    }

    fn emit_unknown_component_modifier(
        &mut self,
        comp_name: &str,
        comp: &Component,
        modifier_name: &str,
        modifier_expr: &Expression,
        span_name: &str,
    ) {
        let Some(span) = self.modifier_diagnostic_span(
            comp,
            modifier_expr,
            span_name,
            "unknown component modifier",
        ) else {
            return;
        };
        self.emit_typecheck_error(TypeCheckError::phase_diagnostic(
            "ET001",
            format!(
                "unknown modifier `{}` for component `{}` of type `{}`",
                modifier_name, comp_name, comp.type_name
            ),
            "unknown modifier",
            span,
        ));
    }

    /// MLS 3.7 §4.1: a protected element is modified only in an `extends`
    /// clause, never by a component's modifier; refused by the element's name.
    fn emit_protected_component_modifier(
        &mut self,
        comp_name: &str,
        comp: &Component,
        modifier_expr: &Expression,
        element: &str,
    ) {
        let Some(span) =
            self.modifier_diagnostic_span(comp, modifier_expr, element, "protected modifier")
        else {
            return;
        };
        self.emit_typecheck_error(TypeCheckError::phase_diagnostic(
            "ET001",
            format!(
                "modifier of protected element `{}` for component `{}` of type `{}` (a protected \
                 element is modified only in an extends clause)",
                element, comp_name, comp.type_name
            ),
            "protected element",
            span,
        ));
    }

    pub(crate) fn validate_builtin_component_modifiers(
        &mut self,
        comp_name: &str,
        comp: &Component,
        type_table: &TypeTable,
        type_id: TypeId,
    ) {
        let root_type_id = self.resolve_type_root(type_table, type_id);
        let Some(ty) = type_table.get(root_type_id) else {
            return;
        };
        if !matches!(ty, Type::Builtin(_)) {
            return;
        }
        self.validate_attribute_modifiers(comp_name, comp, "builtin component");
    }

    /// MLS 3.7 §4.9: a component of a predefined or enumeration type is
    /// modified only through the predefined attributes, so a modifier naming
    /// none of them is refused by name; an attribute's own modification is
    /// checked for elements it cannot have.
    fn validate_attribute_modifiers(&mut self, comp_name: &str, comp: &Component, kind: &str) {
        for (modifier_name, modifier_expr) in &comp.modifications {
            if modifier_name.starts_with(rumoca_core::CONSTRAINEDBY_MOD_PREFIX) {
                continue;
            }
            if Self::is_allowed_builtin_modifier(modifier_name) {
                self.validate_builtin_attribute_elements(comp, modifier_name, modifier_expr);
                continue;
            }
            let Some(span) = self.modifier_diagnostic_span(
                comp,
                modifier_expr,
                modifier_name,
                &format!("{kind} modifier"),
            ) else {
                continue;
            };
            self.emit_typecheck_error(TypeCheckError::phase_diagnostic(
                "ET001",
                format!(
                    "unknown modifier `{}` for {kind} `{}` of type `{}`",
                    modifier_name, comp_name, comp.type_name
                ),
                "unknown modifier",
                span,
            ));
        }
    }

    /// MLS 3.7 §4.9: an attribute of a predefined or enumeration type has no
    /// elements, so a modification of one (`Real x(start(y = 1))`) names an
    /// element that does not exist; it is refused here by that element's
    /// name, in OpenModelica's words.
    fn validate_builtin_attribute_elements(
        &mut self,
        comp: &Component,
        attribute: &str,
        modifier_expr: &Expression,
    ) {
        let class_modification = match modifier_expr {
            Expression::Binary {
                op: rumoca_core::OpBinary::Assign,
                lhs,
                ..
            } => lhs.as_ref(),
            other => other,
        };
        let Expression::ClassModification { modifications, .. } = class_modification else {
            return;
        };
        let Some((element, span)) = modifications.iter().find_map(nested_element) else {
            return;
        };
        self.emit_typecheck_error(TypeCheckError::phase_diagnostic(
            "ET001",
            format!(
                "Modified element {attribute}.{element} not found in class {}",
                comp.type_name
            ),
            "modified element not found",
            span,
        ));
    }

    fn modifier_diagnostic_span(
        &mut self,
        comp: &Component,
        modifier_expr: &Expression,
        modifier_name: &str,
        context: &str,
    ) -> Option<Span> {
        self.find_modifier_name_span(comp, modifier_name)
            .or_else(|| {
                let location = match modifier_expr.get_location() {
                    Some(location) => location,
                    None => &comp.location,
                };
                self.diagnostic_location_span(location, context)
            })
    }

    pub(crate) fn check_component_modifier_types_in_class(
        &mut self,
        class: &ClassDef,
        type_table: &TypeTable,
    ) {
        for (comp_name, comp) in &class.components {
            let type_id = comp.type_id.unwrap_or_else(|| {
                self.resolve_type_name(&comp.type_name.to_string(), comp.type_def_id, type_table)
            });
            self.validate_builtin_component_modifier_types(comp_name, comp, type_table, type_id);
        }
    }

    pub(crate) fn validate_builtin_component_modifier_types(
        &mut self,
        comp_name: &str,
        comp: &Component,
        type_table: &TypeTable,
        type_id: TypeId,
    ) {
        let root_type_id = self.resolve_type_root(type_table, type_id);
        let Some(Type::Builtin(builtin_type)) = type_table.get(root_type_id) else {
            return;
        };

        if comp.start_is_modification && !matches!(comp.start, Expression::Empty { .. }) {
            let Some(expected_desc) = Self::builtin_modifier_expected_type(*builtin_type, "start")
            else {
                return;
            };
            self.validate_single_builtin_modifier_type(
                comp_name,
                comp,
                expected_desc,
                "start",
                &comp.start,
                type_table,
            );
        }

        for (modifier_name, modifier_expr) in &comp.modifications {
            if matches!(modifier_name.as_str(), "unit" | "displayUnit") {
                self.validate_unit_modifier_syntax(comp_name, modifier_name, modifier_expr);
            }
            if !Self::is_allowed_builtin_modifier(modifier_name) {
                continue;
            }
            let Some(expected_desc) =
                Self::builtin_modifier_expected_type(*builtin_type, modifier_name)
            else {
                continue;
            };
            self.validate_single_builtin_modifier_type(
                comp_name,
                comp,
                expected_desc,
                modifier_name,
                modifier_expr,
                type_table,
            );
        }
    }

    pub(crate) fn validate_single_builtin_modifier_type(
        &mut self,
        comp_name: &str,
        comp: &Component,
        expected_desc: BuiltinModifierExpectedType,
        modifier_name: &str,
        modifier_expr: &Expression,
        type_table: &TypeTable,
    ) {
        let Some(found_type) = self.infer_expression_type(modifier_expr, type_table) else {
            return;
        };
        if found_type.is_unknown() {
            return;
        }
        let found_root = self.resolve_type_root(type_table, found_type);
        if found_root.is_unknown() || Self::is_unresolved_alias_root(type_table, found_root) {
            return;
        }
        if Self::modifier_value_type_matches(expected_desc, found_root, type_table) {
            return;
        }

        let location = modifier_expr.get_location().unwrap_or(&comp.location);
        let Some(span) = self.diagnostic_location_span(location, "builtin modifier value") else {
            return;
        };
        let expected = Self::modifier_expected_type_name(expected_desc);
        let found = Self::format_type_name(type_table, found_type);
        self.emit_typecheck_error(TypeCheckError::phase_diagnostic(
            "ET002",
            format!(
                "modifier `{}` for builtin component `{}` of type `{}` expects `{}`, found `{}`",
                modifier_name, comp_name, comp.type_name, expected, found
            ),
            "modifier value here",
            span,
        ));
    }

    /// MLS Chapter 19: a non-empty `unit`/`displayUnit` string literal must
    /// match the unit-expression grammar. Under
    /// [`crate::UnitMetadataPolicy::Warn`] a mismatch is reported as a warning.
    fn validate_unit_modifier_syntax(
        &mut self,
        comp_name: &str,
        modifier_name: &str,
        modifier_expr: &Expression,
    ) {
        let Expression::Terminal {
            terminal_type: rumoca_ir_ast::TerminalType::String,
            token,
            ..
        } = modifier_expr
        else {
            return;
        };
        let unit = token.text.trim_matches('"');
        if let Err(error) = crate::unit_syntax::validate_unit_expression(unit) {
            let Some(span) = self.diagnostic_location_span(&token.location, "unit modifier syntax")
            else {
                return;
            };
            let mut diagnostic = TypeCheckError::phase_diagnostic(
                "ET010",
                format!("invalid {modifier_name} for `{comp_name}`: {error}"),
                "unit string here",
                span,
            )
            .to_diagnostic();
            if self.unit_metadata_policy == crate::UnitMetadataPolicy::Warn {
                diagnostic.severity = rumoca_core::DiagnosticSeverity::Warning;
            }
            self.diagnostics.emit(diagnostic);
        }
    }

    pub(crate) fn builtin_modifier_expected_type(
        component_builtin_type: rumoca_ir_ast::BuiltinType,
        modifier_name: &str,
    ) -> Option<BuiltinModifierExpectedType> {
        match modifier_name {
            "fixed" | "unbounded" => Some(BuiltinModifierExpectedType::Boolean),
            "unit" | "displayUnit" | "quantity" => Some(BuiltinModifierExpectedType::String),
            "start" | "min" | "max" | "nominal" => Some(BuiltinModifierExpectedType::Component(
                component_builtin_type,
            )),
            // TODO(MLS §4.9): enforce enum/record contracts for stateSelect,
            // uncertain, and distribution when those type identities are tracked.
            _ => None,
        }
    }

    pub(crate) fn modifier_expected_type_name(expected: BuiltinModifierExpectedType) -> String {
        match expected {
            BuiltinModifierExpectedType::Boolean => "Boolean".to_string(),
            BuiltinModifierExpectedType::String => "String".to_string(),
            BuiltinModifierExpectedType::Component(component_builtin_type) => {
                component_builtin_type.name().to_string()
            }
        }
    }

    pub(crate) fn modifier_value_type_matches(
        expected: BuiltinModifierExpectedType,
        found_root_type: TypeId,
        type_table: &TypeTable,
    ) -> bool {
        let Some(found_type) = type_table.get(found_root_type) else {
            return false;
        };
        match expected {
            BuiltinModifierExpectedType::Boolean => {
                matches!(
                    found_type,
                    Type::Builtin(rumoca_ir_ast::BuiltinType::Boolean)
                )
            }
            BuiltinModifierExpectedType::String => {
                matches!(
                    found_type,
                    Type::Builtin(rumoca_ir_ast::BuiltinType::String)
                )
            }
            BuiltinModifierExpectedType::Component(component_builtin) => {
                let matches_component = matches!(
                    (component_builtin, found_type),
                    (
                        rumoca_ir_ast::BuiltinType::Real,
                        Type::Builtin(rumoca_ir_ast::BuiltinType::Real)
                    ) | (
                        rumoca_ir_ast::BuiltinType::Integer,
                        Type::Builtin(rumoca_ir_ast::BuiltinType::Integer)
                    ) | (
                        rumoca_ir_ast::BuiltinType::Boolean,
                        Type::Builtin(rumoca_ir_ast::BuiltinType::Boolean)
                    ) | (
                        rumoca_ir_ast::BuiltinType::String,
                        Type::Builtin(rumoca_ir_ast::BuiltinType::String)
                    ) | (
                        rumoca_ir_ast::BuiltinType::Clock,
                        Type::Builtin(rumoca_ir_ast::BuiltinType::Clock)
                    )
                );
                if matches_component {
                    return true;
                }
                // MLS §6.7: Integer expressions are assignment-compatible with Real.
                matches!(
                    (component_builtin, found_type),
                    (
                        rumoca_ir_ast::BuiltinType::Real,
                        Type::Builtin(rumoca_ir_ast::BuiltinType::Integer)
                    )
                )
            }
        }
    }

    pub(crate) fn is_allowed_builtin_modifier(name: &str) -> bool {
        rumoca_core::is_any_predefined_component_attribute(name)
            || matches!(name, "uncertain" | "distribution")
    }

    fn modifier_root_name(modifier_name: &str) -> String {
        let path = rumoca_core::ComponentPath::from_flat_path(modifier_name);
        let segment = path.parts().first().map_or(modifier_name, String::as_str);
        rumoca_core::split_trailing_subscript_suffix(segment)
            .map_or(segment, |(root, _subscript)| root)
            .to_string()
    }

    fn modifier_segments(modifier_name: &str) -> Vec<String> {
        rumoca_core::ComponentPath::from_flat_path(modifier_name)
            .parts()
            .iter()
            .map(String::as_str)
            .map(Self::normalize_modifier_segment)
            .filter(|segment| !segment.is_empty())
            .collect()
    }

    fn normalize_modifier_segment(segment: &str) -> String {
        let trimmed = segment.trim();
        let root = rumoca_core::split_trailing_subscript_suffix(trimmed)
            .map_or(trimmed, |(prefix, _subscript)| prefix);
        root.trim().to_string()
    }
}

/// The component whose modifier a path walk checks, and its class.
#[derive(Clone, Copy)]
struct ModifierOwner<'a> {
    comp_name: &'a str,
    comp: &'a Component,
    class_def_id: DefId,
    type_table: &'a TypeTable,
}

/// Whether a path walk refuses an element it can't resolve.
#[derive(Clone, Copy, PartialEq, Eq)]
enum UnknownModifierElement {
    Refuse,
    Ignore,
}

/// Every element a modification's nested class modification names, as a
/// dotted path below `name`, at any depth, with the modification naming it.
fn nested_modifier_paths<'a>(
    name: &str,
    modification: &'a Expression,
) -> Vec<(String, &'a Expression)> {
    let class_modification = match modification {
        Expression::Binary {
            op: rumoca_core::OpBinary::Assign,
            lhs,
            ..
        } => lhs.as_ref(),
        other => other,
    };
    let Expression::ClassModification { modifications, .. } = class_modification else {
        return Vec::new();
    };
    let mut paths = Vec::new();
    for nested in modifications {
        let Some((element, _)) = nested_element(nested) else {
            continue;
        };
        let path = format!("{name}.{element}");
        paths.extend(nested_modifier_paths(&path, nested));
        paths.push((path, nested));
    }
    paths
}

/// The element a nested modification names, and where it is written.
fn nested_element(modification: &Expression) -> Option<(String, Span)> {
    let target = match modification {
        Expression::Modification { target, .. } | Expression::ClassModification { target, .. } => {
            target
        }
        Expression::Binary {
            op: rumoca_core::OpBinary::Assign,
            lhs,
            ..
        } => match lhs.as_ref() {
            Expression::ClassModification { target, .. } => target,
            _ => return None,
        },
        _ => return None,
    };
    Some((target.to_string(), modification.span()))
}
