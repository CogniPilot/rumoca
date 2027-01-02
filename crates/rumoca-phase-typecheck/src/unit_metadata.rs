//! MLS §19.1. A literal and its unchanged instance value describe one unit.
//! A distinct override still requires its own check. Only a source literal
//! can supply the exact token location.

use super::*;

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub(crate) enum UnitAttribute {
    Unit,
    DisplayUnit,
}

impl UnitAttribute {
    pub(crate) fn from_name(name: &str) -> Option<Self> {
        match name {
            "unit" => Some(Self::Unit),
            "displayUnit" => Some(Self::DisplayUnit),
            _ => None,
        }
    }

    fn name(self) -> &'static str {
        match self {
            Self::Unit => "unit",
            Self::DisplayUnit => "displayUnit",
        }
    }
}

impl TypeChecker {
    pub(crate) fn check_declared_unit(
        &mut self,
        name: &str,
        declaration: Option<DefId>,
        attribute: UnitAttribute,
        expression: &Expression,
    ) {
        let Expression::Terminal {
            terminal_type: rumoca_ir_ast::TerminalType::String,
            token,
            ..
        } = expression
        else {
            return;
        };
        if let Some(id) = declaration
            && self.current_instance_semantics.bind_unit_literal(
                self.current_class_instance_id,
                self.current_instance_scope.as_ref(),
                id,
                attribute,
                token,
            )
        {
            return;
        }
        // Standalone trees, functions and declarations without an instance.
        self.check_unit(
            name,
            attribute,
            &token.text,
            &token.location,
            "unit string here",
        );
    }

    pub(crate) fn validate_effective_unit_metadata(&mut self, overlay: &InstanceOverlay) {
        for (&id, component) in &overlay.components {
            self.check_instance_unit(id, component, UnitAttribute::Unit);
            self.check_instance_unit(id, component, UnitAttribute::DisplayUnit);
        }
    }

    fn check_instance_unit(
        &mut self,
        id: InstanceId,
        component: &rumoca_ir_ast::InstanceData,
        attribute: UnitAttribute,
    ) {
        let value = match attribute {
            UnitAttribute::Unit => component.unit.as_deref(),
            UnitAttribute::DisplayUnit => component.display_unit.as_deref(),
        };
        let name = &component.qualified_name;
        if let Some(token) = self
            .current_instance_semantics
            .take_unit_literal(id, attribute)
        {
            self.check_unit(
                name,
                attribute,
                &token.text,
                &token.location,
                "unit string here",
            );
            if value == Some(token.text.as_ref()) {
                return;
            }
        }
        if let Some(unit) = value {
            self.check_unit(
                name,
                attribute,
                unit,
                &component.source_location,
                "component with invalid effective unit",
            );
        }
    }

    fn check_unit(
        &mut self,
        component: impl std::fmt::Display,
        attribute: UnitAttribute,
        unit: &str,
        location: &rumoca_core::Location,
        label: &str,
    ) {
        let Err(error) = crate::unit_syntax::validate_unit_expression(unit) else {
            return;
        };
        let Some(span) = self.diagnostic_location_span(location, "unit metadata") else {
            return;
        };
        let mut diagnostic = TypeCheckError::phase_diagnostic(
            "ET010",
            format!("invalid {} for `{component}`: {error}", attribute.name()),
            label,
            span,
        )
        .to_diagnostic();
        if self.unit_metadata_policy == UnitMetadataPolicy::Warn {
            diagnostic.severity = rumoca_core::DiagnosticSeverity::Warning;
        }
        self.diagnostics.emit(diagnostic);
    }
}
