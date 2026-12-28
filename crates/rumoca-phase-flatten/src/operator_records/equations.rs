//! Equation boundaries in Flat use subtraction to represent equality. Only
//! operators *inside* an operand participate in overload resolution (MLS §14.5).
use super::*;

impl Resolver<'_, '_, '_> {
    pub(super) fn rewrite_equation(
        &mut self,
        model: &ModelScope,
        equation: &mut flat::Equation,
    ) -> bool {
        let Some(width) = self.rewrite_residual(model, &mut equation.residual, false) else {
            return false;
        };
        equation.scalar_count = width;
        true
    }

    /// An if-equation with distinct targets contains one residual per arm
    /// (MLS §8.3.4). The DAE record owner only sees a top-level equality, so
    /// even a direct record assignment in an arm needs its field equations.
    fn rewrite_residual(
        &mut self,
        model: &ModelScope,
        residual: &mut Expression,
        conditional: bool,
    ) -> Option<usize> {
        let Expression::If {
            branches,
            else_branch,
            span,
        } = residual
        else {
            return self.rewrite_equality(model, residual, conditional);
        };
        let width = self.rewrite_residual(model, else_branch, true);
        for (guard, arm) in branches {
            *guard = self.rewrite_expression(guard);
            if self.rewrite_residual(model, arm, true) != width {
                self.error.get_or_insert(FlattenError::unsupported_equation(
                    "record if-equation branches require equal field counts",
                    *span,
                ));
            }
        }
        width
    }

    fn rewrite_equality(
        &mut self,
        model: &ModelScope,
        residual: &mut Expression,
        conditional: bool,
    ) -> Option<usize> {
        let Expression::Binary {
            op: OpBinary::Sub,
            lhs,
            rhs,
            span,
        } = residual
        else {
            *residual = self.rewrite_expression(residual);
            return None;
        };
        let lhs = self.rewrite_expression(lhs);
        let rhs = self.rewrite_expression(rhs);
        let span = *span;
        let (left, right) = (self.operand_type(&lhs), self.operand_type(&rhs));
        let pairs = match (left, right) {
            (OperandType::Record(owner), _) | (_, OperandType::Record(owner))
                if conditional || !self.owned_record_equation(model, &lhs, &rhs) =>
            {
                Some((owner, vec![(lhs.clone(), rhs.clone())]))
            }
            (OperandType::RecordVector(owner), _) | (_, OperandType::RecordVector(owner)) => self
                .vector_equation_pairs(&lhs, &rhs, span)
                .map(|pairs| (owner, pairs)),
            _ => None,
        };
        let Some((fields, pairs)) =
            pairs.and_then(|(owner, pairs)| Some((self.owner_fields(model, owner)?, pairs)))
        else {
            *residual = subtract(lhs, rhs, span);
            return None;
        };
        let elements = pairs
            .iter()
            .flat_map(|(lhs, rhs)| {
                fields.iter().map(move |(field, def_id)| {
                    subtract(
                        field_access(lhs, field, *def_id, span),
                        field_access(rhs, field, *def_id, span),
                        span,
                    )
                })
            })
            .collect::<Vec<_>>();
        let width = elements.len();
        *residual = Expression::Array {
            elements,
            kind: rumoca_core::ArrayConstructor::Array,
            span,
        };
        Some(width)
    }

    fn owner_fields(&self, model: &ModelScope, owner: DefId) -> Option<Vec<(String, DefId)>> {
        if let Some(fields) = model.record_fields(owner) {
            return Some(fields);
        }
        let class = self.catalog.classes.get(owner)?;
        Some(
            class
                .components
                .values()
                .filter_map(|component| Some((component.name.clone(), component.def_id?)))
                .collect(),
        )
    }

    /// A record coordinate equal to a record call or another record
    /// coordinate of the same declared record class, which the DAE record
    /// owner reads directly.
    fn owned_record_equation(
        &mut self,
        model: &ModelScope,
        lhs: &Expression,
        rhs: &Expression,
    ) -> bool {
        let owned_shape = matches!(
            (lhs, rhs),
            (
                Expression::VarRef { subscripts, .. },
                Expression::FunctionCall { .. } | Expression::VarRef { .. }
            ) if subscripts.is_empty()
        );
        owned_shape
            && match (self.record_def(model, lhs), self.record_def(model, rhs)) {
                (Some(left), Some(right)) => left == right,
                _ => false,
            }
    }

    /// The declared record class of a record-valued expression.
    fn record_def(&mut self, model: &ModelScope, expression: &Expression) -> Option<DefId> {
        match expression {
            Expression::VarRef { name, .. } => model.record_def(name.as_str()).or_else(|| {
                let def = name.component_ref()?.target_def_id();
                self.catalog.declared_record(def)
            }),
            Expression::FunctionCall { name, .. } => {
                let def = name.component_ref()?.target_def_id();
                let class = self.catalog.classes.get(def)?;
                if class.class_type == rumoca_core::ClassType::Record {
                    return Some(def);
                }
                class
                    .components
                    .values()
                    .find(|component| {
                        matches!(component.causality, rumoca_core::Causality::Output(_))
                    })?
                    .type_def_id
            }
            _ => None,
        }
    }
}

fn subtract(lhs: Expression, rhs: Expression, span: Span) -> Expression {
    binary(&OpBinary::Sub, lhs, rhs, span)
}

fn field_access(base: &Expression, field: &str, def_id: DefId, span: Span) -> Expression {
    Expression::FieldAccess {
        base: Box::new(base.clone()),
        field: field.to_string(),
        field_def_id: def_id,
        span,
    }
}
