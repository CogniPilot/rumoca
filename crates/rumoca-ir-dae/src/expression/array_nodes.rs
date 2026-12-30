use super::*;

impl<'dae> ExpressionAt<'_, 'dae> {
    pub fn array(
        self,
        elements: impl IntoIterator<Item = ExprId<'dae>>,
    ) -> Result<ExprId<'dae>, DaeConstructionError> {
        let elements = elements.into_iter().collect::<Vec<_>>();
        if elements.is_empty() {
            return Err(DaeConstructionError::EmptyArray {
                span: self.provenance.span(),
            });
        }
        let binder_domain =
            merged_binder_domain(self.storage, elements.iter().copied(), self.provenance)?;
        let element_ty = common_type(self.storage, &elements, self.provenance)?;
        let variability = max_variability(self.storage, &elements, self.provenance)?;
        let mut dimensions = Vec::with_capacity(element_ty.dimensions().len() + 1);
        dimensions.push(checked_u32(
            elements.len(),
            "array extent",
            self.provenance,
        )?);
        dimensions.extend_from_slice(element_ty.dimensions());
        let ty = self
            .storage
            .intern_type(element_ty.with_dimensions(dimensions), self.provenance)?;
        let operands = self
            .storage
            .expressions
            .push_operands(elements.into_iter().map(ExprId::index), self.provenance)?;
        self.insert(ExprNode::Array { operands }, ty, variability, binder_domain)
    }

    /// MLS §10.4.2. Even when no element survives concatenation, every
    /// operand participates in the common element type.
    pub fn concatenate_empty_vectors(
        self,
        operands: &[ExprId<'dae>],
    ) -> Result<ExprId<'dae>, DaeConstructionError> {
        let at = self.provenance;
        let ty = common_type(self.storage, operands, at)?;
        if ty.dimensions() != [0] {
            return Err(DaeConstructionError::ShapeMismatch { span: at.span() });
        }
        let value_type = self.storage.intern_type(ty, at)?;
        self.empty_array(value_type)
    }

    /// Construct an empty array using its context-proven value type.
    ///
    /// An empty literal has no element expression from which to derive its
    /// scalar type or trailing dimensions, so its semantic owner must supply
    /// an array type whose outer extent is zero.
    pub fn empty_array(
        self,
        value_type: ValueTypeId<'dae>,
    ) -> Result<ExprId<'dae>, DaeConstructionError> {
        let ty = self
            .storage
            .value_type_at(value_type.index(), self.provenance)?;
        if ty.is_record() || ty.dimensions().first() != Some(&0) {
            return Err(DaeConstructionError::ShapeMismatch {
                span: self.provenance.span(),
            });
        }
        let operands = self
            .storage
            .expressions
            .push_operands(std::iter::empty(), self.provenance)?;
        self.insert(
            ExprNode::Array { operands },
            value_type,
            ExpressionVariability::Constant,
            None,
        )
    }
    pub fn range(
        self,
        start: ExprId<'dae>,
        explicit_step: Option<ExprId<'dae>>,
        stop: ExprId<'dae>,
    ) -> Result<ExprId<'dae>, DaeConstructionError> {
        let start_value = range_bound(self.storage, start, self.provenance)?;
        let explicit_step_value = explicit_step
            .map(|step| range_bound(self.storage, step, self.provenance))
            .transpose()?;
        let stop_value = range_bound(self.storage, stop, self.provenance)?;
        let step_value = match explicit_step_value {
            Some((0, provenance)) => {
                return Err(DaeConstructionError::ZeroRangeStep {
                    span: provenance.span(),
                });
            }
            Some((value, _)) => value,
            None => 1,
        };
        // Literal bounds evaluated under a conditional arm inherit that
        // arm's domain. Keep it until the enclosing comprehension closes it.
        let binder_domain = merged_binder_domain(
            self.storage,
            [start, stop].into_iter().chain(explicit_step),
            self.provenance,
        )?;
        let extent = range_extent(start_value.0, step_value, stop_value.0, self.provenance)?;
        let ty = self.storage.intern_type(
            ValueType::array(ScalarType::Integer, [extent]),
            self.provenance,
        )?;
        self.insert(
            ExprNode::Range {
                start: start.index(),
                explicit_step: explicit_step.map(ExprId::index),
                stop: stop.index(),
            },
            ty,
            ExpressionVariability::Constant,
            binder_domain,
        )
    }

    pub fn comprehension(
        self,
        domain: DomainId<'dae>,
        body: ExprId<'dae>,
    ) -> Result<ExprId<'dae>, DaeConstructionError> {
        let domain_extents = self.storage.domain_extents(domain, self.provenance)?;
        let body_ty = self.storage.expr_type(body, self.provenance)?.clone();
        let variability = self.storage.expr_variability(body, self.provenance)?;
        // MLS §3.6.5 / §10.4: the comprehension closes its binder domain,
        // while insertion retains and checks the current model arm.
        self.storage
            .expect_domain_coordinates(body, domain, self.provenance)?;
        let mut dimensions = Vec::with_capacity(body_ty.dimensions().len() + domain_extents.len());
        dimensions.extend_from_slice(domain_extents);
        dimensions.extend_from_slice(body_ty.dimensions());
        let ty = self
            .storage
            .intern_type(body_ty.with_dimensions(dimensions), self.provenance)?;
        let binder_domain = self.storage.domain_parent(domain, self.provenance)?;
        self.insert(
            ExprNode::Comprehension {
                domain: domain.index(),
                body: body.index(),
            },
            ty,
            variability,
            binder_domain,
        )
    }
}

fn range_bound<'dae>(
    storage: &Storage,
    expression: ExprId<'dae>,
    owner: DaeProvenance,
) -> Result<(i64, DaeProvenance), DaeConstructionError> {
    let provenance = storage.expr_provenance(expression, owner)?;
    match storage.expressions.nodes.get(expression.index() as usize) {
        Some(ExprNode::Literal(DaeLiteral::Integer(value))) => Ok((*value, provenance)),
        Some(_) => Err(DaeConstructionError::InvalidRangeBound {
            span: provenance.span(),
        }),
        None => Err(unknown("expression", expression.index(), owner)),
    }
}
