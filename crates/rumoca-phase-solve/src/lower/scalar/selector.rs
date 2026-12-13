//! Translation-time selection over checked DAE expressions.
//!
//! [`ScalarSelector`] answers which operand scalar an output scalar reads,
//! without emitting any op. Subscripts, slices, and array updates are resolved
//! against the extents the DAE already checked, so a projection either names an
//! exact scalar or is rejected as not compile-time computable.

#[cfg(test)]
mod tests;

use super::*;
use rumoca_core::{flatten_coordinates, row_major_coordinates};
use rumoca_eval_dae::{DomainPointError, domain_point_integer};

impl<'dae> ScalarSelector<'dae> {
    pub(in crate::lower) const fn view(&self) -> dae::DaeView<'dae> {
        self.view
    }

    pub(in crate::lower) fn new(
        view: dae::DaeView<'dae>,
        domain_point: Option<(dae::DomainId<'dae>, &[i64])>,
    ) -> Self {
        Self {
            view,
            domain_points: domain_point
                .map(|(domain, values)| vec![(domain, values.to_vec())])
                .unwrap_or_default(),
        }
    }

    pub(super) fn from_points(
        view: dae::DaeView<'dae>,
        domain_points: &[(dae::DomainId<'dae>, Vec<i64>)],
    ) -> Self {
        Self {
            view,
            domain_points: domain_points.to_vec(),
        }
    }

    pub(in crate::lower) fn coordinate(
        &self,
        expression: dae::ExprId<'dae>,
        scalar: usize,
    ) -> Result<Option<(dae::CoordinateView<'dae>, usize)>, LowerError> {
        let node = self.node(expression);
        match node.operation() {
            dae::ExpressionOperation::Coordinate(coordinate) => Ok(Some((coordinate, scalar))),
            dae::ExpressionOperation::Unary {
                operator: dae::UnaryOperator::Plus,
                operand,
            } => self.coordinate(operand, scalar),
            dae::ExpressionOperation::Array(elements) => {
                let first = elements.get(0).expect("checked array is nonempty");
                let count = scalar_count(self.view, first);
                self.coordinate(
                    elements
                        .get(scalar / count)
                        .expect("checked scalar selects an array element"),
                    scalar % count,
                )
            }
            dae::ExpressionOperation::Comprehension { domain, body } => {
                let (nested, body_scalar) = self.comprehension_point(domain, body, scalar)?;
                nested.coordinate(body, body_scalar)
            }
            dae::ExpressionOperation::Index { base, subscripts } => {
                let selected = self.indexed_base_scalar(
                    base,
                    subscripts,
                    node.value_type().dimensions(),
                    scalar,
                )?;
                self.coordinate(base, selected)
            }
            dae::ExpressionOperation::Builtin {
                builtin: dae::PureBuiltin::Transpose,
                arguments,
            } => {
                let operand = arguments.get(0).expect("checked transpose operand");
                self.coordinate(operand, self.transpose_scalar(operand, scalar))
            }
            _ => Ok(None),
        }
    }

    /// The selector at the comprehension point one scalar of `domain`'s
    /// comprehension reads, with the scalar it selects inside `body`.
    pub(super) fn comprehension_point(
        &self,
        domain: dae::DomainId<'dae>,
        body: dae::ExprId<'dae>,
        scalar: usize,
    ) -> Result<(Self, usize), LowerError> {
        let span = self.node(body).provenance().span();
        let body_count = scalar_count(self.view, body);
        let values = self
            .view
            .domain(domain)
            .ok_or_else(|| LowerError::contract("comprehension domain does not resolve", span))?
            .structured()
            .index_tuple_at(scalar / body_count)
            .map_err(|_| LowerError::contract("comprehension domain is not valid", span))?
            .ok_or_else(|| LowerError::contract("scalar selects no comprehension point", span))?;
        let mut nested = self.clone();
        nested.domain_points.push((domain, values));
        Ok((nested, scalar % body_count))
    }

    pub(in crate::lower) fn select_array_element(
        &self,
        mut expression: dae::ExprId<'dae>,
        mut scalar: usize,
    ) -> Result<(dae::ExprId<'dae>, usize), LowerError> {
        loop {
            let node = self.node(expression);
            if let dae::ExpressionOperation::ArrayUpdate {
                base,
                value,
                subscripts,
            } = node.operation()
            {
                (expression, scalar) =
                    self.select_updated_component(base, value, subscripts, scalar)?;
                continue;
            }
            let dae::ExpressionOperation::Array(elements) = node.operation() else {
                return Ok((expression, scalar));
            };
            let Some(first) = elements.get(0) else {
                return Err(LowerError::contract(
                    "structured row cannot select an empty aggregate body",
                    node.provenance().span(),
                ));
            };
            let element_count = scalar_count(self.view, first);
            if element_count == 0 {
                return Err(LowerError::contract(
                    "structured row cannot select an empty aggregate element",
                    node.provenance().span(),
                ));
            }
            expression = elements.get(scalar / element_count).ok_or_else(|| {
                LowerError::contract(
                    "structured row selects outside its checked aggregate body",
                    node.provenance().span(),
                )
            })?;
            scalar %= element_count;
        }
    }

    fn select_updated_component(
        &self,
        base: dae::ExprId<'dae>,
        value: dae::ExprId<'dae>,
        subscripts: dae::SubscriptsView<'dae>,
        scalar: usize,
    ) -> Result<(dae::ExprId<'dae>, usize), LowerError> {
        if !subscripts.iter().all(|subscript| match subscript {
            dae::SubscriptView::Whole { .. } => true,
            dae::SubscriptView::Index { expression, .. }
            | dae::SubscriptView::Slice { expression, .. } => {
                self.node(expression).variability() == dae::ExpressionVariability::Constant
            }
        }) {
            return Err(LowerError::non_computable(
                "a derivative residual requires a constant tensor update selection",
                self.node(base).provenance().span(),
            ));
        }
        Ok(
            match self.array_update_value_scalar(
                base,
                subscripts,
                self.node(value).value_type().dimensions(),
                scalar,
            )? {
                Some(selected) => (value, selected),
                None => (base, scalar),
            },
        )
    }

    /// The base scalar an indexed read selects at run time. A subscript that
    /// reads a tunable parameter is not compile-time computable: the
    /// parameter's declared binding is only its start value, so the caller
    /// selects the element from the runtime parameter vector instead.
    pub(super) fn indexed_base_scalar(
        &self,
        base: dae::ExprId<'dae>,
        subscripts: dae::SubscriptsView<'dae>,
        result_dimensions: &[u32],
        result_scalar: usize,
    ) -> Result<usize, LowerError> {
        self.indexed_base_scalar_as(
            base,
            subscripts,
            result_dimensions,
            result_scalar,
            IntegerRead::Selection,
        )
    }

    /// The base scalar an indexed read selects in the model as written, for a
    /// declared-value probe; see [`Self::integer`].
    pub(super) fn probed_indexed_base_scalar(
        &self,
        base: dae::ExprId<'dae>,
        subscripts: dae::SubscriptsView<'dae>,
        result_dimensions: &[u32],
        result_scalar: usize,
    ) -> Result<usize, LowerError> {
        self.indexed_base_scalar_as(
            base,
            subscripts,
            result_dimensions,
            result_scalar,
            IntegerRead::Probe,
        )
    }

    fn indexed_base_scalar_as(
        &self,
        base: dae::ExprId<'dae>,
        subscripts: dae::SubscriptsView<'dae>,
        result_dimensions: &[u32],
        result_scalar: usize,
        read: IntegerRead,
    ) -> Result<usize, LowerError> {
        let base_dimensions = self.node(base).value_type().dimensions();
        let result_coordinates = row_major_coordinates(result_dimensions, result_scalar)
            .ok_or_else(|| {
                LowerError::contract(
                    "indexed result scalar is outside its checked shape",
                    self.node(base).provenance().span(),
                )
            })?;
        let mut result_axis = 0usize;
        let mut base_coordinates = Vec::with_capacity(base_dimensions.len());
        for (axis, &extent) in base_dimensions.iter().enumerate() {
            match subscripts.get(axis) {
                Some(dae::SubscriptView::Index {
                    expression,
                    provenance,
                }) => {
                    let index = self.integer_as(expression, 0, read)?;
                    base_coordinates.push(checked_index(index, extent, provenance.span())?);
                }
                Some(dae::SubscriptView::Whole { .. }) | None => {
                    base_coordinates.push(result_coordinates[result_axis]);
                    result_axis += 1;
                }
                Some(dae::SubscriptView::Slice {
                    expression,
                    provenance,
                }) => {
                    let (slice_scalar, end) = self.slice_scalar(
                        expression,
                        &result_coordinates,
                        result_axis,
                        provenance.span(),
                    )?;
                    let index = self.integer_as(expression, slice_scalar, read)?;
                    base_coordinates.push(checked_index(index, extent, provenance.span())?);
                    result_axis = end;
                }
            }
        }
        flatten_coordinates(base_dimensions, &base_coordinates).ok_or_else(|| {
            LowerError::contract(
                "indexed scalar projection is outside its base shape",
                self.node(base).provenance().span(),
            )
        })
    }

    pub(super) fn array_update_value_scalar(
        &self,
        base: dae::ExprId<'dae>,
        subscripts: dae::SubscriptsView<'dae>,
        value_dimensions: &[u32],
        base_scalar: usize,
    ) -> Result<Option<usize>, LowerError> {
        let base_node = self.node(base);
        let base_dimensions = base_node.value_type().dimensions();
        let base_coordinates =
            row_major_coordinates(base_dimensions, base_scalar).ok_or_else(|| {
                LowerError::contract(
                    "array update scalar is outside its checked base shape",
                    base_node.provenance().span(),
                )
            })?;
        let mut value_coordinates = Vec::with_capacity(value_dimensions.len());
        for (axis, (&extent, &coordinate)) in
            base_dimensions.iter().zip(&base_coordinates).enumerate()
        {
            let Some(axis_coordinates) =
                self.array_update_axis_coordinates(subscripts.get(axis), extent, coordinate)?
            else {
                return Ok(None);
            };
            value_coordinates.extend(axis_coordinates);
        }
        flatten_coordinates(value_dimensions, &value_coordinates)
            .map(Some)
            .ok_or_else(|| {
                LowerError::contract(
                    "array update selection does not match its checked value shape",
                    base_node.provenance().span(),
                )
            })
    }

    /// Select the operand scalar owned by one checked promoted concatenation.
    ///
    /// The DAE constructor has already proved common promoted rank, agreement
    /// of every non-concatenated extent, and the summed result extent. This is
    /// therefore projection, not a second validator: it maps the row-major
    /// result coordinate back through the unique operand interval on `axis`.
    pub(super) fn promoted_concatenation_scalar(
        &self,
        arguments: dae::ExpressionOperands<'dae>,
        axis: usize,
        result_dimensions: &[u32],
        result_scalar: usize,
    ) -> Result<(dae::ExprId<'dae>, usize), LowerError> {
        let mut coordinates = row_major_coordinates(result_dimensions, result_scalar)
            .expect("checked result scalar belongs to its concatenation shape");
        let selected = coordinates[axis];
        let mut offset = 0_u32;
        for argument in arguments.iter() {
            let dimensions = self.node(argument).value_type().dimensions();
            let extent = dimensions.get(axis).copied().unwrap_or(1);
            let end = offset
                .checked_add(extent)
                .expect("checked concatenation extent remains in the u32 domain");
            if selected < end {
                coordinates[axis] = selected - offset;
                let scalar = flatten_coordinates(dimensions, &coordinates[..dimensions.len()])
                    .expect("checked promoted coordinate belongs to its operand shape");
                return Ok((argument, scalar));
            }
            offset = end;
        }
        unreachable!("checked concatenation result is covered by its operands")
    }

    /// Map one row-major transpose result scalar to its compact operand scalar.
    /// The checked constructor proves rank at least two and swaps no axes after
    /// the first pair.
    pub(super) fn transpose_scalar(
        &self,
        operand: dae::ExprId<'dae>,
        result_scalar: usize,
    ) -> usize {
        let operand_dimensions = self.node(operand).value_type().dimensions();
        let mut result_dimensions = operand_dimensions.to_vec();
        result_dimensions.swap(0, 1);
        let mut coordinates = row_major_coordinates(&result_dimensions, result_scalar)
            .expect("checked transpose scalar belongs to its result shape");
        coordinates.swap(0, 1);
        flatten_coordinates(operand_dimensions, &coordinates)
            .expect("transposed coordinate belongs to its checked operand shape")
    }

    fn array_update_axis_coordinates(
        &self,
        subscript: Option<dae::SubscriptView<'dae>>,
        extent: u32,
        coordinate: u32,
    ) -> Result<Option<Vec<u32>>, LowerError> {
        match subscript {
            Some(dae::SubscriptView::Index {
                expression,
                provenance,
            }) => {
                let index = checked_index(self.integer(expression, 0)?, extent, provenance.span())?;
                Ok((coordinate == index).then(Vec::new))
            }
            Some(dae::SubscriptView::Whole { .. }) | None => Ok(Some(vec![coordinate])),
            Some(dae::SubscriptView::Slice {
                expression,
                provenance,
            }) => {
                let slice_scalar = self.array_update_slice_scalar(
                    expression,
                    extent,
                    coordinate,
                    provenance.span(),
                )?;
                let Some(slice_scalar) = slice_scalar else {
                    return Ok(None);
                };
                row_major_coordinates(
                    self.node(expression).value_type().dimensions(),
                    slice_scalar,
                )
                .map(Some)
                .ok_or_else(|| {
                    LowerError::contract(
                        "array update slice scalar is outside its checked shape",
                        provenance.span(),
                    )
                })
            }
        }
    }

    fn array_update_slice_scalar(
        &self,
        expression: dae::ExprId<'dae>,
        extent: u32,
        coordinate: u32,
        span: Span,
    ) -> Result<Option<usize>, LowerError> {
        for slice_scalar in 0..scalar_count(self.view, expression) {
            let index = checked_index(self.integer(expression, slice_scalar)?, extent, span)?;
            if index == coordinate {
                return Ok(Some(slice_scalar));
            }
        }
        Ok(None)
    }

    fn slice_scalar(
        &self,
        expression: dae::ExprId<'dae>,
        result_coordinates: &[u32],
        result_axis: usize,
        span: Span,
    ) -> Result<(usize, usize), LowerError> {
        let slice_dimensions = self.node(expression).value_type().dimensions();
        let end = result_axis
            .checked_add(slice_dimensions.len())
            .ok_or_else(|| LowerError::contract("slice rank overflow", span))?;
        let slice_coordinates = result_coordinates
            .get(result_axis..end)
            .ok_or_else(|| LowerError::contract("slice coordinates exceed result rank", span))?;
        let scalar = flatten_coordinates(slice_dimensions, slice_coordinates).ok_or_else(|| {
            LowerError::contract("slice scalar projection is outside its shape", span)
        })?;
        Ok((scalar, end))
    }

    /// Probe the declared value of an affine derivative coefficient.
    ///
    /// This reads every parameter's declared binding, including a tunable one
    /// a simulation may override, so the result proves a property of the model
    /// as written. Lowering uses it only to reject a coefficient that is
    /// declared zero; the coefficient itself stays symbolic and is evaluated
    /// from the runtime parameter vector.
    pub(super) fn integer(
        &self,
        expression: dae::ExprId<'dae>,
        scalar: usize,
    ) -> Result<i64, LowerError> {
        self.integer_as(expression, scalar, IntegerRead::Probe)
    }

    fn integer_as(
        &self,
        expression: dae::ExprId<'dae>,
        scalar: usize,
        read: IntegerRead,
    ) -> Result<i64, LowerError> {
        let node = self.node(expression);
        let span = node.provenance().span();
        match node.operation() {
            dae::ExpressionOperation::Literal(
                dae::DaeLiteral::Integer(value) | dae::DaeLiteral::Enumeration(value),
            ) => Ok(*value),
            dae::ExpressionOperation::Range(range) => {
                let offset = i64::try_from(scalar)
                    .map_err(|_| LowerError::contract("integer scalar overflow", span))?;
                range
                    .start()
                    .value()
                    .checked_add(
                        range
                            .effective_step()
                            .checked_mul(offset)
                            .ok_or_else(|| LowerError::contract("integer overflow", span))?,
                    )
                    .ok_or_else(|| LowerError::contract("integer overflow", span))
            }
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Binder(binder)) => {
                domain_point_integer(
                    binder.domain(),
                    binder.ordinal() as usize,
                    &self.domain_points,
                )
                .map_err(|error| match error {
                    DomainPointError::InactiveDomain => LowerError::non_computable(
                        "binder-valued subscript has no active domain",
                        span,
                    ),
                    DomainPointError::InvalidOrdinal => {
                        LowerError::contract("binder ordinal is out of range", span)
                    }
                })
            }
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Parameter(parameter)) => {
                self.parameter_integer(parameter, scalar, read, span)
            }
            dae::ExpressionOperation::Unary { operator, operand } => {
                let value = self.integer_as(operand, scalar, read)?;
                match operator {
                    dae::UnaryOperator::Plus => Ok(value),
                    dae::UnaryOperator::Negate => value
                        .checked_neg()
                        .ok_or_else(|| LowerError::contract("integer overflow", span)),
                    dae::UnaryOperator::Not => Err(LowerError::non_computable(
                        "Boolean negation is not an integer subscript",
                        span,
                    )),
                }
            }
            dae::ExpressionOperation::Binary { operator, lhs, rhs } => {
                self.check_scalar_binary_projection(operator, lhs, rhs, span)?;
                integer_binary(
                    operator,
                    self.integer_as(lhs, scalar, read)?,
                    self.integer_as(rhs, scalar, read)?,
                    span,
                )
            }
            dae::ExpressionOperation::Array(elements) => {
                let first = elements.get(0).expect("checked array is nonempty");
                let count = scalar_count(self.view, first);
                self.integer_as(
                    elements
                        .get(scalar / count)
                        .expect("checked integer scalar selects an array element"),
                    scalar % count,
                    read,
                )
            }
            dae::ExpressionOperation::Comprehension { domain, body } => {
                self.comprehension_integer(domain, body, scalar, read)
            }
            dae::ExpressionOperation::Builtin { builtin, arguments } => {
                self.integer_quotient(builtin, arguments, scalar, read, span)
            }
            dae::ExpressionOperation::Index { base, subscripts } => {
                let selected = self.indexed_base_scalar_as(
                    base,
                    subscripts,
                    node.value_type().dimensions(),
                    scalar,
                    read,
                )?;
                self.integer_as(base, selected, read)
            }
            _ => Err(LowerError::non_computable(
                "array subscript is not compile-time computable",
                span,
            )),
        }
    }

    /// `div`, `mod` and `rem` of selected Integers, through the one exact
    /// definition. A zero divisor or an unrepresentable quotient is not
    /// computable here, so the index stays a runtime read and keeps its
    /// runtime diagnostic.
    fn integer_quotient(
        &self,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'dae>,
        scalar: usize,
        read: IntegerRead,
        span: Span,
    ) -> Result<i64, LowerError> {
        // The reason the index lowering falls back to a runtime read on.
        let runtime =
            || LowerError::non_computable("array subscript is not compile-time computable", span);
        let (Some(operator), Some([lhs, rhs])) = (
            crate::layout::exact_quotient_operator(builtin),
            arguments.binary(),
        ) else {
            return Err(runtime());
        };
        let lhs = self.integer_as(lhs, scalar, read)?;
        let rhs = self.integer_as(rhs, scalar, read)?;
        operator.exact_integer(lhs, rhs).ok_or_else(runtime)
    }

    /// A parameter's integer value through its declared binding. A runtime
    /// selection cannot read a tunable parameter that way: its binding is only
    /// the start value a setter may replace.
    fn parameter_integer(
        &self,
        parameter: dae::ParameterId<'dae>,
        scalar: usize,
        read: IntegerRead,
        span: Span,
    ) -> Result<i64, LowerError> {
        let variable = self
            .view
            .variable(parameter.into())
            .expect("checked parameter coordinate resolves");
        if read == IntegerRead::Selection && variable.is_tunable() {
            return Err(LowerError::non_computable(
                "array subscript is not compile-time computable",
                span,
            ));
        }
        let binding = variable.binding().ok_or_else(|| {
            LowerError::non_computable(
                "runtime parameter cannot select a static array subscript",
                span,
            )
        })?;
        self.integer_as(binding, scalar, read)
    }

    /// A scalar projection cannot evaluate a contraction or matrix power by
    /// selecting operand leaves; typed tensor lowering owns those operations.
    pub(super) fn check_scalar_binary_projection(
        &self,
        operator: dae::BinaryOperator,
        lhs: dae::ExprId<'dae>,
        rhs: dae::ExprId<'dae>,
        span: Span,
    ) -> Result<(), LowerError> {
        let lhs_scalar = self.node(lhs).value_type().is_scalar();
        let shape_owned = match operator {
            dae::BinaryOperator::Multiply => {
                !lhs_scalar && !self.node(rhs).value_type().is_scalar()
            }
            dae::BinaryOperator::Power => !lhs_scalar,
            _ => false,
        };
        if shape_owned {
            return Err(LowerError::non_computable(
                "a scalar constant probe cannot evaluate a contraction or matrix power",
                span,
            ));
        }
        Ok(())
    }

    fn comprehension_integer(
        &self,
        domain: dae::DomainId<'dae>,
        body: dae::ExprId<'dae>,
        scalar: usize,
        read: IntegerRead,
    ) -> Result<i64, LowerError> {
        let span = self.node(body).provenance().span();
        let count = scalar_count(self.view, body);
        if count == 0 {
            return Err(LowerError::contract(
                "integer comprehension body is empty",
                span,
            ));
        }
        let values = self
            .view
            .domain(domain)
            .ok_or_else(|| {
                LowerError::contract("comprehension domain identity does not resolve", span)
            })?
            .structured()
            .index_tuple_at(scalar / count)
            .map_err(|error| LowerError::contract(error.to_string(), span))?
            .ok_or_else(|| {
                LowerError::contract("integer comprehension scalar is outside its shape", span)
            })?;
        let mut nested = self.clone();
        nested.domain_points.push((domain, values));
        nested.integer_as(body, scalar % count, read)
    }

    pub(in crate::lower) fn node(
        &self,
        expression: dae::ExprId<'dae>,
    ) -> dae::ExpressionView<'dae> {
        self.view
            .expression(expression)
            .expect("branded expression resolves in its DAE")
    }
}

/// Whether an integer read selects at run time or probes the model as written.
#[derive(Clone, Copy, PartialEq, Eq)]
enum IntegerRead {
    /// A runtime element selection: a tunable parameter's value is unknown.
    Selection,
    /// A declared-value probe: every parameter reads its declared binding.
    Probe,
}
