mod matrix_layout;
pub use matrix_layout::{
    DiagonalProduct, InputMatrix, MatrixLayout, MatrixLayoutError, MatrixStorage, ProductCell,
    RegisterMatrix, SparseProduct,
};
mod affine_layout;
pub use affine_layout::{AffineFamily, AffineLoop, combined_index_terms};
mod dispatch_geometry;
mod matrix_inputs;
pub use matrix_inputs::MatrixInputView;
mod matrix_pullback;
pub use matrix_pullback::{AdjointMatrixProduct, DirectMatrixPullback, MatrixPullbackLayout};
mod ordinal_image;
pub use ordinal_image::AffineOutputOrdinalImage;
mod source_view;
mod wire;

pub use dispatch_geometry::{
    DispatchBounds, NativeDispatchEntry, NativeDispatchError, NativeDispatchFamily,
    NativeDispatchGeometry,
};

pub(crate) use source_view::advance_compute_output_cursor;
pub use source_view::{ComputeOutputImage, ComputeOutputPlacement, ComputeSourceView};

use super::*;

#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub enum TensorElementType {
    #[default]
    Real64,
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub enum TensorLayout {
    #[default]
    RowMajorDense,
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub enum ScalarFallback {
    #[default]
    Exact,
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct TensorNodeMetadata {
    pub element_type: TensorElementType,
    pub layout: TensorLayout,
    pub scalar_fallback: ScalarFallback,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct AffineStencilIndexStrideTerm {
    pub dimension: usize,
    pub stride: isize,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AffineStencilConstStrideTerm {
    pub dimension: usize,
    pub stride: f64,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct AffineStencilLoadStride {
    pub op_position: usize,
    pub terms: Vec<AffineStencilIndexStrideTerm>,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AffineStencilConstStride {
    pub op_position: usize,
    pub terms: Vec<AffineStencilConstStrideTerm>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct TensorOutputMap {
    pub start: usize,
    pub strides: Vec<AffineStencilIndexStrideTerm>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum TensorOutputMapError {
    Dimension {
        output_dimension: usize,
        domain_rank: usize,
    },
    StructuredIndexDomain {
        error: StructuredIndexDomainError,
    },
    NegativeIndex {
        value: isize,
    },
    OutputIndexOverflow,
}

fn domain_error(error: rumoca_core::StructuredIndexDomainError) -> TensorOutputMapError {
    TensorOutputMapError::StructuredIndexDomain { error }
}

impl TensorOutputMap {
    pub fn dense_contiguous(
        start: usize,
        domain: &StructuredIndexDomain,
    ) -> Result<Self, TensorOutputMapError> {
        Ok(Self {
            start,
            strides: dense_domain_output_strides(domain)?,
        })
    }

    /// The consecutive output rows in domain order for a canonical dense map.
    pub fn dense_ordered_range(
        &self,
        domain: &StructuredIndexDomain,
    ) -> Result<Option<std::ops::Range<usize>>, TensorOutputMapError> {
        if *self != Self::dense_contiguous(self.start, domain)? {
            return Ok(None);
        }
        let count = domain
            .scalar_count()
            .map_err(|error| TensorOutputMapError::StructuredIndexDomain { error })?;
        let end = self
            .start
            .checked_add(count)
            .ok_or(TensorOutputMapError::OutputIndexOverflow)?;
        Ok(Some(self.start..end))
    }

    /// The affine map whose row-major enumeration of `domain` writes exactly
    /// `outputs`, in order, or `None` when no affine map does. Each stride is
    /// read from the point one step along its binder and the candidate is then
    /// checked against every point, so a strided sub-range of an array (the
    /// interior of a grid) keeps one compact owner.
    pub fn from_outputs(
        domain: &StructuredIndexDomain,
        outputs: &[usize],
    ) -> Result<Option<Self>, TensorOutputMapError> {
        let extents = domain
            .extents()
            .map_err(|error| TensorOutputMapError::StructuredIndexDomain { error })?;
        let point_count = extents
            .iter()
            .try_fold(1usize, |count, extent| count.checked_mul(*extent))
            .ok_or(TensorOutputMapError::OutputIndexOverflow)?;
        let Some(&start) = outputs.first() else {
            return Ok(None);
        };
        if point_count != outputs.len() {
            return Ok(None);
        }
        let mut strides = Vec::new();
        let mut later_count = 1usize;
        for (dimension, extent) in extents.iter().copied().enumerate().rev() {
            if extent > 1 {
                let stride = output_delta(start, outputs[later_count])?;
                strides.extend(
                    (stride != 0).then_some(AffineStencilIndexStrideTerm { dimension, stride }),
                );
            }
            later_count = later_count
                .checked_mul(extent)
                .ok_or(TensorOutputMapError::OutputIndexOverflow)?;
        }
        // Ascending dimension order, as affine load strides are recorded.
        strides.reverse();
        let map = Self { start, strides };
        Ok((map.output_indices(domain)? == outputs).then_some(map))
    }

    pub fn output_indices(
        &self,
        domain: &StructuredIndexDomain,
    ) -> Result<Vec<usize>, TensorOutputMapError> {
        let index_tuples = domain
            .index_tuples()
            .map_err(|error| TensorOutputMapError::StructuredIndexDomain { error })?;
        let Some(base_tuple) = index_tuples.first().cloned() else {
            return Ok(Vec::new());
        };
        index_tuples
            .iter()
            .map(|index_tuple| self.output_index(domain, &base_tuple, index_tuple))
            .collect()
    }

    pub fn output_count(
        &self,
        domain: &StructuredIndexDomain,
    ) -> Result<usize, TensorOutputMapError> {
        Ok(self.output_span(domain)?.end)
    }

    /// Enclosing storage span of the affine image, including any stride gaps.
    pub(crate) fn output_span(
        &self,
        domain: &StructuredIndexDomain,
    ) -> Result<std::ops::Range<usize>, TensorOutputMapError> {
        let extents = domain.extents().map_err(domain_error)?;
        if extents.contains(&0) {
            return Ok(0..0);
        }
        let (minimum, maximum) = self.output_bounds(&extents, domain.binders.len())?;
        if minimum < 0 {
            let value =
                isize::try_from(minimum).map_err(|_| TensorOutputMapError::OutputIndexOverflow)?;
            return Err(TensorOutputMapError::NegativeIndex { value });
        }
        let max_index =
            usize::try_from(maximum).map_err(|_| TensorOutputMapError::OutputIndexOverflow)?;
        let end = max_index
            .checked_add(1)
            .ok_or(TensorOutputMapError::OutputIndexOverflow)?;
        let start =
            usize::try_from(minimum).map_err(|_| TensorOutputMapError::OutputIndexOverflow)?;
        Ok(start..end)
    }

    fn output_bounds(
        &self,
        extents: &[usize],
        domain_rank: usize,
    ) -> Result<(i128, i128), TensorOutputMapError> {
        let strides = aggregate_affine_index_strides(&self.strides, domain_rank)?;
        affine_index_bounds(self.start, &strides, extents)
            .ok_or(TensorOutputMapError::OutputIndexOverflow)
    }

    fn output_index(
        &self,
        domain: &StructuredIndexDomain,
        base_tuple: &[i64],
        index_tuple: &[i64],
    ) -> Result<usize, TensorOutputMapError> {
        let mut value =
            i128::try_from(self.start).map_err(|_| TensorOutputMapError::OutputIndexOverflow)?;
        let dimension_strides =
            aggregate_affine_index_strides(&self.strides, domain.binders.len())?;
        for (dimension, stride) in dimension_strides.into_iter().enumerate() {
            let delta = output_ordinal_delta(dimension, domain, base_tuple, index_tuple);
            let offset = delta
                .checked_mul(stride)
                .ok_or(TensorOutputMapError::OutputIndexOverflow)?;
            value = value
                .checked_add(offset)
                .ok_or(TensorOutputMapError::OutputIndexOverflow)?;
        }
        if value < 0 {
            let value =
                isize::try_from(value).map_err(|_| TensorOutputMapError::OutputIndexOverflow)?;
            return Err(TensorOutputMapError::NegativeIndex { value });
        }
        usize::try_from(value).map_err(|_| TensorOutputMapError::OutputIndexOverflow)
    }
}

fn output_delta(from: usize, to: usize) -> Result<isize, TensorOutputMapError> {
    let delta = i128::try_from(to).map_err(|_| TensorOutputMapError::OutputIndexOverflow)?
        - i128::try_from(from).map_err(|_| TensorOutputMapError::OutputIndexOverflow)?;
    isize::try_from(delta).map_err(|_| TensorOutputMapError::OutputIndexOverflow)
}

fn aggregate_affine_index_strides(
    terms: &[AffineStencilIndexStrideTerm],
    domain_rank: usize,
) -> Result<Vec<i128>, TensorOutputMapError> {
    let mut dimension_strides = vec![0i128; domain_rank];
    for term in terms {
        let Some(stride) = dimension_strides.get_mut(term.dimension) else {
            return Err(TensorOutputMapError::Dimension {
                output_dimension: term.dimension,
                domain_rank,
            });
        };
        *stride = stride
            .checked_add(term.stride as i128)
            .ok_or(TensorOutputMapError::OutputIndexOverflow)?;
    }
    Ok(dimension_strides)
}

fn dense_domain_output_strides(
    domain: &StructuredIndexDomain,
) -> Result<Vec<AffineStencilIndexStrideTerm>, TensorOutputMapError> {
    if domain.scalar_count().map_err(domain_error)? == 0 {
        return Ok(Vec::new());
    }
    let mut later_count = 1usize;
    let mut terms = Vec::new();
    for (dimension, binder) in domain.binders.iter().enumerate().rev() {
        let value_count =
            binder_value_count(binder).ok_or(TensorOutputMapError::OutputIndexOverflow)?;
        if value_count > 1 {
            terms.push(AffineStencilIndexStrideTerm {
                dimension,
                stride: isize::try_from(later_count)
                    .map_err(|_| TensorOutputMapError::OutputIndexOverflow)?,
            });
        }
        later_count = later_count
            .checked_mul(value_count)
            .ok_or(TensorOutputMapError::OutputIndexOverflow)?;
    }
    terms.reverse();
    Ok(terms)
}

fn output_ordinal_delta(
    dimension: usize,
    domain: &StructuredIndexDomain,
    base_tuple: &[i64],
    index_tuple: &[i64],
) -> i128 {
    let step = i128::from(domain.binders[dimension].step);
    (i128::from(index_tuple[dimension]) - i128::from(base_tuple[dimension])) / step
}

fn binder_value_count(binder: &rumoca_core::StructuredIndexBinder) -> Option<usize> {
    if binder.step == 0 {
        return Some(0);
    }
    if binder.step > 0 {
        if binder.lower > binder.upper {
            return Some(0);
        }
        usize::try_from(
            ((i128::from(binder.upper) - i128::from(binder.lower)) / i128::from(binder.step)) + 1,
        )
        .ok()
    } else {
        if binder.lower < binder.upper {
            return Some(0);
        }
        usize::try_from(
            ((i128::from(binder.lower) - i128::from(binder.upper)) / -i128::from(binder.step)) + 1,
        )
        .ok()
    }
}

/// A single tensor-level compute node.
#[derive(Clone, Debug)]
pub enum ComputeNode {
    /// Existing scalar op rows — all current behavior lives here.
    ScalarPrograms(ScalarProgramBlock),

    /// Dense matrix multiply: C (m×n) = A (m×k) * B (k×n).
    ///
    /// `lhs_ops` evaluates to m*k values (regs `lhs_start..lhs_start+m*k`, row-major).
    /// `rhs_ops` evaluates to k*n values (regs `rhs_start..rhs_start+k*n`, row-major).
    /// Writes m*n consecutive output values (one per output slot).
    MatMul {
        lhs_ops: Vec<LinearOp>,
        lhs_start: Reg,
        rhs_ops: Vec<LinearOp>,
        rhs_start: Reg,
        m: usize,
        k: usize,
        n: usize,
        /// Sparsity of the lhs (A) operand.  `Dense` unless the lowering phase
        /// can statically prove a sparser structure.
        lhs_pattern: StructuralPattern,
        /// Sparsity of the rhs (B) operand.  `Dense` unless statically known.
        rhs_pattern: StructuralPattern,
        metadata: TensorNodeMetadata,
        span: Span,
    },

    /// Dense linear solve: A (n×n) * x = b, writes n consecutive output values.
    ///
    /// `setup_ops` evaluates to n*n + n values:
    ///   regs `matrix_start..matrix_start+n*n` = A (row-major)
    ///   regs `rhs_start..rhs_start+n` = b
    /// `next_reg` is the first free register after setup (used for scalarization).
    LinSolve {
        setup_ops: Vec<LinearOp>,
        matrix_start: Reg,
        rhs_start: Reg,
        n: usize,
        next_reg: Reg,
        /// Constructor-derived structural pattern of the square coefficient
        /// matrix. Runtime values never redefine this relation.
        matrix_pattern: StructuralPattern,
        metadata: TensorNodeMetadata,
        span: Span,
    },

    /// Elementwise tensor map over a compact index domain.
    ///
    /// Expands to one scalar row per domain point by cloning `base_ops` and
    /// applying affine register-independent strides to loads and constants.
    Map {
        domain: StructuredIndexDomain,
        output_map: TensorOutputMap,
        base_ops: Vec<LinearOp>,
        load_strides: Vec<AffineStencilLoadStride>,
        const_strides: Vec<AffineStencilConstStride>,
        metadata: TensorNodeMetadata,
        span: Span,
    },

    /// Consecutive scalar rows whose load indices advance affinely over a compact domain.
    ///
    /// Expands to one scalar row per compact domain point by cloning `base_ops`
    /// and applying each load/constant stride term to the corresponding domain
    /// coordinate offset.
    AffineStencil {
        domain: StructuredIndexDomain,
        output_map: TensorOutputMap,
        base_ops: Vec<LinearOp>,
        load_strides: Vec<AffineStencilLoadStride>,
        const_strides: Vec<AffineStencilConstStride>,
        metadata: TensorNodeMetadata,
        span: Span,
    },
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct ComputeNodeCounts {
    pub scalar_programs: usize,
    pub matmul: usize,
    pub linsolve: usize,
    pub map: usize,
    pub affine_stencil: usize,
}

impl ComputeNodeCounts {
    pub fn tensor_nodes(self) -> usize {
        self.matmul + self.linsolve + self.map + self.affine_stencil
    }

    pub fn add_assign(&mut self, rhs: Self) {
        self.scalar_programs += rhs.scalar_programs;
        self.matmul += rhs.matmul;
        self.linsolve += rhs.linsolve;
        self.map += rhs.map;
        self.affine_stencil += rhs.affine_stencil;
    }
}

/// A sequence of compute nodes in a `SolveProblem`.
///
/// Serializes as `{"nodes": [...]}` where each node is a tagged enum variant
/// (`ScalarPrograms`, `MatMul`, `LinSolve`, `AffineStencil`). Tensor structure is preserved through
/// the serde round-trip so backends can choose scalar fallback or native tensor ops.
#[derive(Clone, Debug, Default)]
pub struct ComputeBlock {
    pub nodes: Vec<ComputeNode>,
}

impl ComputeBlock {
    /// Wrap a `ScalarProgramBlock` in a single `ScalarPrograms` node.
    pub fn from_scalar_program_block(block: ScalarProgramBlock) -> Self {
        if block.is_empty() {
            Self { nodes: vec![] }
        } else {
            Self {
                nodes: vec![ComputeNode::ScalarPrograms(block)],
            }
        }
    }

    /// Total output slot count across all nodes.
    pub fn len(&self) -> Result<usize, SolveProblemShapeContractError> {
        self.output_count("ComputeBlock::len")
    }

    pub fn output_count(
        &self,
        context: &'static str,
    ) -> Result<usize, SolveProblemShapeContractError> {
        let mut output_cursor = 0;
        for (node_index, node) in self.nodes.iter().enumerate() {
            output_cursor =
                advance_compute_output_cursor(context, node_index, node, output_cursor)?;
        }
        Ok(output_cursor)
    }

    /// Materialized sorted output image; compact consumers use the borrowed source view.
    pub fn produced_output_indices(
        &self,
        context: &'static str,
    ) -> Result<Vec<usize>, SolveProblemShapeContractError> {
        let source = self.checked_source_view(context)?;
        let mut outputs = BTreeSet::new();
        let result = source.visit_output_placements(|placement| {
            match placement.append_indices(&mut outputs, context) {
                Ok(()) => std::ops::ControlFlow::Continue(()),
                Err(error) => std::ops::ControlFlow::Break(error),
            }
        })?;
        if let std::ops::ControlFlow::Break(error) = result {
            return Err(error);
        }
        Ok(outputs.into_iter().collect())
    }

    pub fn is_empty(&self) -> bool {
        self.nodes.iter().all(|node| match node {
            ComputeNode::ScalarPrograms(block) => block.is_empty(),
            ComputeNode::Map { domain, .. } | ComputeNode::AffineStencil { domain, .. } => {
                domain.scalar_count().is_ok_and(|count| count == 0)
            }
            ComputeNode::MatMul { m, n, .. } => *m == 0 || *n == 0,
            ComputeNode::LinSolve { n, .. } => *n == 0,
        })
    }

    pub fn compute_node_counts(&self) -> ComputeNodeCounts {
        let mut counts = ComputeNodeCounts::default();
        for node in &self.nodes {
            match node {
                ComputeNode::ScalarPrograms(_) => counts.scalar_programs += 1,
                ComputeNode::MatMul { .. } => counts.matmul += 1,
                ComputeNode::LinSolve { .. } => counts.linsolve += 1,
                ComputeNode::Map { .. } => counts.map += 1,
                ComputeNode::AffineStencil { .. } => counts.affine_stencil += 1,
            }
        }
        counts
    }

    pub fn uses_linear_solve_component(&self) -> bool {
        self.nodes.iter().any(|node| match node {
            ComputeNode::ScalarPrograms(block) => block.uses_linear_solve_component(),
            ComputeNode::LinSolve { .. } => true,
            ComputeNode::Map { base_ops, .. } | ComputeNode::AffineStencil { base_ops, .. } => {
                linear_ops_use_linear_solve_component(base_ops)
            }
            ComputeNode::MatMul { .. } => false,
        })
    }

    pub fn tensor_node_count(&self) -> usize {
        self.compute_node_counts().tensor_nodes()
    }

    pub fn validate_shape_contract(
        &self,
        context: impl Into<String>,
    ) -> Result<(), SolveProblemShapeContractError> {
        let context = context.into();
        for (index, node) in self.nodes.iter().enumerate() {
            node.validate_shape_contract(&context, index)?;
        }
        Ok(())
    }
}

fn affine_placement<'source>(
    context: &'static str,
    node_index: usize,
    cursor: usize,
    domain: &'source StructuredIndexDomain,
    output_map: &'source TensorOutputMap,
    kind: &'static str,
    span: Span,
) -> Result<(ComputeOutputImage<'source>, usize), SolveProblemShapeContractError> {
    let count = output_map
        .output_count(domain)
        .map_err(|error| tensor_output_map_error(context, node_index, kind, error, span))?;
    let invocations = validate_tensor_domain(context, node_index, kind, domain, span)?;
    Ok((
        ComputeOutputImage::Affine {
            domain,
            output_map,
            invocations,
            kind,
            span,
        },
        cursor.max(count),
    ))
}

struct TensorOutputContext {
    context: &'static str,
    node_index: usize,
    kind: &'static str,
    span: Span,
}

fn append_tensor_output_indices(
    outputs: &mut BTreeSet<usize>,
    output_map: &TensorOutputMap,
    domain: &StructuredIndexDomain,
    context: TensorOutputContext,
) -> Result<(), SolveProblemShapeContractError> {
    let indices = output_map.output_indices(domain).map_err(|error| {
        tensor_output_map_error(
            context.context,
            context.node_index,
            context.kind,
            error,
            context.span,
        )
    })?;
    outputs.extend(indices);
    Ok(())
}

fn tensor_output_map_error(
    context: &str,
    node_index: usize,
    dimension: &'static str,
    error: TensorOutputMapError,
    span: Span,
) -> SolveProblemShapeContractError {
    match error {
        TensorOutputMapError::Dimension {
            output_dimension,
            domain_rank,
        } => SolveProblemShapeContractError::TensorOutputMapDimension {
            context: context.to_string(),
            node_index,
            dimension,
            output_dimension,
            domain_rank,
            span,
        },
        TensorOutputMapError::StructuredIndexDomain { error } => {
            SolveProblemShapeContractError::StructuredIndexDomain {
                context: context.to_string(),
                node_index,
                dimension,
                error,
                span,
            }
        }
        TensorOutputMapError::NegativeIndex { value } => {
            SolveProblemShapeContractError::TensorOutputMapNegativeIndex {
                context: context.to_string(),
                node_index,
                dimension,
                value,
                span,
            }
        }
        TensorOutputMapError::OutputIndexOverflow => {
            output_index_overflow(context, node_index, Some(span))
        }
    }
}

pub(super) fn output_index_overflow(
    context: impl Into<String>,
    node_index: usize,
    span: Option<Span>,
) -> SolveProblemShapeContractError {
    SolveProblemShapeContractError::OutputIndexOverflow {
        context: context.into(),
        node_index,
        span,
    }
}

/// Re-establish that every omitted matrix cell is identically zero in the
/// exact ordered setup program. Full is conservative and needs no scan.
/// For sparse claims, literal zero definitions survive only intervening
/// writes to other register ranges. All destination ranges come from the
/// canonical register-write grammar.
/// This is intentionally conservative: no runtime value proves sparsity.
fn validate_matrix_pattern<'a>(
    rows: usize,
    columns: usize,
    start: Reg,
    ops: impl Iterator<Item = &'a LinearOp>,
    pattern: &StructuralPattern,
    context: &str,
    node_index: usize,
    span: Span,
) -> Result<(), SolveProblemShapeContractError> {
    let refusal = || SolveProblemShapeContractError::ContinuousRefreshOwner {
        detail: format!(
            "{context}: tensor node {node_index} at {span:?} has a sparse pattern not proved by its operand program"
        ),
    };
    if usize::try_from(pattern.rows()).ok() != Some(rows)
        || usize::try_from(pattern.columns()).ok() != Some(columns)
    {
        return Err(refusal());
    }
    if matches!(pattern.view(), StructuralPatternView::Full) {
        return Ok(());
    }
    let count = rows.checked_mul(columns).ok_or_else(refusal)?;
    // The following representations have exact nonzero cardinality. The
    // affine and stacked upper bounds are not exact; they cannot establish
    // omitted cells through a cardinality comparison.
    if matches!(
        pattern.view(),
        StructuralPatternView::Affine { .. } | StructuralPatternView::Stacked { .. }
    ) {
        return Err(refusal());
    }
    let omitted = count
        .checked_sub(pattern.nonzero_upper_bound().ok_or_else(refusal)?)
        .ok_or_else(refusal)?;
    // Count only exact final zero definitions within this operand. This does
    // not construct a dense bitmap proportional to an untrusted matrix size.
    let zeros = crate::structural_pattern::final_exact_zero_registers(ops);
    let proved = zeros
        .into_iter()
        .filter(|&reg| {
            let Some(offset) = reg.checked_sub(start).map(|v| v as usize) else {
                return false;
            };
            offset < count
                && !pattern.contains((offset / columns) as u32, (offset % columns) as u32)
        })
        .count();
    if proved == omitted {
        Ok(())
    } else {
        Err(refusal())
    }
}

impl ComputeNode {
    pub fn validate_shape_contract(
        &self,
        context: &str,
        node_index: usize,
    ) -> Result<(), SolveProblemShapeContractError> {
        match self {
            ComputeNode::ScalarPrograms(_) => {}
            ComputeNode::MatMul {
                m,
                k,
                n,
                span,
                lhs_ops,
                rhs_ops,
                lhs_start,
                rhs_start,
                lhs_pattern,
                rhs_pattern,
                ..
            } => {
                if *m == 0 || *k == 0 || *n == 0 {
                    return Err(SolveProblemShapeContractError::ZeroTensorDimension {
                        context: context.to_string(),
                        node_index,
                        dimension: "MatMul",
                        span: *span,
                    });
                }
                validate_matrix_pattern(
                    *m,
                    *k,
                    *lhs_start,
                    lhs_ops.iter().chain(rhs_ops),
                    lhs_pattern,
                    context,
                    node_index,
                    *span,
                )?;
                validate_matrix_pattern(
                    *k,
                    *n,
                    *rhs_start,
                    lhs_ops.iter().chain(rhs_ops),
                    rhs_pattern,
                    context,
                    node_index,
                    *span,
                )?;
            }
            ComputeNode::LinSolve {
                n,
                span,
                setup_ops,
                matrix_start,
                matrix_pattern,
                ..
            } => {
                if *n == 0 {
                    return Err(SolveProblemShapeContractError::ZeroTensorDimension {
                        context: context.to_string(),
                        node_index,
                        dimension: "LinSolve",
                        span: *span,
                    });
                }
                validate_matrix_pattern(
                    *n,
                    *n,
                    *matrix_start,
                    setup_ops.iter(),
                    matrix_pattern,
                    context,
                    node_index,
                    *span,
                )?;
            }
            ComputeNode::Map { .. } | ComputeNode::AffineStencil { .. } => {
                validate_affine_compute_node(self, context, node_index)?;
            }
        }
        Ok(())
    }
}

fn validate_affine_compute_node(
    node: &ComputeNode,
    context: &str,
    node_index: usize,
) -> Result<(), SolveProblemShapeContractError> {
    let (node_kind, dimension, domain, output_map, base_ops, load_strides, const_strides, span) =
        match node {
            ComputeNode::Map {
                domain,
                output_map,
                base_ops,
                load_strides,
                const_strides,
                span,
                ..
            } => (
                AffineTensorNodeKind::Map,
                "Map",
                domain,
                output_map,
                base_ops,
                load_strides,
                const_strides,
                *span,
            ),
            ComputeNode::AffineStencil {
                domain,
                output_map,
                base_ops,
                load_strides,
                const_strides,
                span,
                ..
            } => (
                AffineTensorNodeKind::AffineStencil,
                "AffineStencil",
                domain,
                output_map,
                base_ops,
                load_strides,
                const_strides,
                *span,
            ),
            _ => return Ok(()),
        };
    let validation = AffineValidationContext {
        context,
        node_index,
        node_kind,
        dimension,
        domain,
        base_ops,
        span,
    };
    validate_tensor_domain(context, node_index, dimension, domain, span)?;
    validate_tensor_output_map(context, node_index, dimension, domain, output_map, span)?;
    validate_affine_stride_metadata(&validation, load_strides, const_strides).map(drop)
}

struct AffineValidationContext<'a> {
    context: &'a str,
    node_index: usize,
    node_kind: AffineTensorNodeKind,
    dimension: &'static str,
    domain: &'a StructuredIndexDomain,
    base_ops: &'a [LinearOp],
    span: Span,
}

fn validate_affine_stride_metadata(
    validation: &AffineValidationContext<'_>,
    load_strides: &[AffineStencilLoadStride],
    const_strides: &[AffineStencilConstStride],
) -> Result<Vec<Option<LoadAddress>>, SolveProblemShapeContractError> {
    validate_affine_load_strides(validation, load_strides)?;
    validate_affine_constant_strides(validation, const_strides)?;
    checked_load_strides(validation, load_strides)
}

fn validate_affine_load_strides(
    validation: &AffineValidationContext<'_>,
    load_strides: &[AffineStencilLoadStride],
) -> Result<(), SolveProblemShapeContractError> {
    for stride in load_strides {
        validate_affine_stride_dimensions(validation, "load", stride.op_position, &stride.terms)?;
        match validation.base_ops.get(stride.op_position) {
            Some(LinearOp::LoadY { .. } | LinearOp::LoadP { .. } | LinearOp::LoadSeed { .. }) => {}
            actual => {
                return Err(invalid_affine_stride_operation(
                    validation,
                    "load",
                    stride.op_position,
                    "LoadY, LoadP, or LoadSeed",
                    actual,
                ));
            }
        }
    }
    Ok(())
}

fn validate_affine_constant_strides(
    validation: &AffineValidationContext<'_>,
    const_strides: &[AffineStencilConstStride],
) -> Result<(), SolveProblemShapeContractError> {
    let mut constant_strides_by_op = vec![None::<Vec<f64>>; validation.base_ops.len()];
    for stride in const_strides {
        for term in &stride.terms {
            if !term.stride.is_finite() {
                return Err(
                    SolveProblemShapeContractError::NonFiniteAffineConstantStride {
                        context: validation.context.to_string(),
                        node_index: validation.node_index,
                        dimension: validation.dimension,
                        op_position: stride.op_position,
                        stride_dimension: term.dimension,
                        span: validation.span,
                    },
                );
            }
        }
        validate_affine_stride_dimensions(
            validation,
            "constant",
            stride.op_position,
            &stride.terms,
        )?;
        match validation.base_ops.get(stride.op_position) {
            Some(LinearOp::Const { .. }) => {}
            actual => {
                return Err(invalid_affine_stride_operation(
                    validation,
                    "constant",
                    stride.op_position,
                    "Const",
                    actual,
                ));
            }
        }
        let Some(dimension_strides) = constant_strides_by_op.get_mut(stride.op_position) else {
            continue;
        };
        let dimension_strides =
            dimension_strides.get_or_insert_with(|| vec![0.0; validation.domain.binders.len()]);
        for term in &stride.terms {
            let Some(combined) = dimension_strides.get_mut(term.dimension) else {
                continue;
            };
            *combined += term.stride;
            if !combined.is_finite() {
                return Err(
                    SolveProblemShapeContractError::NonFiniteAffineConstantStride {
                        context: validation.context.to_string(),
                        node_index: validation.node_index,
                        dimension: validation.dimension,
                        op_position: stride.op_position,
                        stride_dimension: term.dimension,
                        span: validation.span,
                    },
                );
            }
        }
    }
    Ok(())
}

trait AffineStrideDimension {
    fn dimension(&self) -> usize;
}

impl AffineStrideDimension for AffineStencilIndexStrideTerm {
    fn dimension(&self) -> usize {
        self.dimension
    }
}

impl AffineStrideDimension for AffineStencilConstStrideTerm {
    fn dimension(&self) -> usize {
        self.dimension
    }
}

fn validate_affine_stride_dimensions<T: AffineStrideDimension>(
    validation: &AffineValidationContext<'_>,
    stride_kind: &'static str,
    op_position: usize,
    terms: &[T],
) -> Result<(), SolveProblemShapeContractError> {
    let domain_rank = validation.domain.binders.len();
    for term in terms {
        if term.dimension() >= domain_rank {
            return Err(SolveProblemShapeContractError::AffineStrideDimension {
                context: validation.context.to_string(),
                node_index: validation.node_index,
                dimension: validation.dimension,
                stride_kind,
                op_position,
                stride_dimension: term.dimension(),
                domain_rank,
                span: validation.span,
            });
        }
    }
    Ok(())
}

fn invalid_affine_stride_operation(
    validation: &AffineValidationContext<'_>,
    stride_kind: &'static str,
    op_position: usize,
    expected: &'static str,
    actual: Option<&LinearOp>,
) -> SolveProblemShapeContractError {
    SolveProblemShapeContractError::AffineStrideOperation {
        context: validation.context.to_string().into_boxed_str(),
        node_index: validation.node_index,
        node_kind: validation.node_kind,
        stride_kind,
        op_position,
        op_count: validation.base_ops.len(),
        expected,
        actual: actual.map(LinearOp::kind_name),
        span: validation.span,
    }
}

struct LoadAddress {
    strides: Vec<i128>,
    maximum: usize,
}

fn checked_load_strides(
    validation: &AffineValidationContext<'_>,
    load_strides: &[AffineStencilLoadStride],
) -> Result<Vec<Option<LoadAddress>>, SolveProblemShapeContractError> {
    let extents = validation.domain.extents().map_err(|error| {
        SolveProblemShapeContractError::StructuredIndexDomain {
            context: validation.context.to_string(),
            node_index: validation.node_index,
            dimension: validation.dimension,
            error,
            span: validation.span,
        }
    })?;
    let mut by_op: Vec<Option<LoadAddress>> = std::iter::repeat_with(|| None)
        .take(validation.base_ops.len())
        .collect();
    for load_stride in load_strides {
        let Some(strides) = by_op.get_mut(load_stride.op_position) else {
            continue;
        };
        let strides = &mut strides
            .get_or_insert_with(|| LoadAddress {
                strides: vec![0i128; extents.len()],
                maximum: 0,
            })
            .strides;
        for term in &load_stride.terms {
            let Some(stride) = strides.get_mut(term.dimension) else {
                continue;
            };
            *stride = stride.checked_add(term.stride as i128).ok_or_else(|| {
                affine_load_index_overflow(
                    validation.context,
                    validation.node_index,
                    validation.dimension,
                    load_stride.op_position,
                    validation.span,
                )
            })?;
        }
    }
    for (op_position, strides) in by_op.iter_mut().enumerate() {
        let Some(strides) = strides else {
            continue;
        };
        let base = match validation.base_ops[op_position] {
            LinearOp::LoadY { index, .. }
            | LinearOp::LoadP { index, .. }
            | LinearOp::LoadSeed { index, .. } => index,
            _ => continue,
        };
        let (minimum, maximum) =
            affine_index_bounds(base, &strides.strides, &extents).ok_or_else(|| {
                affine_load_index_overflow(
                    validation.context,
                    validation.node_index,
                    validation.dimension,
                    op_position,
                    validation.span,
                )
            })?;
        let Some(upper) = usize::try_from(maximum).ok().filter(|_| minimum >= 0) else {
            return Err(SolveProblemShapeContractError::AffineLoadIndexRange {
                context: validation.context.to_string(),
                node_index: validation.node_index,
                dimension: validation.dimension,
                op_position,
                minimum,
                maximum,
                span: validation.span,
            });
        };
        strides.maximum = upper;
    }
    Ok(by_op)
}

fn affine_index_bounds(base: usize, strides: &[i128], extents: &[usize]) -> Option<(i128, i128)> {
    let mut minimum = i128::try_from(base).ok()?;
    let mut maximum = minimum;
    for (&stride, &extent) in strides.iter().zip(extents) {
        let last = i128::try_from(extent.saturating_sub(1)).ok()?;
        let offset = last.checked_mul(stride)?;
        if offset < 0 {
            minimum = minimum.checked_add(offset)?;
        } else {
            maximum = maximum.checked_add(offset)?;
        }
    }
    Some((minimum, maximum))
}

fn affine_load_index_overflow(
    context: &str,
    node_index: usize,
    dimension: &'static str,
    op_position: usize,
    span: Span,
) -> SolveProblemShapeContractError {
    SolveProblemShapeContractError::AffineLoadIndexOverflow {
        context: context.to_string(),
        node_index,
        dimension,
        op_position,
        span,
    }
}

fn validate_tensor_domain(
    context: &str,
    node_index: usize,
    dimension: &'static str,
    domain: &StructuredIndexDomain,
    span: Span,
) -> Result<usize, SolveProblemShapeContractError> {
    domain.validate().map_err(
        |err| SolveProblemShapeContractError::StructuredIndexDomain {
            context: context.to_string(),
            node_index,
            dimension,
            error: err,
            span,
        },
    )
}

fn validate_tensor_output_map(
    context: &str,
    node_index: usize,
    dimension: &'static str,
    domain: &StructuredIndexDomain,
    output_map: &TensorOutputMap,
    span: Span,
) -> Result<usize, SolveProblemShapeContractError> {
    for term in &output_map.strides {
        if term.dimension >= domain.binders.len() {
            return Err(SolveProblemShapeContractError::TensorOutputMapDimension {
                context: context.to_string(),
                node_index,
                dimension,
                output_dimension: term.dimension,
                domain_rank: domain.binders.len(),
                span,
            });
        }
    }
    // Validate compactly from the affine bounds. Materializing every domain
    // point here would make the Solve-IR contract itself scalar in tensor
    // cardinality, defeating the stage's compact-domain guarantee.
    output_map
        .output_count(domain)
        .map_err(|error| tensor_output_map_error(context, node_index, dimension, error, span))
}

impl Serialize for ComputeBlock {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        #[derive(Serialize)]
        struct Ser<'a> {
            nodes: &'a Vec<ComputeNode>,
        }
        Ser { nodes: &self.nodes }.serialize(serializer)
    }
}

impl<'de> Deserialize<'de> for ComputeBlock {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        #[derive(Deserialize)]
        struct Wire {
            nodes: Vec<ComputeNode>,
        }

        let wire = Wire::deserialize(deserializer)?;
        let block = Self { nodes: wire.nodes };
        block
            .validate_shape_contract("ComputeBlock wire")
            .map_err(serde::de::Error::custom)?;
        Ok(block)
    }
}

/// Register range for a tensor operand in a `ComputeNode`.
///
/// Shapes follow Modelica's row-major convention.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum TensorSource {
    /// Contiguous virtual registers `start..start+product(shape)`, row-major.
    Regs { start: Reg, shape: Vec<usize> },
    /// Contiguous slice of the `y[]` state/algebraic vector.
    ///
    /// Shapes must agree with `VarLayout::shapes` for the same variable name.
    /// Construct via `VarLayout::y_slice` to guarantee shape presence.
    YSlice { start: usize, shape: Vec<usize> },
    /// Contiguous slice of the `p[]` parameter vector.
    ///
    /// Construct via `VarLayout::p_slice` to guarantee shape presence.
    PSlice { start: usize, shape: Vec<usize> },
}

impl VarLayout {
    /// Construct a `TensorSource::YSlice` for a named Y-slot array variable.
    ///
    /// Returns `None` if the variable is not in Y-storage, is scalar, or its
    /// shape is not recorded in the layout (e.g., truncated by `solver_len`).
    /// Prefer this over constructing `YSlice` directly to avoid shape-mismatch
    /// errors when the slice is consumed by a backend.
    pub fn y_slice(&self, name: &str) -> Option<TensorSource> {
        let shape = self.shape(name)?.to_vec();
        let start = match self.binding(name)? {
            ScalarSlot::Y { index, .. } => index,
            _ => return None,
        };
        Some(TensorSource::YSlice { start, shape })
    }

    /// Construct a `TensorSource::PSlice` for a named P-slot array variable.
    ///
    /// Returns `None` if the variable is not in P-storage, is scalar, or its
    /// shape is not recorded in the layout.
    pub fn p_slice(&self, name: &str) -> Option<TensorSource> {
        let shape = self.shape(name)?.to_vec();
        let start = match self.binding(name)? {
            ScalarSlot::P { index, .. } => index,
            _ => return None,
        };
        Some(TensorSource::PSlice { start, shape })
    }
}
