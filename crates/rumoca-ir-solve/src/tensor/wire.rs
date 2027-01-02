//! Operation-shaped tensor wire. Pattern evidence belongs to the operand
//! program and is never carried as a separate claim.
use super::*;
use std::borrow::Cow;

/// The wire's one field table is shared by borrowed serialization and owned
/// replay. `Cow` only borrows on serialization and owns decoded payloads.
#[derive(Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
enum NodeWire<'node> {
    ScalarPrograms(Cow<'node, ScalarProgramBlock>),
    MatMul {
        lhs_ops: Cow<'node, [LinearOp]>,
        lhs_start: Reg,
        rhs_ops: Cow<'node, [LinearOp]>,
        rhs_start: Reg,
        m: usize,
        k: usize,
        n: usize,
        metadata: Cow<'node, TensorNodeMetadata>,
        span: Span,
    },
    LinSolve {
        setup_ops: Cow<'node, [LinearOp]>,
        matrix_start: Reg,
        rhs_start: Reg,
        n: usize,
        next_reg: Reg,
        metadata: Cow<'node, TensorNodeMetadata>,
        span: Span,
    },
    Map {
        domain: Cow<'node, StructuredIndexDomain>,
        output_map: Cow<'node, TensorOutputMap>,
        base_ops: Cow<'node, [LinearOp]>,
        load_strides: Cow<'node, [AffineStencilLoadStride]>,
        const_strides: Cow<'node, [AffineStencilConstStride]>,
        metadata: Cow<'node, TensorNodeMetadata>,
        span: Span,
    },
    AffineStencil {
        domain: Cow<'node, StructuredIndexDomain>,
        output_map: Cow<'node, TensorOutputMap>,
        base_ops: Cow<'node, [LinearOp]>,
        load_strides: Cow<'node, [AffineStencilLoadStride]>,
        const_strides: Cow<'node, [AffineStencilConstStride]>,
        metadata: Cow<'node, TensorNodeMetadata>,
        span: Span,
    },
}

impl Serialize for ComputeNode {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        // Direct in-process assembly must also prove any omitted edge before
        // projecting the operation to wire. This is not a per-step check.
        self.validate_shape_contract("ComputeNode wire", 0)
            .map_err(serde::ser::Error::custom)?;
        let wire = match self {
            Self::ScalarPrograms(block) => NodeWire::ScalarPrograms(Cow::Borrowed(block)),
            Self::MatMul {
                lhs_ops,
                lhs_start,
                rhs_ops,
                rhs_start,
                m,
                k,
                n,
                metadata,
                span,
                ..
            } => NodeWire::MatMul {
                lhs_ops: Cow::Borrowed(lhs_ops),
                lhs_start: *lhs_start,
                rhs_ops: Cow::Borrowed(rhs_ops),
                rhs_start: *rhs_start,
                m: *m,
                k: *k,
                n: *n,
                metadata: Cow::Borrowed(metadata),
                span: *span,
            },
            Self::LinSolve {
                setup_ops,
                matrix_start,
                rhs_start,
                n,
                next_reg,
                metadata,
                span,
                ..
            } => NodeWire::LinSolve {
                setup_ops: Cow::Borrowed(setup_ops),
                matrix_start: *matrix_start,
                rhs_start: *rhs_start,
                n: *n,
                next_reg: *next_reg,
                metadata: Cow::Borrowed(metadata),
                span: *span,
            },
            Self::Map {
                domain,
                output_map,
                base_ops,
                load_strides,
                const_strides,
                metadata,
                span,
            } => NodeWire::Map {
                domain: Cow::Borrowed(domain),
                output_map: Cow::Borrowed(output_map),
                base_ops: Cow::Borrowed(base_ops),
                load_strides: Cow::Borrowed(load_strides),
                const_strides: Cow::Borrowed(const_strides),
                metadata: Cow::Borrowed(metadata),
                span: *span,
            },
            Self::AffineStencil {
                domain,
                output_map,
                base_ops,
                load_strides,
                const_strides,
                metadata,
                span,
            } => NodeWire::AffineStencil {
                domain: Cow::Borrowed(domain),
                output_map: Cow::Borrowed(output_map),
                base_ops: Cow::Borrowed(base_ops),
                load_strides: Cow::Borrowed(load_strides),
                const_strides: Cow::Borrowed(const_strides),
                metadata: Cow::Borrowed(metadata),
                span: *span,
            },
        };
        wire.serialize(serializer)
    }
}

impl<'de> Deserialize<'de> for ComputeNode {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let wire = NodeWire::deserialize(deserializer)?;
        let node = match wire {
            NodeWire::ScalarPrograms(block) => Self::ScalarPrograms(block.into_owned()),
            NodeWire::MatMul {
                lhs_ops,
                lhs_start,
                rhs_ops,
                rhs_start,
                m,
                k,
                n,
                metadata,
                span,
            } => {
                let lhs_pattern = StructuralPattern::derive_matrix_operand(
                    m,
                    k,
                    lhs_start,
                    lhs_ops.iter().chain(rhs_ops.iter()),
                    span,
                )
                .map_err(serde::de::Error::custom)?;
                let rhs_pattern = StructuralPattern::derive_matrix_operand(
                    k,
                    n,
                    rhs_start,
                    lhs_ops.iter().chain(rhs_ops.iter()),
                    span,
                )
                .map_err(serde::de::Error::custom)?;
                Self::MatMul {
                    lhs_ops: lhs_ops.into_owned(),
                    lhs_start,
                    rhs_ops: rhs_ops.into_owned(),
                    rhs_start,
                    m,
                    k,
                    n,
                    lhs_pattern,
                    rhs_pattern,
                    metadata: metadata.into_owned(),
                    span,
                }
            }
            NodeWire::LinSolve {
                setup_ops,
                matrix_start,
                rhs_start,
                n,
                next_reg,
                metadata,
                span,
            } => {
                let matrix_pattern = StructuralPattern::derive_matrix_operand(
                    n,
                    n,
                    matrix_start,
                    setup_ops.iter(),
                    span,
                )
                .map_err(serde::de::Error::custom)?;
                Self::LinSolve {
                    setup_ops: setup_ops.into_owned(),
                    matrix_start,
                    rhs_start,
                    n,
                    next_reg,
                    matrix_pattern,
                    metadata: metadata.into_owned(),
                    span,
                }
            }
            NodeWire::Map {
                domain,
                output_map,
                base_ops,
                load_strides,
                const_strides,
                metadata,
                span,
            } => Self::Map {
                domain: domain.into_owned(),
                output_map: output_map.into_owned(),
                base_ops: base_ops.into_owned(),
                load_strides: load_strides.into_owned(),
                const_strides: const_strides.into_owned(),
                metadata: metadata.into_owned(),
                span,
            },
            NodeWire::AffineStencil {
                domain,
                output_map,
                base_ops,
                load_strides,
                const_strides,
                metadata,
                span,
            } => Self::AffineStencil {
                domain: domain.into_owned(),
                output_map: output_map.into_owned(),
                base_ops: base_ops.into_owned(),
                load_strides: load_strides.into_owned(),
                const_strides: const_strides.into_owned(),
                metadata: metadata.into_owned(),
                span,
            },
        };
        node.validate_shape_contract("ComputeNode wire", 0)
            .map_err(serde::de::Error::custom)?;
        Ok(node)
    }
}
