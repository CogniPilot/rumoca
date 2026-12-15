//! Parameter-static state Jacobian (SPEC_0043 parameter-static gradient).
//!
//! When every implicit row of the derivative refresh plan's projection blocks
//! and every derivative program carries the parameter-static solver-Y gradient
//! certificate, each row's gradient is a function of its certified parameter
//! slots alone. The state Jacobian-vector product, which composes the block
//! sensitivities with the derivative gradient, is then a function of those
//! slots and the seed only: neither the coordinate nor time enters it. The
//! certificate is derived once when the runtime is built, and a product is
//! formed once per distinct parameter snapshot and seed, then reused. Between
//! events the discrete coordinates held in parameter slots do not change, so a
//! switching mode forms its products once.

use std::cell::RefCell;
use std::collections::BTreeSet;

use rumoca_eval_solve::{AffineKernelNode, AffineKernelPlan, parameter_static_y_gradient_params};
use rumoca_ir_solve as solve;

use super::ProgramAnalysis;

/// Products retained per runtime: every color seed of the few switching
/// modes a model revisits, with room to spare.
const RETAINED_PRODUCTS: usize = 256;

/// The certified parameter slots and the products formed under them.
pub(crate) struct StateJacobianMemo {
    /// The union of the certified rows' parameter slots.
    slots: Box<[usize]>,
    products: RefCell<Vec<Product>>,
}

struct Product {
    parameter_bits: Box<[u64]>,
    seed_bits: Box<[u64]>,
    value: Box<[f64]>,
}

impl StateJacobianMemo {
    /// The memo of a runtime whose state Jacobian is parameter-static, or
    /// `None` when a row of `plan`'s blocks or a derivative program is not
    /// certified.
    pub(super) fn certify(
        plan: &solve::AlgebraicProjectionPlan,
        implicit: ProgramAnalysis<'_>,
        derivative: &solve::ComputeBlock,
        scalar_view: Option<&solve::ScalarProgramBlock>,
    ) -> Option<Self> {
        let mut slots = BTreeSet::new();
        for row in plan
            .blocks
            .scalar_blocks()
            .iter()
            .flat_map(|block| &block.rows)
        {
            let (program, _) = implicit.row_output_position(*row)?;
            slots.extend(implicit.parameter_static_y_gradient_params(program)?);
        }
        if let Some(scalar_view) = scalar_view {
            for program in scalar_view.programs() {
                slots.extend(parameter_static_y_gradient_params(program)?);
            }
        } else {
            collect_compute_parameters(derivative, &mut slots)?;
        }
        Some(Self {
            slots: slots.into_iter().collect(),
            products: RefCell::new(Vec::new()),
        })
    }

    /// The product along `seed` under `parameters`, into `out`, when it was
    /// formed before.
    pub(crate) fn get(&self, parameters: &[f64], seed: &[f64], out: &mut [f64]) -> bool {
        let products = self.products.borrow();
        let Some(product) = products.iter().find(|product| {
            product.value.len() == out.len()
                && bits_equal(&product.seed_bits, seed)
                && self
                    .slots
                    .iter()
                    .zip(&product.parameter_bits)
                    .all(|(&slot, &bits)| parameters.get(slot).map(|v| v.to_bits()) == Some(bits))
        }) else {
            return false;
        };
        out.copy_from_slice(&product.value);
        true
    }

    /// Retain the product along `seed` under `parameters`.
    pub(crate) fn put(&self, parameters: &[f64], seed: &[f64], value: &[f64]) {
        let Some(parameter_bits) = self
            .slots
            .iter()
            .map(|&slot| parameters.get(slot).map(|v| v.to_bits()))
            .collect::<Option<Box<[u64]>>>()
        else {
            return;
        };
        let mut products = self.products.borrow_mut();
        if products.len() == RETAINED_PRODUCTS {
            products.remove(0);
        }
        products.push(Product {
            parameter_bits,
            seed_bits: seed.iter().map(|v| v.to_bits()).collect(),
            value: value.into(),
        });
    }
}

fn collect_compute_parameters(
    block: &solve::ComputeBlock,
    slots: &mut BTreeSet<usize>,
) -> Option<()> {
    for node in &block.nodes {
        match node {
            solve::ComputeNode::ScalarPrograms(programs) => {
                for program in programs.programs() {
                    slots.extend(parameter_static_y_gradient_params(program)?);
                }
            }
            solve::ComputeNode::Map {
                domain,
                base_ops,
                load_strides,
                const_strides,
                span,
                ..
            }
            | solve::ComputeNode::AffineStencil {
                domain,
                base_ops,
                load_strides,
                const_strides,
                span,
                ..
            } => {
                collect_affine_parameters(
                    AffineKernelNode {
                        domain,
                        output_map: None,
                        base_ops,
                        load_strides,
                        const_strides,
                        kind: "derivative",
                        span: *span,
                    },
                    slots,
                )?;
            }
            solve::ComputeNode::MatMul { .. } | solve::ComputeNode::LinSolve { .. } => return None,
        }
    }
    Some(())
}

fn collect_affine_parameters(
    node: AffineKernelNode<'_>,
    slots: &mut BTreeSet<usize>,
) -> Option<()> {
    let plan = AffineKernelPlan::new(node).ok()?;
    if plan.point_count() == 0 {
        return Some(());
    }
    // Striding changes addresses and constant values, not the dependency
    // classification of any operation. The origin contributes the base loads.
    slots.extend(parameter_static_y_gradient_params(node.base_ops)?);
    for load in plan.loads() {
        if matches!(
            node.base_ops[load.op_position()],
            solve::LinearOp::LoadP { .. }
        ) {
            plan.for_each_point(|point| {
                slots.insert(load.index_at(point));
            });
        }
    }
    Some(())
}

fn bits_equal(bits: &[u64], values: &[f64]) -> bool {
    bits.len() == values.len() && bits.iter().zip(values).all(|(&b, v)| b == v.to_bits())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn affine_gradient_cache_reads_all_strided_parameters() {
        use solve::LinearOp::{Binary, LoadP, LoadY, StoreOutput};
        let domain = rumoca_core::StructuredIndexDomain {
            binders: vec![rumoca_core::StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".into(),
                lower: 1,
                upper: 3,
                step: 1,
            }],
        };
        let output_map = solve::TensorOutputMap::dense_contiguous(0, &domain).unwrap();
        let block = solve::ComputeBlock {
            nodes: vec![solve::ComputeNode::Map {
                domain,
                output_map,
                base_ops: vec![
                    LoadP { dst: 0, index: 4 },
                    LoadY { dst: 1, index: 0 },
                    Binary {
                        dst: 2,
                        op: solve::BinaryOp::Mul,
                        lhs: 0,
                        rhs: 1,
                    },
                    StoreOutput { src: 2 },
                ],
                load_strides: vec![solve::AffineStencilLoadStride {
                    op_position: 0,
                    terms: vec![solve::AffineStencilIndexStrideTerm {
                        dimension: 0,
                        stride: -2,
                    }],
                }],
                const_strides: Vec::new(),
                metadata: Default::default(),
                span: rumoca_core::Span::from_offsets(
                    rumoca_core::SourceId::from_source_name("gradient-cache.mo"),
                    1,
                    2,
                ),
            }],
        };
        let mut slots = BTreeSet::new();
        collect_compute_parameters(&block, &mut slots).unwrap();
        assert_eq!(slots, BTreeSet::from([0, 2, 4]));
    }
}
