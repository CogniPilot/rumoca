//! The store of one aggregate fold output.

use super::{FoldTensorNode, FoldTensorUpdate};
use serde::{Deserialize, Serialize};

/// The operands of [`super::LinearOp::StoreOutputFoldTensorUpdate`].
///
/// The step holds them behind a pointer, because every step of a program is
/// as wide as the widest one.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct FoldTensorOutput {
    pub source_base: usize,
    pub source_stride: usize,
    pub dimensions: Box<[u32]>,
    /// Ordered aggregate patches. Each patch is rank-sized regardless of
    /// the carried tensor extent.
    pub updates: Box<[FoldTensorUpdate]>,
    pub nodes: Box<[FoldTensorNode]>,
    pub result: u32,
    pub lanes: usize,
}

impl FoldTensorOutput {
    #[must_use]
    pub fn view(&self) -> FoldTensorUpdateStore<'_> {
        FoldTensorUpdateStore {
            source_base: self.source_base,
            source_stride: self.source_stride,
            dimensions: &self.dimensions,
            updates: &self.updates,
            nodes: &self.nodes,
            result: self.result,
            lanes: self.lanes,
        }
    }
}

/// A borrowed view of one function-fold tensor-update store.
///
/// `source_base` and `source_stride` locate the element run the store reads
/// from the carried aggregate, `dimensions` are the extents it walks,
/// `updates` and `nodes` are the subscripted patches and the value graph
/// applied per element, `result` selects the node whose value is stored, and
/// `lanes` is the number of adjacent values stored per element.
#[derive(Clone, Copy, Debug)]
pub struct FoldTensorUpdateStore<'a> {
    pub source_base: usize,
    pub source_stride: usize,
    pub dimensions: &'a [u32],
    pub updates: &'a [FoldTensorUpdate],
    pub nodes: &'a [FoldTensorNode],
    pub result: u32,
    pub lanes: usize,
}
