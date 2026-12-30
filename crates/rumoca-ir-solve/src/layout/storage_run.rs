//! Which solver or parameter slots one operation loads.
//!
//! Lowering joins loads of adjacent slots into one. An analysis that asks
//! for the slots here sees the same reads in either form.
use crate::{LinearOp, Reg, TensorInputKind};

/// Adjacent storage slots that one operation loads at fixed indices.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct StorageRun {
    pub input: TensorInputKind,
    pub first: usize,
    pub count: usize,
    /// The first of the adjacent registers that take the slots in order.
    /// `None` when derivative lanes lie between the values.
    pub registers: Option<Reg>,
}

impl LinearOp {
    /// `None` for any operation that is not a load at a fixed index.
    pub fn storage_run(&self) -> Option<StorageRun> {
        let (input, first, count, registers) = match *self {
            Self::LoadY { dst, index } => (TensorInputKind::Y, index, 1, Some(dst)),
            Self::LoadP { dst, index } => (TensorInputKind::P, index, 1, Some(dst)),
            Self::TensorLoad {
                dst_start,
                input,
                input_start,
                count,
                seed_start,
                lanes,
            } => {
                let plain = lanes == 1 && seed_start.is_none();
                (input, input_start, count, plain.then_some(dst_start))
            }
            _ => return None,
        };
        Some(StorageRun {
            input,
            first,
            count,
            registers,
        })
    }
}
