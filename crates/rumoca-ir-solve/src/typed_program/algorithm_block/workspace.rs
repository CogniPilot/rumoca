// SPDX-License-Identifier: Apache-2.0
//! One complete workspace for a checked block. Call levels and frames
//! must agree on the same placement policy before any artifact is printed.

use super::{SolveAlgorithmBlock, SolveBlockCallLevels};
use crate::SolveFrameLayout;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SolveBlockWorkspace {
    compact: bool,
    levels: SolveBlockCallLevels,
    methods: Box<[SolveFrameLayout]>,
    functions: Box<[SolveFrameLayout]>,
}

impl SolveBlockWorkspace {
    #[must_use]
    pub fn compact(&self) -> bool {
        self.compact
    }

    #[must_use]
    pub fn levels(&self) -> &SolveBlockCallLevels {
        &self.levels
    }

    /// In lifecycle order, exactly one frame per method.
    #[must_use]
    pub fn methods(&self) -> &[SolveFrameLayout] {
        &self.methods
    }

    /// In dense pure-call owner order.
    #[must_use]
    pub fn functions(&self) -> &[SolveFrameLayout] {
        &self.functions
    }
}

impl SolveAlgorithmBlock {
    /// Issue the complete workspace, refusing unsupported placements before
    /// publication. This derived layout is separate from the semantic digest.
    pub fn workspace_layout(&self, compact: bool) -> Result<SolveBlockWorkspace, String> {
        let methods = self
            .methods()
            .into_iter()
            .map(|method| {
                if compact {
                    method.program().compact_frame_layout()
                } else {
                    method.program().frame_layout()
                }
            })
            .collect::<Result<_, _>>()?;
        let (levels, functions) = if compact {
            (
                self.compact_call_levels(),
                self.compact_function_frames()?.into_boxed_slice(),
            )
        } else {
            let frames = self
                .functions()
                .owners()
                .iter()
                .map(|owner| owner.body().frame_layout())
                .collect::<Result<_, _>>()?;
            (self.call_levels(), frames)
        };
        Ok(SolveBlockWorkspace {
            compact,
            levels,
            methods,
            functions,
        })
    }
}
