// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! What only the carry scene asks of a plant interval.

use crate::g1_plant::{
    Interval, Launch,
    checkpoint::{Checkpoint, ReverseLaunch, checkpoint_words},
};
use rumoca_exec_cuda::CUdeviceptr as Ptr;

use super::Result;

impl Interval<'_> {
    /// Export the active contact rows while the last substep is still live.
    pub(crate) fn append_box_loads(
        &self,
        launches: &mut Vec<Launch>,
        rows: Ptr,
        checkpoint: Option<Checkpoint>,
    ) -> Result<()> {
        if self.scene.roots() != 2 {
            return Err("box contacts require a free payload".into());
        }
        let end = self.exchange(self.frames.len() - 1, checkpoint.map(|c| c.slot))?;
        let status = checkpoint.map_or(self.status, |c| c.status);
        launches.push(Launch::new("box_loads", &[end, rows, status]));
        Ok(())
    }

    pub(crate) fn bind_variable_checkpoint(&mut self, launch: ReverseLaunch) -> Result<usize> {
        let words = checkpoint_words(self.scene, &self.header()?)?;
        self.apply_launch(launch)?;
        Ok(words)
    }
}
