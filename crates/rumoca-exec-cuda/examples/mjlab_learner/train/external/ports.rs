// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Checked tensor order for the RSL-RL comparison bridge.

use super::{Buffer, CudaDriver, Network, Result};
use rumoca_exec_cuda::{CUdeviceptr, CUstream};

// Ten rollout tensors, two normalizer pairs, 17 sets of parameter,
// moments and clipped gradient, plus the final actor distribution mean.
pub(crate) const PORTS: usize = 10 + 4 + 17 * 4 + 1;

#[derive(Clone, Copy)]
#[repr(C)]
pub(crate) struct Region {
    pointer: CUdeviceptr,
    words: usize,
}

impl Region {
    fn range(self, index: usize, count: usize) -> Result<(u64, u64)> {
        if self.words != count || self.pointer == 0 || !self.pointer.is_multiple_of(4) {
            return Err(
                format!("invalid PPO tensor at slot {index}, expected {count} words").into(),
            );
        }
        let bytes = count.checked_mul(4).ok_or("PPO tensor size overflow")?;
        let end = self
            .pointer
            .checked_add(bytes.try_into()?)
            .ok_or("PPO tensor address overflow")?;
        Ok((self.pointer, end))
    }
}

#[derive(Clone, Copy)]
enum Access {
    Input,
    Output,
    InOut,
}

struct Port {
    buffer: Region,
    access: Access,
}

pub(super) struct Transfers(Vec<Port>);

impl Transfers {
    pub(super) fn new(
        storage: &[Buffer<'_>],
        actor: &Network<'_>,
        critic: &Network<'_>,
    ) -> Result<Self> {
        let mut ports = Vec::with_capacity(PORTS);
        let mut push = |tensor: &Buffer<'_>, access| {
            let buffer = Region {
                pointer: tensor.data,
                words: tensor.count,
            };
            ports.push(Port { buffer, access });
        };
        for item in storage {
            push(item, Access::Input);
        }
        for network in [actor, critic] {
            let stats = &network.pass.normalizer;
            push(&stats.mean, Access::Input);
            push(&stats.deviation, Access::Input);
            for [param, first, second, clipped] in network.optimizer_arrays() {
                push(param, Access::InOut);
                push(first, Access::InOut);
                push(second, Access::InOut);
                push(clipped, Access::Output);
            }
        }
        push(&actor.pass.layers[3].affine, Access::Output);
        if ports.len() != PORTS {
            return Err("unexpected PPO network parameter count".into());
        }
        Ok(Self(ports))
    }

    pub(super) fn validate(&self, tensors: &[Region]) -> Result<()> {
        if self.0.len() != tensors.len() {
            return Err("wrong number of PPO tensors".into());
        }
        let mut ranges = self
            .0
            .iter()
            .zip(tensors)
            .enumerate()
            .map(|(index, (port, tensor))| tensor.range(index, port.buffer.words))
            .collect::<Result<Vec<_>>>()?;
        ranges.sort_unstable();
        if ranges.windows(2).any(|pair| pair[0].1 > pair[1].0) {
            return Err("overlapping PPO tensors".into());
        }
        Ok(())
    }

    /// # Safety
    /// Each validated source remains readable until this stream is drained.
    pub(super) unsafe fn read(
        &self,
        driver: &CudaDriver,
        stream: CUstream,
        tensors: &[Region],
    ) -> Result<()> {
        for (port, tensor) in self.0.iter().zip(tensors) {
            if !matches!(port.access, Access::Output) {
                // SAFETY: caller retains the source, the graph owns the destination.
                unsafe {
                    driver.copy_external_async(
                        port.buffer.pointer,
                        tensor.pointer,
                        tensor.words * 4,
                        stream,
                    )?
                };
            }
        }
        Ok(())
    }

    /// # Safety
    /// Each validated destination stays writable until the stream is drained.
    pub(super) unsafe fn write(
        &self,
        driver: &CudaDriver,
        stream: CUstream,
        tensors: &[Region],
    ) -> Result<()> {
        for (port, tensor) in self.0.iter().zip(tensors) {
            if !matches!(port.access, Access::Input) {
                // SAFETY: graph writes precede this copy, destination is disjoint.
                unsafe {
                    driver.copy_external_async(
                        tensor.pointer,
                        port.buffer.pointer,
                        tensor.words * 4,
                        stream,
                    )?
                };
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rejects_short_overlapping_unaligned_and_wrapped_regions() {
        let region = |pointer| Region { pointer, words: 3 };
        let port = || Port {
            buffer: region(0),
            access: Access::InOut,
        };
        let ports = Transfers(vec![port(), port()]);
        assert!(ports.validate(&[region(4), region(16)]).is_ok());
        assert!(ports.validate(&[region(4)]).is_err());
        for invalid in [0, 8, 17, u64::MAX - 3] {
            assert!(ports.validate(&[region(4), region(invalid)]).is_err());
        }
        assert!(region(4).range(0, 12).is_err());
    }
}
