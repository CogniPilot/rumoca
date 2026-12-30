// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Describe the two MLPs using their recorded dimensions. No robot constants.

use super::Result;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u32)]
pub(super) enum Activation {
    Linear = 0,
    Elu = 1,
    Tanh = 2,
}

#[derive(Clone, Copy, Debug)]
pub(super) struct Layer {
    pub(super) inputs: u32,
    pub(super) outputs: u32,
    pub(super) start: u32,
    pub(super) activation: Activation,
    /// Width after concatenating the history onto the latent code.
    pub(super) stride: u32,
}

impl Layer {
    pub(super) fn weights(self) -> u32 {
        self.inputs * self.outputs
    }
}

#[derive(Clone, Debug)]
pub(crate) struct Network {
    pub(super) layers: Vec<Layer>,
    pub(super) parameters: u32,
    pub(super) decoder: usize,
    pub(super) history: u32,
    pub(super) goals: u32,
    pub(super) actions: u32,
    pub(super) latent: u32,
}

impl Network {
    pub(crate) fn new(encoder: &[u32], decoder: &[u32]) -> Result<Self> {
        if encoder.len() < 2
            || decoder.len() < 2
            || encoder
                .iter()
                .chain(decoder)
                .any(|&v| v == 0 || v > i32::MAX as u32)
        {
            return Err("invalid dense network dimensions".into());
        }
        let latent = encoder[encoder.len() - 1];
        let history = decoder[0]
            .checked_sub(latent)
            .filter(|&n| n > 0)
            .ok_or("expected history appended to latent code")?;
        let mut net = Self {
            layers: Vec::new(),
            parameters: 0,
            decoder: encoder.len() - 1,
            history,
            goals: encoder[0],
            actions: decoder[decoder.len() - 1],
            latent,
        };
        net.append(encoder, Activation::Tanh, decoder[0])?;
        net.append(decoder, Activation::Linear, net.actions)?;
        Ok(net)
    }

    pub(super) fn append(&mut self, widths: &[u32], last: Activation, stride: u32) -> Result<()> {
        for (i, pair) in widths.windows(2).enumerate() {
            let end = i + 2 == widths.len();
            let layer = Layer {
                inputs: pair[0],
                outputs: pair[1],
                start: self.parameters,
                activation: if end { last } else { Activation::Elu },
                stride: if end { stride } else { pair[1] },
            };
            let count = (u64::from(pair[0]) + 1) * u64::from(pair[1]);
            self.parameters = u32::try_from(u64::from(self.parameters) + count)?;
            self.layers.push(layer);
        }
        Ok(())
    }

    pub(crate) fn check(&self, batch: u32, available: u32) -> Result<()> {
        let rows = batch
            .checked_mul(2)
            .filter(|&v| v > 0 && v <= i32::MAX as u32)
            .ok_or("invalid mirrored batch")?;
        let largest = self
            .layers
            .iter()
            .flat_map(|l| [l.inputs, l.outputs])
            .max()
            .unwrap();
        let largest_pool = self.history.max(self.goals).max(self.actions);
        if available == 0
            || largest_pool.checked_mul(available).is_none()
            || largest.checked_mul(rows).is_none()
            || self.parameters > u32::MAX - 256 * 1024
        {
            return Err("actor graph index overflow".into());
        }
        Ok(())
    }

    /// A trainable predecessor contributes the first columns of this
    /// layer's inputs. The rest are observations, fixed during fitting.
    /// The weight gradient still consumes every column of the primal.
    pub(super) fn adjoint_columns(&self, index: usize, full: bool) -> u32 {
        if index == 0 {
            return 0;
        }
        if full {
            self.layers[index].inputs
        } else {
            self.layers[index - 1].outputs
        }
    }

    pub(super) fn widest(&self) -> u32 {
        self.layers
            .iter()
            .map(|l| l.inputs.max(l.outputs))
            .max()
            .unwrap()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn latent_derivative_reads_only_the_first_decoder_columns() -> Result<()> {
        let net = Network::new(&[7, 11, 3], &[82, 61, 12])?;
        assert_eq!(
            (net.history, net.goals, net.actions, net.latent),
            (79, 7, 12, 3)
        );
        assert_eq!(net.parameters, 8 * 11 + 12 * 3 + 83 * 61 + 62 * 12);
        assert_eq!(net.decoder, 2);
        assert_eq!(net.adjoint_columns(0, false), 0);
        assert_eq!(net.adjoint_columns(1, false), 11);
        assert_eq!(net.adjoint_columns(2, false), 3);
        assert_eq!(net.adjoint_columns(2, true), 82);
        assert_eq!(net.adjoint_columns(3, false), 61);
        assert_eq!(net.layers[1].activation, Activation::Tanh);
        assert_eq!(net.layers[1].stride, 82);
        assert_eq!(net.layers[2].start, 8 * 11 + 12 * 3);
        assert_eq!(net.layers[3].activation, Activation::Linear);
        Ok(())
    }

    #[test]
    fn reject_index_overflow_before_any_allocation() -> Result<()> {
        assert!(Network::new(&[2, 3], &[2, 1]).is_err());
        assert!(Network::new(&[65536, 65536], &[65537, 1]).is_err());
        let net = Network::new(&[2, 3], &[7, 1])?;
        assert!(net.check(u32::MAX / 10, 4).is_err());
        assert!(net.check(32, u32::MAX / 2).is_err());
        Ok(())
    }
}
