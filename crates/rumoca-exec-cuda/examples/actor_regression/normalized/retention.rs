// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A frozen pass can retain all products, none, or a checked subset. Every
//! hidden activation reads one predecessor, except at an input or a splice.

use super::{Activation, BLOCK, Layer, Products, Ptr, Result, Weights, hidden};
use std::num::NonZeroU64;

impl Weights {
    pub(super) fn compact_layers(&self) -> bool {
        self.network
            .layers
            .iter()
            .all(|&l| !hidden(l) || l.outputs <= 8 * BLOCK)
    }

    /// A bit names the absolute layer index. The latent and output maps retain
    /// their original semantics. Indices past the mask remain cached.
    pub(crate) fn recomputable_layers(&self) -> u64 {
        if !self.compact_layers() {
            return 0;
        }
        let n = &self.network;
        let mut allowed = 0;
        for (i, &l) in n.layers.iter().take(u64::BITS as usize).enumerate() {
            let external = i == 0 || i == n.decoder;
            if hidden(l) && (external || hidden(n.layers[i - 1])) {
                allowed |= 1 << i;
            }
        }
        allowed
    }

    pub(crate) fn check_retention(&self, cache_products: bool, recompute_mask: u64) -> Result<()> {
        if recompute_mask != 0 && !cache_products {
            return Err("activation recomputation requires product caching".into());
        }
        let illegal = recompute_mask & !self.recomputable_layers();
        if illegal != 0 {
            return Err(
                format!("invalid activation recompute bits {illegal:#x} for this network").into(),
            );
        }
        Ok(())
    }
}

#[derive(Clone, Copy)]
enum Policy {
    None,
    All(Products),
    Subset(Products, NonZeroU64),
}

#[derive(Clone, Copy)]
pub(super) struct Retention(Policy);

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Access {
    Compute,
    Skip,
    Restore,
    /// Rebuild the exact input of a recomputed successor from this product.
    Boundary,
}

impl Retention {
    pub(super) const NONE: Self = Self(Policy::None);

    pub(super) fn bind(
        w: &Weights,
        window: Option<(Ptr, u32)>,
        recompute_mask: u64,
        compact: bool,
    ) -> Result<Self> {
        w.check_retention(window.is_some(), recompute_mask)?;
        let Some((clock, steps)) = window else {
            return Ok(Self::NONE);
        };
        if clock == 0 || steps == 0 {
            return Err("invalid actor cache window".into());
        }
        let tape = Products { clock, steps };
        match NonZeroU64::new(recompute_mask) {
            None => Ok(Self(Policy::All(tape))),
            Some(mask) if compact => Ok(Self(Policy::Subset(tape, mask))),
            Some(_) => Err("activation recomputation requires compact replay support".into()),
        }
    }

    pub(super) fn window(self) -> Option<Products> {
        match self.0 {
            Policy::None => None,
            Policy::All(tape) | Policy::Subset(tape, _) => Some(tape),
        }
    }

    fn recomputes(self, i: usize) -> bool {
        let Policy::Subset(_, mask) = self.0 else {
            return false;
        };
        i < u64::BITS as usize && mask.get() & (1 << i) != 0
    }

    pub(super) fn at(self, i: usize) -> Products {
        self.window()
            .filter(|_| !self.recomputes(i))
            .unwrap_or(Products::CURRENT)
    }

    pub(super) fn needs_inputs(self, decoder: usize) -> bool {
        self.window().is_none() || self.recomputes(0) || self.recomputes(decoder)
    }

    // A restored hidden row has no live output unless it feeds a selected
    // GEMM. The latent activation still supplies the decoder splice and its
    // pullback, and the linear head uses the externally supplied seed.
    pub(super) fn access(self, i: usize, l: Layer, compact: bool, replaying: bool) -> Access {
        if !replaying || self.recomputes(i) {
            return Access::Compute;
        }
        match l.activation {
            Activation::Linear => Access::Skip,
            Activation::Elu if compact && self.recomputes(i + 1) => Access::Boundary,
            Activation::Elu if compact => Access::Skip,
            _ => Access::Restore,
        }
    }
}

#[cfg(test)]
pub(super) fn fixture(network: super::Network) -> Weights {
    Weights {
        network,
        values: 0,
        average: 0,
        packed: 0,
        state: 0,
    }
}

#[cfg(test)]
mod tests {
    use super::super::{Network, Pass, Result};
    use super::{Access, Retention, Weights, fixture};

    const WINDOW: Option<(u64, u32)> = Some((256, 64));

    fn actor() -> Result<Weights> {
        Ok(fixture(Network::new(
            &[7, 19, 15, 9, 5, 3],
            &[13, 24, 13, 12, 7, 4],
        )?))
    }

    fn check_sources(w: &Weights, mask: u64) -> Result<()> {
        let plan = Retention::bind(w, WINDOW, mask, true)?;
        assert_eq!(plan.needs_inputs(w.network.decoder), mask & 0x21 != 0);
        let mut available = plan.needs_inputs(w.network.decoder);
        for (i, &l) in w.network.layers.iter().enumerate() {
            let selected = (mask >> i) & 1 != 0;
            let access = plan.access(i, l, true, true);
            assert_eq!(plan.access(i, l, true, false), Access::Compute);
            assert_eq!(access == Access::Compute, selected);
            let feeds_next = mask & (2 << i) != 0;
            let hidden = super::hidden(l);
            assert_eq!(
                access == Access::Boundary,
                hidden && !selected && feeds_next
            );
            assert_eq!(access == Access::Restore, i + 1 == w.network.decoder);
            assert_eq!(plan.at(i).steps, if selected { 1 } else { 64 });
            assert!(
                !selected || available,
                "layer {i} lost its input under mask {mask:#x}"
            );
            available = access != Access::Skip;
        }
        Ok(())
    }

    #[test]
    fn every_subset_keeps_its_input_or_restores_the_predecessor() -> Result<()> {
        let w = actor()?;
        let legal = w.recomputable_layers();
        assert_eq!(legal, 0x1ef);
        for mask in (0..=legal).filter(|m| m & !legal == 0) {
            check_sources(&w, mask)?;
        }
        Ok(())
    }

    #[test]
    fn disabled_or_incompatible_cache_rejects_recomputation() -> Result<()> {
        let w = actor()?;
        assert!(Retention::bind(&w, None, 1, true).is_err());
        assert!(Retention::bind(&w, WINDOW, 1, false).is_err());
        assert!(Retention::bind(&w, Some((0, 5)), 0, true).is_err());
        assert!(Retention::bind(&w, Some((8, 0)), 0, true).is_err());
        for bit in [4, 9, 10, 63] {
            assert!(w.check_retention(true, 1 << bit).is_err());
        }
        let wide = fixture(Network::new(&[7, 2049, 3], &[13, 11, 4])?);
        assert_eq!(wide.recomputable_layers(), 0);
        w.check_retention(false, 0)?;
        w.check_retention(true, 0)
    }

    fn check_original(w: &Weights, compact: bool) -> Result<()> {
        let full = Retention::bind(w, WINDOW, 0, compact)?;
        let none = Retention::bind(w, None, 0, compact)?;
        assert!(none.needs_inputs(w.network.decoder));
        assert!(!full.needs_inputs(w.network.decoder));
        for (i, &l) in w.network.layers.iter().enumerate() {
            assert_eq!(none.at(i).steps, 1);
            assert_eq!(none.access(i, l, compact, false), Access::Compute);
            assert_eq!(full.access(i, l, compact, false), Access::Compute);
            let skip = (compact && super::hidden(l)) || i + 1 == w.network.layers.len();
            let expected = if skip { Access::Skip } else { Access::Restore };
            assert_eq!(full.access(i, l, compact, true), expected);
        }
        Ok(())
    }

    #[test]
    fn zero_mask_keeps_the_original_paths() -> Result<()> {
        let w = actor()?;
        check_original(&w, false)?;
        check_original(&w, true)
    }

    #[test]
    fn high_indices_never_wrap_into_the_mask() -> Result<()> {
        let w = fixture(Network::new(&[4; 68], &[5, 8, 1])?);
        let plan = Retention::bind(&w, WINDOW, u64::MAX, true)?;
        assert_eq!(plan.at(63).steps, 1);
        assert_eq!(plan.at(64).steps, 64);
        assert_eq!(plan.at(usize::MAX).steps, 64);
        Ok(())
    }

    fn sizes(w: &Weights, cache: bool, mask: u64) -> Result<usize> {
        let window = if cache { WINDOW } else { None };
        let plan = Retention::bind(w, window, mask, true)?;
        let mut bytes = 0;
        Pass::buffers(&w.network, 17, true, plan, |len| {
            bytes += len;
            Ok(bytes as u64)
        })?;
        Ok(bytes)
    }

    #[test]
    fn selected_layers_keep_only_the_current_products_and_moments() -> Result<()> {
        let w = actor()?;
        let all = sizes(&w, true, 0)?;
        let selected = sizes(&w, true, 0x21)?;
        // The two selected input maps have 19 and 24 output channels.
        assert_eq!(all - selected, 17 * 63 * (2 * (19 + 24) + 2 * 3 * 4));
        let latent = 17 * 64 * 3 * 2;
        assert_eq!(sizes(&w, true, 0x1ef)? - sizes(&w, false, 0)?, latent);
        Ok(())
    }
}
