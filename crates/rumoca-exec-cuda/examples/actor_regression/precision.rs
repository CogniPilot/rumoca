// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Storage and rounding at dense arithmetic boundaries. All products accumulate
//! in FP32. A widened operand still contains the BF16-rounded weight, while
//! a rematerialized vector product reads the original parameter.

use super::{
    Result,
    blas::Storage::{self, Bfloat, Float},
    network::Network,
};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Dot {
    Packed,
    WideResult,
    Wide,
}

impl Dot {
    fn storage(self) -> (Storage, Storage) {
        match self {
            Self::Packed => (Bfloat, Bfloat),
            Self::WideResult => (Bfloat, Float),
            Self::Wide => (Float, Float),
        }
    }
}

#[derive(Clone, Copy)]
pub(super) struct ActivationPlan {
    product: Dot,
    next: Storage,
    round: bool,
}

impl ActivationPlan {
    /// Mirrored policy regression always works on a packed batch.
    pub(super) const REGRESSION: Self = Self {
        product: Dot::Packed,
        next: Bfloat,
        round: false,
    };

    pub(super) fn storage(self) -> [Storage; 3] {
        let (x, y) = self.product.storage();
        [x, y, self.next]
    }

    pub(super) fn round(self) -> bool {
        self.round
    }
}

pub(super) struct LayerPrecision {
    forward: Dot,
    reverse: Dot,
    vector: bool,
    scalar: bool,
    round_seed: bool,
}

impl LayerPrecision {
    pub(super) fn new(
        net: &Network,
        i: usize,
        rows: u32,
        split: bool,
        transpose_split: bool,
    ) -> Result<Self> {
        let layer = net.layers[i];
        let vector = rows == 1;
        let scalar = layer.outputs == 1;
        // The split implementation stages packed inputs and joins FP32 partials.
        // No partition may reinterpret a scalar readout or an unpacked vector.
        if (split || transpose_split) && (vector || scalar || layer.inputs == 1) {
            return Err("split product crosses a scalar or vector precision boundary".into());
        }
        let boundary = net.goals > 0 && (i == 0 || i == net.decoder);
        let forward = if !boundary && (vector || scalar) {
            Dot::Wide
        } else if vector || scalar || split {
            Dot::WideResult
        } else {
            Dot::Packed
        };
        let reverse = if vector || scalar {
            Dot::Wide
        } else if transpose_split {
            Dot::WideResult
        } else {
            Dot::Packed
        };
        let remaining = net.layers.len() - i;
        Ok(Self {
            forward,
            reverse,
            vector,
            scalar,
            round_seed: vector && (remaining == 1 || (remaining == 2 && net.actions == 1)),
        })
    }

    pub(super) fn input(&self) -> Storage {
        self.forward.storage().0
    }

    pub(super) fn adjoint(&self) -> (Storage, Storage) {
        self.reverse.storage()
    }

    pub(super) fn needs_lifted_weights(&self) -> bool {
        self.input() == Float || (!self.vector && self.adjoint().0 == Float)
    }

    pub(super) fn original_weights(&self, recompute: bool) -> bool {
        recompute && self.vector && !self.scalar
    }

    pub(super) fn activation(&self, recompute: bool, next: Storage) -> ActivationPlan {
        ActivationPlan {
            product: if self.original_weights(recompute) {
                Dot::Wide
            } else {
                self.forward
            },
            next,
            round: self.vector && self.scalar,
        }
    }

    pub(super) fn round_seed(&self) -> bool {
        self.round_seed
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn keep_scalar_outputs_and_their_adjoints_wide() -> Result<()> {
        let net = Network::value(&[12, 16, 1])?;
        for m in [1, 2, 128] {
            let last = LayerPrecision::new(&net, 1, m, false, false)?;
            let plan = last.activation(false, Bfloat);
            assert_eq!(plan.storage(), [Float, Float, Bfloat]);
            assert_eq!(plan.round(), m == 1);
            assert_eq!(last.adjoint(), (Float, Float));
            assert!(last.needs_lifted_weights());
            assert!(LayerPrecision::new(&net, 1, m, true, false).is_err());
            assert!(LayerPrecision::new(&net, 1, m, false, true).is_err());
        }
        Ok(())
    }

    #[test]
    fn split_and_recompute_do_not_change_a_neighboring_boundary() -> Result<()> {
        let net = Network::new(&[7, 16, 4], &[12, 16, 3])?;
        for i in 0..net.layers.len() {
            let vector = LayerPrecision::new(&net, i, 1, false, false)?;
            let source = if i == 0 || i == net.decoder {
                Bfloat
            } else {
                Float
            };
            assert_eq!(vector.input(), source);
            assert_eq!(vector.activation(true, Float).storage(), [Float; 3]);
            assert!(LayerPrecision::new(&net, i, 1, false, true).is_err());
            for (split, transposed) in [(true, false), (false, true), (true, true), (false, false)]
            {
                let p = LayerPrecision::new(&net, i, 8, split, transposed)?;
                let result = if split { Float } else { Bfloat };
                let bar = if transposed { Float } else { Bfloat };
                assert_eq!(
                    p.activation(true, Bfloat).storage(),
                    [Bfloat, result, Bfloat]
                );
                assert_eq!(p.adjoint(), (Bfloat, bar));
                assert!(!p.needs_lifted_weights());
            }
        }
        Ok(())
    }
}
