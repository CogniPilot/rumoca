//! A validated borrow shared by the host and its component.

use super::MeError;

/// The slice cannot change between the trial check and the FMI setter.
/// The receiving component still checks its own lifecycle and state count.
#[derive(Clone, Copy, Debug)]
pub(super) struct FiniteValues<'a>(&'a [f64]);

impl<'a> FiniteValues<'a> {
    /// Validate independent lanes together on the common path. Locate the
    /// first failed lane in source order only when a diagnostic needs it.
    pub(super) fn new(values: &'a [f64]) -> Result<Self, usize> {
        if !values.iter().fold(true, |ok, value| ok & value.is_finite())
            && let Some(index) = values.iter().position(|value| !value.is_finite())
        {
            return Err(index);
        }
        Ok(Self(values))
    }

    pub(super) fn continuous_states(values: &'a [f64]) -> Result<Self, MeError> {
        Self::new(values).map_err(|_| MeError::Contract {
            reason: "continuous state values must all be finite".into(),
        })
    }

    pub(super) fn as_slice(self) -> &'a [f64] {
        self.0
    }
}

#[cfg(test)]
mod tests {
    use super::FiniteValues;

    #[test]
    fn validation_preserves_the_borrow_and_reports_the_first_bad_index() {
        let values = [-0.0, f64::from_bits(1), f64::MIN, f64::MAX].repeat(65);
        for width in 0..=values.len() {
            let source = &values[..width];
            let checked = FiniteValues::new(source).unwrap();
            assert!(std::ptr::eq(checked.as_slice(), source));
        }
        for (index, invalid) in [f64::INFINITY, f64::NEG_INFINITY, f64::NAN]
            .into_iter()
            .cycle()
            .take(values.len())
            .enumerate()
        {
            let mut bad = values.clone();
            bad[index] = invalid;
            bad.push(f64::NAN);
            assert_eq!(FiniteValues::new(&bad).unwrap_err(), index);
        }
    }
}
