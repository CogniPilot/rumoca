//! Commands from the previous frame accepted by this player's private session.
use std::collections::BTreeSet;

type Frame = Vec<(String, f64)>;

#[derive(Default)]
pub(super) struct Commands {
    pub(super) previous: Frame,
    unique: bool,
}

impl Commands {
    pub(super) fn apply<E>(
        &mut self,
        frame: Frame,
        submit: impl FnOnce(&[(&str, f64)]) -> Result<(), E>,
    ) -> Result<(), E> {
        // Scenery and damage are sparse. Re-send the whole batch if the
        // layout changes, or if repeated names make write order significant.
        let stable = frame.len() == self.previous.len()
            && frame.iter().zip(&self.previous).all(|(a, b)| a.0 == b.0);
        let mut writes = Vec::new();
        for (i, (name, value)) in frame.iter().enumerate() {
            if !stable || !self.unique || value.to_bits() != self.previous[i].1.to_bits() {
                writes.push((name.as_str(), *value));
            }
        }
        if !writes.is_empty() {
            submit(&writes)?;
        }
        if !stable {
            let mut seen = BTreeSet::new();
            self.unique = frame.iter().all(|(name, _)| seen.insert(name));
        }
        self.previous = frame;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::Commands;

    #[test]
    fn only_committed_changes_are_remembered() {
        let mut commands = Commands::default();
        let frame = |x| vec![("x".to_owned(), x), ("y".to_owned(), 1.)];
        commands
            .apply(frame(0.), |batch| {
                assert_eq!(batch, &[("x", 0.), ("y", 1.)]);
                Ok::<_, ()>(())
            })
            .unwrap();
        commands
            .apply(frame(0.), |_| -> Result<(), ()> {
                panic!("unchanged controls")
            })
            .unwrap();
        assert!(commands.apply(frame(-0.), |_| Err::<(), _>(())).is_err());
        assert_eq!(commands.previous[0].1.to_bits(), 0f64.to_bits());
        commands
            .apply(frame(-0.), |batch| {
                assert_eq!(batch.len(), 1);
                assert_eq!(batch[0].1.to_bits(), (-0f64).to_bits());
                Ok::<_, ()>(())
            })
            .unwrap();
    }

    #[test]
    fn sparse_batches_and_repeated_names_preserve_submission_order() {
        let mut commands = Commands::default();
        for names in [
            vec!["u"],
            vec!["u", "v", "u"],
            vec!["u", "v", "u"],
            vec!["u"],
        ] {
            let frame = names.iter().map(|name| (name.to_string(), 1.)).collect();
            commands
                .apply(frame, |batch| {
                    assert!(batch.iter().map(|p| p.0).eq(names));
                    Ok::<_, ()>(())
                })
                .unwrap();
        }
    }
}
