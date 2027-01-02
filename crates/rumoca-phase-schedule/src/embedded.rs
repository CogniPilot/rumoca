// SPDX-License-Identifier: Apache-2.0
//! Rank interchangeable, already admitted implementations of one embedded
//! step on one hardware profile. The caller supplies inclusive chain bounds.
//! These are per-instance budgets after reserving the rest of the firmware.

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Objective {
    Flash,
    Scratch,
    Stack,
    Ram,
    /// First feasible implementation in the supplied engineering preference order.
    Preference,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Limits {
    pub flash: u64,
    pub scratch: u64,
    pub stack: u64,
    pub ram: u64,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Footprint {
    pub flash: u64,
    /// Already included in nonstack_ram.
    pub scratch: u64,
    /// Caller buffers, instance, I/O, static data and BSS, counted once.
    pub nonstack_ram: u64,
    /// Inclusive of callees and linked helpers, never a single frame estimate.
    pub stack_bound: Option<u64>,
}

impl Footprint {
    #[must_use]
    pub fn headroom(self, limits: Limits) -> Option<Limits> {
        if self.scratch > self.nonstack_ram {
            return None;
        }
        let stack = self.stack_bound?;
        let ram = self.nonstack_ram.checked_add(stack)?;
        Some(Limits {
            flash: limits.flash.checked_sub(self.flash)?,
            scratch: limits.scratch.checked_sub(self.scratch)?,
            stack: limits.stack.checked_sub(stack)?,
            ram: limits.ram.checked_sub(ram)?,
        })
    }
}

/// Select the largest remaining margin on one axis. Preserve declaration
/// order for ties. No missing estimate can make a plan look cheaper.
#[must_use]
pub fn select(candidates: &[Footprint], limits: Limits, goal: Objective) -> Option<usize> {
    candidates
        .iter()
        .enumerate()
        .filter_map(|(id, cost)| {
            let margin = cost.headroom(limits)?;
            let score = match goal {
                Objective::Flash => margin.flash,
                Objective::Scratch => margin.scratch,
                Objective::Stack => margin.stack,
                Objective::Ram => margin.ram,
                Objective::Preference => 0,
            };
            Some((std::cmp::Reverse(score), id))
        })
        .min()
        .map(|(_, id)| id)
}

#[cfg(test)]
mod tests {
    use super::*;

    const LIMITS: Limits = Limits {
        flash: 4096,
        scratch: 1024,
        stack: 512,
        ram: 2048,
    };
    const SMALL: Footprint = Footprint {
        flash: 1024,
        scratch: 1024,
        nonstack_ram: 1536,
        stack_bound: Some(512),
    };

    #[test]
    fn constrained_choice_is_stable_and_counts_each_byte_once() {
        let low_ram = Footprint {
            flash: 4096,
            scratch: 64,
            nonstack_ram: 576,
            stack_bound: Some(32),
        };
        let choices = [SMALL, low_ram, low_ram];
        assert_eq!(select(&choices, LIMITS, Objective::Preference), Some(0));
        assert_eq!(
            select(&[low_ram, SMALL], LIMITS, Objective::Preference),
            Some(0)
        );
        assert_eq!(select(&choices, LIMITS, Objective::Flash), Some(0));
        for goal in [Objective::Ram, Objective::Scratch, Objective::Stack] {
            assert_eq!(select(&choices, LIMITS, goal), Some(1));
        }
        for limits in [
            Limits {
                scratch: 1023,
                ..LIMITS
            },
            Limits {
                ram: 2047,
                ..LIMITS
            },
            Limits {
                stack: 511,
                ..LIMITS
            },
        ] {
            assert_eq!(select(&choices, limits, Objective::Flash), Some(1));
            assert_eq!(select(&choices, limits, Objective::Preference), Some(1));
        }
        assert_eq!(
            select(
                &choices,
                Limits {
                    flash: 1023,
                    ..LIMITS
                },
                Objective::Ram
            ),
            None
        );
    }

    #[test]
    fn incomplete_or_inconsistent_evidence_never_wins() {
        for bad in [
            Footprint {
                stack_bound: None,
                ..SMALL
            },
            Footprint {
                nonstack_ram: 0,
                ..SMALL
            },
            Footprint {
                nonstack_ram: u64::MAX,
                ..SMALL
            },
        ] {
            assert_eq!(
                bad.headroom(Limits {
                    ram: u64::MAX,
                    ..LIMITS
                }),
                None
            );
        }
        assert_eq!(select(&[], LIMITS, Objective::Ram), None);
    }
}
