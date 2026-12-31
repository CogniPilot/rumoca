// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind a priced recurrence to a captured graph once, before any enqueue.

use super::Result;
use rumoca_phase_schedule::sequence::{
    Step,
    profile::{Invocation, Profile},
};

pub(super) const MAX_ROWS: usize = 1024;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Span {
    Split(usize),
    Joined { begin: usize, end: usize },
}

fn forced(ticks: usize, width: usize) -> Vec<Span> {
    if width == 0 {
        return (0..ticks).rev().map(Span::Split).collect();
    }
    (1..=ticks)
        .rev()
        .step_by(width)
        .map(|end| Span::Joined {
            begin: end.saturating_sub(width),
            end,
        })
        .collect()
}

pub(super) struct Plan {
    pub(super) spans: Vec<Span>,
    pub(super) estimated_ns: Option<u64>,
    max_span: usize,
    split_available: bool,
}

impl Plan {
    fn unpriced(ticks: usize, width: usize, max_span: usize, split_available: bool) -> Self {
        Self {
            spans: forced(ticks, width),
            estimated_ns: None,
            max_span,
            split_available,
        }
    }

    /// A module can omit either implementation. Never infer the presence
    /// of a missing kernel from measurements supplied by the user.
    pub(super) fn use_width(&mut self, ticks: usize, width: usize) -> Result<()> {
        if width > self.max_span || width > ticks || (width == 0 && !self.split_available) {
            return Err("checkpoint span unavailable for this module or interval".into());
        }
        self.spans = forced(ticks, width);
        self.estimated_ns = None;
        Ok(())
    }
}

/// Only complete implementations may participate in a measured schedule.
#[derive(Clone, Copy)]
pub(super) enum Kernels {
    Split,
    Joined,
    Both,
}

impl Kernels {
    pub(super) fn checked(dual: bool, gradient: bool, joined: bool) -> Result<Self> {
        Ok(match (dual, gradient, joined) {
            (true, true, true) => Self::Both,
            (true, true, false) => Self::Split,
            (false, false, true) => Self::Joined,
            _ => return Err("incomplete checkpoint pullback implementation".into()),
        })
    }
}

pub(super) fn plan(words: &[usize], worlds: usize, ticks: usize, kernels: Kernels) -> Result<Plan> {
    let &[width, count, ref rows @ ..] = words else {
        return Err("missing pullback header".into());
    };
    if width > 1024 || count > MAX_ROWS || rows.len() != count * 3 {
        return Err("invalid pullback timing dimensions".into());
    }
    let split = !matches!(kernels, Kernels::Joined);
    if (width > 0 && matches!(kernels, Kernels::Split)) || (!split && (width == 0 || count > 0)) {
        return Err("pullback header requires missing checkpoint kernels".into());
    }
    if count == 0 {
        let fallback = if split { 0 } else { width };
        return Ok(Plan::unpriced(ticks, fallback, width, split));
    }
    let profile = Profile::new(
        width,
        rows.as_chunks::<3>()
            .0
            .iter()
            .map(|&[batch, span, price]| (batch, span, price as u64)),
    )?;
    // All checkpoints are ready at entry. The held command has one
    // owner per world and only the final gradient escapes to the caller.
    let steps = vec![
        Step::Local {
            key: (),
            ready_after: 0,
            publish: false
        };
        ticks
    ];
    let Some(plan) = profile.schedule(worlds, &steps) else {
        return Ok(Plan::unpriced(ticks, 0, width, true));
    };
    let spans = plan
        .invocations()
        .iter()
        .map(|invocation| match invocation {
            Invocation::Split(i) => Span::Split(ticks - i - 1),
            Invocation::Joined(range) => Span::Joined {
                begin: ticks - range.end,
                end: ticks - range.start,
            },
        })
        .collect();
    Ok(Plan {
        spans,
        estimated_ns: Some(plan.duration_ns()),
        max_span: width,
        split_available: true,
    })
}

#[cfg(test)]
mod tests {
    use super::{
        Kernels, Plan, Result,
        Span::{Joined, Split},
    };

    fn plan(words: &[usize], worlds: usize, ticks: usize) -> Result<Plan> {
        let kernels = match words {
            [0, ..] => Kernels::Split,
            [_, 0] => Kernels::Joined,
            _ => Kernels::Both,
        };
        super::plan(words, worlds, ticks, kernels)
    }

    #[test]
    fn an_unpriced_module_can_offer_both_implementations() {
        let kernels = Kernels::checked(true, true, true).unwrap();
        let mut unpriced = super::plan(&[4, 0], 128, 4, kernels).unwrap();
        assert_eq!(unpriced.estimated_ns, None);
        assert_eq!(unpriced.spans, [Split(3), Split(2), Split(1), Split(0)]);
        unpriced.use_width(4, 2).unwrap();
        assert_eq!(unpriced.spans.len(), 2);
        unpriced.use_width(4, 0).unwrap();
        assert_eq!(unpriced.spans.last(), Some(&Split(0)));
    }

    #[test]
    fn reject_missing_exports_before_scheduling() {
        for joined in [true, false] {
            assert!(Kernels::checked(true, false, joined).is_err());
            assert!(Kernels::checked(false, true, joined).is_err());
        }
        assert!(Kernels::checked(false, false, false).is_err());
        assert!(super::plan(&[4, 0], 1, 4, Kernels::Split).is_err());
        assert!(super::plan(&[0, 0], 1, 4, Kernels::Joined).is_err());
        assert!(super::plan(&[4, 1, 1, 0, 42], 1, 4, Kernels::Joined).is_err());
    }

    #[test]
    fn explicit_width_covers_remainder_in_reverse_order() {
        let forced = plan(&[0, 0], 1, 3).unwrap();
        assert_eq!(forced.estimated_ns, None);
        assert_eq!(forced.spans, [Split(2), Split(1), Split(0)]);
        assert_eq!(
            plan(&[3, 0], 1, 4).unwrap().spans,
            [Joined { begin: 1, end: 4 }, Joined { begin: 0, end: 1 }]
        );
    }

    #[test]
    fn measured_cover_can_beat_the_longest_available_span() {
        let prices = [4, 4, 32, 0, 100, 32, 1, 90, 32, 2, 140, 32, 4, 310];
        let selected = plan(&prices, 32, 4).unwrap();
        assert_eq!(selected.estimated_ns, Some(280));
        assert_eq!(
            selected.spans,
            [Joined { begin: 2, end: 4 }, Joined { begin: 0, end: 2 }]
        );
        assert_eq!(
            plan(&prices, 32, 1).unwrap().spans,
            [Joined { begin: 0, end: 1 }]
        );
        let fallback = plan(&prices, 33, 2).unwrap();
        assert_eq!(fallback.estimated_ns, None);
        assert_eq!(fallback.spans, [Split(1), Split(0)]);
    }

    #[test]
    fn use_only_priced_widths_and_keep_the_split_on_a_single_tick_tie() {
        let prices = [3, 4, 32, 0, 100, 32, 3, 150, 32, 1, 100, 8, 0, 80];
        assert_eq!(
            plan(&prices, 32, 4).unwrap().spans,
            [Split(3), Joined { begin: 0, end: 3 }]
        );
        assert_eq!(plan(&prices, 8, 2).unwrap().spans, [Split(1), Split(0)]);
    }

    #[test]
    fn changing_spans_requires_compiled_implementations() {
        let mut both = plan(&[4, 1, 128, 0, 500], 128, 4).unwrap();
        assert_eq!(both.estimated_ns, Some(2000));
        both.use_width(4, 2).unwrap();
        assert_eq!(
            both.spans,
            [Joined { begin: 2, end: 4 }, Joined { begin: 0, end: 2 }]
        );
        assert_eq!(both.estimated_ns, None);
        both.use_width(4, 0).unwrap();
        assert!(both.use_width(4, 5).is_err());
        assert!(plan(&[0, 0], 1, 4).unwrap().use_width(4, 1).is_err());
        assert!(plan(&[4, 0], 1, 4).unwrap().use_width(4, 0).is_err());
    }

    #[test]
    fn reject_bad_module_metadata_before_capture() {
        for words in [
            &[][..],
            &[1],
            &[1025, 0],
            &[1, 1025],
            &[2, 1],
            &[2, 0, 3],
            &[1, 1, 1, 1, 1],
            &[1, 1, 1, 0, 0],
            &[1, 1, 0, 0, 1],
            &[1, 2, 1, 0, 1, 1, 2, 2],
            &[2, 2, 1, 0, 1, 1, 0, 1],
        ] {
            assert!(plan(words, 1, 4).is_err(), "{words:?}");
        }
    }
}
