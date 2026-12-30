//! Age stamped wake releases in world space. Turns leave the older tracks in place.
use crate::earth::hull_release as model;
use std::collections::VecDeque;

pub const TRACK_POINTS: usize = 24;
const SPACING: f64 = 0.4;
const WINDOW: f64 = TRACK_POINTS as f64 * SPACING;

#[derive(Clone, Debug)]
pub struct Release {
    pub basis: [f32; 4],
    pub motion: [f32; 4],
    pub bow: [[f32; 4]; 2],
    pub stern: [[f32; 4]; 2],
    pub jets: [[f32; 6]; 4],
    /// Two rows per stamp. East, north, intensity and age in seconds.
    pub tracks: [[[f32; 4]; 2]; TRACK_POINTS],
}

impl Release {
    pub(super) const FLOATS: usize = 48 + TRACK_POINTS * 8;

    pub(super) fn decode(data: &[f32]) -> Self {
        debug_assert_eq!(data.len(), Self::FLOATS);
        let mut cells = data.iter().copied();
        let mut next = || cells.next().expect("checked release size");
        Self {
            basis: std::array::from_fn(|_| next()),
            motion: std::array::from_fn(|_| next()),
            bow: std::array::from_fn(|_| std::array::from_fn(|_| next())),
            stern: std::array::from_fn(|_| std::array::from_fn(|_| next())),
            jets: std::array::from_fn(|_| std::array::from_fn(|_| next())),
            tracks: std::array::from_fn(|_| {
                std::array::from_fn(|_| std::array::from_fn(|_| next()))
            }),
        }
    }

    pub(super) fn append(self, data: &mut Vec<f32>) {
        data.extend(self.basis);
        data.extend(self.motion);
        data.extend(self.bow.as_flattened());
        data.extend(self.stern.as_flattened());
        data.extend(self.jets.as_flattened());
        data.extend(self.tracks.as_flattened().as_flattened());
    }
}

#[derive(Clone, Copy)]
struct Stamp {
    time: f64,
    stern: [f32; 4],
}

impl Stamp {
    fn wet(self) -> bool {
        self.stern[2] > 0.
    }
}

#[derive(Default)]
struct Track {
    latest: Option<Stamp>,
    trail: VecDeque<Stamp>,
}

#[derive(Default)]
pub(super) struct History {
    tracks: [Track; 2],
}

fn field<const N: usize>(values: &[f64], name: &str) -> [f32; N] {
    let start = model::y_slot(name).expect("HullRelease field");
    std::array::from_fn(|i| values[start + i] as f32)
}

fn rows<const R: usize, const C: usize>(values: &[f64], name: &str) -> [[f32; C]; R] {
    let start = model::y_slot(name).expect("HullRelease field");
    std::array::from_fn(|r| std::array::from_fn(|c| values[start + r * C + c] as f32))
}

impl Track {
    fn remember(&mut self, stamp: Stamp) {
        if self.trail.front().is_some_and(|p| p.time == stamp.time) {
            self.trail.pop_front();
        }
        self.trail.push_front(stamp);
        if self.trail.len() > TRACK_POINTS {
            self.compact();
        }
    }

    // A wet run shorter than the regular cadence contains only its two
    // endpoints. Prefer the shortest older run, breaking ties by age. Keep
    // the newest run and never remove the last break between wet samples.
    fn compact(&mut self) {
        let oldest = self.trail[TRACK_POINTS];
        if self.trail[0].time - oldest.time >= WINDOW
            || !oldest.wet()
            || !self.trail[TRACK_POINTS - 1].wet()
        {
            self.trail.pop_back();
            return;
        }
        let short = (2..self.trail.len() - 2)
            .rev()
            .filter_map(|i| {
                let end = self.trail[i];
                let start = self.trail[i + 1];
                let duration = (end.time - start.time) as f32;
                (end.wet()
                    && start.wet()
                    && duration < SPACING as f32
                    && !self.trail[i - 1].wet()
                    && !self.trail[i + 2].wet())
                .then_some((i, duration))
            })
            .min_by(|a, b| a.1.total_cmp(&b.1));
        if let Some((i, _)) = short {
            self.trail.drain(i..i + 3);
        } else {
            self.trail.pop_back();
        }
    }

    fn lift(&mut self, last: Stamp, now: Stamp) {
        // A lone touchdown between dry samples cannot draw a segment.
        if self.trail.front().is_some_and(|p| p.time == last.time)
            && self.trail.get(1).is_none_or(|p| !p.wet())
        {
            self.trail.pop_front();
            return;
        }
        self.remember(last);
        self.remember(now);
    }

    fn push(&mut self, now: Stamp) {
        let previous = self.latest.replace(now);
        let wet = now.wet();
        let Some(last) = previous.filter(|p| (0.0..=1.1).contains(&(now.time - p.time))) else {
            self.trail.clear();
            if wet {
                self.remember(now);
            }
            return;
        };
        // Capture the last wetted point and a break even for a lift shorter
        // than one sample interval. Each hull has its own contact times.
        let was_wet = last.wet();
        if !wet || !was_wet {
            self.trail.retain(|p| now.time - p.time < WINDOW);
            if was_wet {
                self.lift(last, now);
            } else if wet {
                self.remember(now);
            }
            return;
        }
        let mut t = self.trail.front().map_or(last.time, |stamp| stamp.time) + SPACING;
        while t <= now.time {
            let w = ((t - last.time) / (now.time - last.time)) as f32;
            let mut stamp = Stamp { time: t, ..now };
            for (out, old) in stamp.stern.iter_mut().zip(last.stern) {
                *out = old + w * (*out - old);
            }
            self.remember(stamp);
            t += SPACING;
        }
    }
}

impl History {
    pub(super) fn sample(
        &mut self,
        time: f64,
        origin: [f64; 3],
        wake: &[f32],
        single_bow: bool,
    ) -> Result<Option<Release>, String> {
        if wake.is_empty() {
            return Ok(None);
        }
        if !time.is_finite() || wake.len() + 3 != model::P_LEN {
            return Err("Invalid displacement wake sample".into());
        }
        let mut args = [0.; model::P_LEN];
        args[..2].copy_from_slice(&origin[..2]);
        args[model::P_LEN - 1] = f64::from(single_bow);
        for (slot, value) in args[2..model::P_LEN - 1].iter_mut().zip(wake) {
            *slot = f64::from(*value);
        }
        let mut y = [0.; model::Y_LEN];
        model::refresh_algebraics(0., &mut y, &args).map_err(|e| format!("Hull release: {e:?}"))?;
        let mut release = Release {
            basis: field(&y, "basis"),
            motion: field(&y, "streamData"),
            bow: rows(&y, "bow"),
            stern: rows(&y, "stern"),
            jets: rows(&y, "jets"),
            tracks: [[[0.; 4]; 2]; TRACK_POINTS],
        };
        for (side, track) in self.tracks.iter_mut().enumerate() {
            track.push(Stamp {
                time,
                stern: release.stern[side],
            });
            for (pair, past) in release.tracks.iter_mut().zip(&track.trail) {
                pair[side] = past.stern;
                pair[side][3] = (time - past.time) as f32;
            }
        }
        Ok(Some(release))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn releases(history: &mut History, t: f64, east: f64, speed: f32) -> Release {
        sail(history, t, east, speed, [true, true])
    }

    fn sail(history: &mut History, t: f64, east: f64, speed: f32, wet: [bool; 2]) -> Release {
        let mut wake = [0.; super::super::WAKE_FLOATS];
        wake[1] = speed;
        for (side, sources) in wake[3..].chunks_exact_mut(42).enumerate() {
            for (i, row) in sources.chunks_exact_mut(6).enumerate() {
                row[0] = i as f32 - 3.;
                row[1] = if side == 0 { 1. } else { -1. };
                if wet[side] {
                    row[2] = if i == 6 { 0.12 } else { -0.02 };
                }
                row[4] = row[0] + 0.25;
            }
        }
        history
            .sample(t, [east, 8., 0.], &wake, false)
            .unwrap()
            .unwrap()
    }

    #[test]
    fn monohull_combines_the_two_stations_at_a_single_stem() {
        let mut wake = [0.; super::super::WAKE_FLOATS];
        wake[1] = 6.;
        for (side, half) in wake[3..].chunks_exact_mut(42).enumerate() {
            let offset = if side == 0 { 0.65 } else { -0.65 };
            half[36..].copy_from_slice(&[4., offset, 0.12, 0.04, 4.5, 0.49]);
        }
        let release = History::default()
            .sample(0., [0.; 3], &wake, true)
            .unwrap()
            .unwrap();
        assert_eq!(release.bow[0][..2], [4.5, 0.]);
        assert_eq!(release.bow[1], [0.; 4]);
        assert!(release.jets[..2].iter().all(|jet| jet[5] > 0.));
        assert!(release.jets[2..].iter().all(|jet| jet[5] == 0.));
    }

    #[test]
    fn sampled_flow_drives_two_stems_and_four_spray_streams() {
        let mut history = History::default();
        let still = releases(&mut history, 0., 5., 0.);
        assert!(still.jets.iter().all(|row| row[5] == 0.));
        assert!(still.stern.iter().all(|row| row[2] == 0.));
        let fast = releases(&mut history, 0.1, 5., 6.);
        assert_eq!(fast.basis, [5., 8., 1., 0.]);
        assert_eq!(fast.motion[0], 6.);
        assert_eq!(fast.bow[0][..2], [3.25, 1.]);
        assert_eq!(fast.bow[1][..2], [3.25, -1.]);
        assert!(fast.bow.iter().all(|row| row[2] > 0. && row[3] > 0.));
        assert_eq!(fast.stern[0][..2], [2., 9.]);
        assert_eq!(fast.stern[1][..2], [2., 7.]);
        assert!(fast.stern.iter().all(|row| row[2] > 0.));
        assert!(fast.jets.iter().all(|row| row[4] > 0. && row[5] > 0.));
        assert!(fast.jets[0][3] > 0. && fast.jets[1][3] < 0.);
        let mut output = Vec::new();
        fast.append(&mut output);
        assert_eq!(output.len(), Release::FLOATS);
    }

    #[test]
    fn stern_tracks_retain_world_position_and_clear_on_reset_or_time_jump() {
        let mut history = History::default();
        releases(&mut history, 0., 5., 4.);
        let later = releases(&mut history, 1., 9., 4.);
        assert!((later.tracks[0][0][0] - 5.2).abs() < 1e-5);
        assert!((later.tracks[1][0][3] - 0.6).abs() < 1e-5);
        assert_eq!(later.tracks[2][1][..2], [2., 7.]);
        assert_eq!(releases(&mut history, 0., 9., 4.).tracks[1], [[0.; 4]; 2]);
        assert_eq!(releases(&mut history, 10., 0., 4.).tracks[1], [[0.; 4]; 2]);
    }

    #[test]
    fn short_lift_records_a_gap_only_in_the_airborne_hull() {
        let mut history = History::default();
        releases(&mut history, 0., 5., 4.);
        let wet = releases(&mut history, 0.5, 7., 4.);
        let lifted = sail(&mut history, 0.6, 7.4, 4., [false, true]);
        assert_eq!(lifted.stern[0][2], 0.);
        assert_eq!(lifted.jets[0][5], 0.);
        assert!(lifted.stern[1][2] > 0.);
        let landed = releases(&mut history, 0.7, 7.8, 4.);
        assert!(landed.tracks[0][0][2] > 0.);
        assert_eq!(landed.tracks[1][0][2], 0.);
        assert_eq!(landed.tracks[2][0][..3], wet.stern[0][..3]);
        assert!((landed.tracks[2][0][3] - 0.2).abs() < 1e-5);
        assert_eq!(landed.tracks[0][1][..3], wet.tracks[0][1][..3]);
        assert!(landed.tracks[1][1][2] > 0.);
    }

    fn chatter(samples_per_contact: u32) -> Release {
        let mut hulls = History::default();
        let mut steady = History::default();
        let mut frame = releases(&mut hulls, 0., 5., 4.);
        releases(&mut steady, 0., 5., 4.);
        for tick in 1..=60 * samples_per_contact {
            let time = f64::from(tick) / f64::from(10 * samples_per_contact);
            let east = 5. + 4. * time;
            let wet = time <= 4. || (tick - 1) / samples_per_contact % 2 == 1;
            frame = sail(&mut hulls, time, east, 4., [wet, true]);
            let reference = releases(&mut steady, time, east, 4.);
            assert_eq!(
                frame.tracks.map(|pair| pair[1]),
                reference.tracks.map(|pair| pair[1])
            );
        }
        // Four seconds of uninterrupted wake precede two seconds of 10 Hz contact changes.
        for i in 0..=10 {
            let age = 6. - i as f32 * 0.4;
            let east = 2. + 4. * (6. - age);
            assert!(
                frame.tracks.iter().any(|[stamp, _]| stamp[2] > 0.
                    && (stamp[0] - east).abs() < 1e-5
                    && (stamp[3] - age).abs() < 1e-5),
                "missing wake at age {age}"
            );
        }
        frame
    }

    #[test]
    fn isolated_wet_samples_do_not_displace_the_existing_trail() {
        let track = chatter(1).tracks.map(|pair| pair[0]);
        assert!(track[0][2] > 0.);
        assert_eq!(track[1][2], 0.);
        assert!(track[2][2] > 0.);
        assert!((track[2][3] - 2.).abs() < 1e-5);
    }

    #[test]
    fn short_wet_runs_remain_separated_on_a_full_track() {
        let frame = chatter(5);
        let mut head = frame.stern[0];
        head[3] = 0.;
        let mut recent = 0;
        for [tail, _] in frame.tracks {
            if head[2] > 0. && tail[2] > 0. && head[3] < 1.99 {
                assert!(
                    tail[3] - head[3] <= 0.081,
                    "joined dry gap: {head:?} -> {tail:?}"
                );
                recent += 1;
            }
            head = tail;
        }
        assert!(recent >= 2);
    }

    #[test]
    fn a_faded_tail_makes_room_before_a_recent_short_run_is_dropped() {
        let mut history = History::default();
        for tick in 0..=20 {
            let t = 0.4 * f64::from(tick);
            releases(&mut history, t, 5. + 4. * t, 4.);
        }
        for (t, wet) in [
            (8.1, false),
            (8.2, true),
            (8.3, true),
            (8.4, false),
            (9.4, false),
            (10.1, true),
        ] {
            sail(&mut history, t, 5. + 4. * t, 4., [wet, true]);
        }
        let latest = releases(&mut history, 10.5, 47., 4.);
        for age in [2.2, 2.3] {
            assert!(
                latest
                    .tracks
                    .iter()
                    .any(|[stamp, _]| stamp[2] > 0. && (stamp[3] - age).abs() < 1e-5),
                "missing short run at age {age}"
            );
        }
    }

    #[test]
    fn prior_release_ages_in_place_until_the_foam_has_faded() {
        let mut history = History::default();
        let first = releases(&mut history, 0., 5., 4.);
        releases(&mut history, 0.5, 7., 4.);
        for second in 1..=10 {
            let time = f64::from(second);
            let frame = sail(&mut history, time, 5. + 4. * time, 4., [false, true]);
            assert_eq!(frame.stern[0][2], 0.);
            assert!(frame.stern[1][2] > 0.);
            if second <= 9 {
                assert_eq!(frame.tracks[3][0][..3], first.stern[0][..3]);
                assert_eq!(frame.tracks[3][0][3], second as f32);
            }
        }
        let faded = sail(&mut history, 11., 49., 4., [false, true]);
        assert!(faded.tracks.iter().all(|pair| pair[0] == [0.; 4]));
        assert!(faded.tracks.iter().all(|pair| pair[1][2] > 0.));
    }
}
