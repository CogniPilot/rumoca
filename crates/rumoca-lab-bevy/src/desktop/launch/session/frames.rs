//! Hand whole samples to the camera. The solver and display have independent clocks.
use super::Reply;
use std::collections::VecDeque;

#[derive(Default)]
pub(super) struct Frames {
    ready: VecDeque<Reply>,
    resetting: bool,
}

impl Frames {
    pub fn reset(&mut self) {
        self.ready.clear();
        self.resetting = true;
    }

    pub fn offer(&mut self, next: Reply, restart: bool) {
        if restart || next.is_err() {
            self.ready.clear();
            self.resetting = false;
        }
        if self.resetting {
            return;
        }
        // Absorb a pair of completions between successive draws. Never hold
        // an old pose through a stall, a step backwards or fast-forward.
        if let (Some(Ok(last)), Ok(frame)) = (self.ready.back(), &next)
            && (frame.time <= last.time || frame.time - last.time > 1.5 / 60.)
        {
            self.ready.clear();
        }
        if self.ready.len() == 2 {
            self.ready.pop_front();
        }
        self.ready.push_back(next);
    }

    pub fn take(&mut self) -> Option<Reply> {
        self.ready.pop_front()
    }
}

#[cfg(test)]
mod tests {
    use super::super::Frame;
    use super::*;

    fn step(tick: u32) -> Reply {
        Ok(Frame {
            team: None,
            time: f64::from(tick) / 60.,
            values: vec![f64::from(tick)],
            groups: None,
            instances: Vec::new(),
            points: Vec::new(),
            boxes: Vec::new(),
            input_names: None,
            surface: None,
        })
    }

    #[test]
    fn adjacent_draws_can_use_both_samples_after_a_late_frame() {
        let mut frames = Frames::default();
        for tick in 0..4 {
            frames.offer(step(tick), false);
        }
        for tick in 2..4 {
            let frame = frames.take().unwrap().unwrap();
            assert_eq!(frame.values[0], f64::from(tick));
        }
        assert!(frames.take().is_none());
        frames.offer(step(5), false);
        frames.offer(step(25), false);
        assert_eq!(frames.take().unwrap().unwrap().values[0], 25.);
    }

    #[test]
    fn reset_discards_old_and_in_flight_samples_but_surfaces_errors() {
        let mut frames = Frames::default();
        frames.offer(step(6), false);
        frames.reset();
        frames.offer(step(7), false);
        assert!(frames.take().is_none());
        frames.offer(step(0), true);
        assert_eq!(frames.take().unwrap().unwrap().time, 0.);
        frames.reset();
        frames.offer(Err("closed".into()), false);
        assert!(frames.take().unwrap().is_err());
    }
}
