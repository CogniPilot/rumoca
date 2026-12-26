//! The simulation worker owns its clock. Presentation reads the latest completed frame.
use super::Request;
use std::{
    sync::mpsc::{Receiver, RecvTimeoutError},
    time::{Duration, Instant},
};

const PERIOD: Duration = Duration::from_nanos(16_666_667);

#[derive(Default)]
pub(super) struct Playback {
    command: Request,
    last: Option<Instant>,
}

impl Playback {
    pub fn next(&mut self, commands: &Receiver<Request>) -> Option<(&Request, f64)> {
        loop {
            let received = match self.last {
                None => Some(commands.recv().ok()?),
                Some(last) => match commands.recv_timeout(PERIOD.saturating_sub(last.elapsed())) {
                    Ok(update) => Some(update),
                    Err(RecvTimeoutError::Timeout) => None,
                    Err(RecvTimeoutError::Disconnected) => return None,
                },
            };
            if let Some(dt) = self.accept(received, Instant::now()) {
                return Some((&self.command, dt));
            }
        }
    }

    fn accept(&mut self, received: Option<Request>, now: Instant) -> Option<f64> {
        if let Some(command) = received {
            self.command = command;
        }
        if self.command.reset || self.command.speed == 0. {
            self.last = None;
            return self.command.reset.then_some(0.);
        }
        let elapsed = now.duration_since(*self.last.get_or_insert(now));
        if elapsed < PERIOD {
            return None;
        }
        self.last = Some(now);
        Some(elapsed.as_secs_f64().min(0.1) * self.command.speed)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn steps_without_a_draw_and_discards_paused_time() {
        let mut clock = Playback::default();
        let start = Instant::now();
        let command = |speed| {
            Some(Request {
                speed,
                ..Default::default()
            })
        };
        assert_eq!(clock.accept(command(1.), start), None);
        for tick in 1..=6 {
            assert_eq!(
                clock.accept(None, start + tick * PERIOD),
                Some(PERIOD.as_secs_f64())
            );
        }
        assert_eq!(clock.accept(command(0.), start + 7 * PERIOD), None);
        let resume = start + Duration::from_secs(15);
        assert_eq!(clock.accept(command(20.), resume), None);
        assert_eq!(
            clock.accept(None, resume + PERIOD),
            Some(20. * PERIOD.as_secs_f64())
        );
        let reset = Request {
            reset: true,
            ..Default::default()
        };
        assert_eq!(clock.accept(Some(reset), resume + PERIOD), Some(0.));
        assert!(clock.last.is_none());
    }
}
