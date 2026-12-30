//! Wait for a command or the next solver release, independently of presentation.
use super::Request;
use rumoca_lab::StepPacer;
use std::{
    sync::mpsc::{Receiver, RecvTimeoutError},
    time::{Duration, Instant},
};

#[derive(Default)]
pub(super) struct Playback {
    command: Request,
    epoch: Option<Instant>,
    pacer: StepPacer,
}

impl Playback {
    pub fn next(
        &mut self,
        commands: &Receiver<Request>,
        terminal: bool,
    ) -> Option<(&Request, f64)> {
        if terminal {
            let reset = commands.iter().find(|cmd| cmd.reset)?;
            self.accept(Some(reset), Instant::now())?;
            return Some((&self.command, 0.));
        }
        loop {
            let received = match self.epoch {
                None => Some(commands.recv().ok()?),
                Some(epoch) => match commands.recv_timeout(self.pacer.wait(epoch.elapsed())) {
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

    pub fn observe(&mut self, dt: f64, elapsed: Duration) {
        self.pacer.observe(dt, elapsed.as_secs_f64());
    }

    fn accept(&mut self, received: Option<Request>, now: Instant) -> Option<f64> {
        if let Some(command) = received {
            self.command = command;
        }
        if self.command.reset || self.command.speed == 0. {
            self.epoch = None;
            self.pacer.tick(Duration::ZERO, 0.);
            return self.command.reset.then_some(0.);
        }
        let elapsed = now.duration_since(*self.epoch.get_or_insert(now));
        let dt = self.pacer.tick(elapsed, self.command.speed);
        (dt > 0.).then_some(dt)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    const PERIOD: Duration = Duration::from_nanos(16_666_667);

    #[test]
    fn terminal_frame_only_accepts_reset_or_disconnect() {
        let mut clock = Playback::default();
        let (tx, rx) = std::sync::mpsc::channel();
        tx.send(Request {
            speed: 4.,
            ..Default::default()
        })
        .unwrap();
        tx.send(Request {
            reset: true,
            ..Default::default()
        })
        .unwrap();
        drop(tx);
        let (request, step) = clock.next(&rx, true).unwrap();
        assert!(request.reset);
        assert_eq!(step, 0.);
        assert!(clock.next(&rx, true).is_none());
    }

    #[test]
    fn steps_without_a_draw_and_discards_paused_time() {
        let mut clock = Playback::default();
        let start = Instant::now();
        for _ in 0..20 {
            clock.observe(1., Duration::from_millis(1));
        }
        let command = |speed| {
            Some(Request {
                speed,
                ..Default::default()
            })
        };
        assert_eq!(clock.accept(command(1.), start), None);
        for tick in 1..=6 {
            assert_eq!(clock.accept(None, start + tick * PERIOD), Some(1. / 60.));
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
        assert!(clock.epoch.is_none());
    }
}
