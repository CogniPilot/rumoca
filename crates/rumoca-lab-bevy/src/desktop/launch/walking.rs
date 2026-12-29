use crate::{
    runner::{Control, Reply, Stream},
    terrain::{Scenery, Surfaces},
};
use bevy::prelude::*;
use rumoca_lab_bevy::Result;
use std::time::{Duration, Instant};

pub(super) struct Walker {
    pub stream: Stream,
    pub paused: bool,
    pub status: String,
    poses: Vec<Transform>,
    grounded: bool,
    motion: String,
    timings: Option<LoopTiming>,
}

#[derive(Default)]
struct LoopTiming {
    start: Option<(Instant, f64)>,
    frames: u32,
    steps: u32,
    ground: Duration,
    runner: Duration,
}

impl Walker {
    pub fn new(stream: Stream, timings: bool) -> Self {
        Self {
            stream,
            paused: false,
            status: "Loading ground surfaces".into(),
            poses: vec![],
            grounded: false,
            motion: String::new(),
            timings: timings.then(LoopTiming::default),
        }
    }

    pub fn advance(
        &mut self,
        origin: Transform,
        scenery: &Scenery,
        surfaces: &Surfaces,
        count: usize,
    ) -> Result<Option<&[Transform]>> {
        if !self.grounded {
            let Some(ground) = scenery.ground(surfaces, &origin.into()) else {
                return Ok(None);
            };
            self.stream.send(Control::Ground(ground))?;
            self.grounded = true;
            self.status = "Starting walking policy".into();
        }
        if let Some(timing) = &mut self.timings {
            timing.frames += 1;
        }
        let Some(reply) = self.stream.poll()? else {
            return Ok(None);
        };
        self.poses = reply.frame.transforms(count)?;
        if let Some(timing) = &mut self.timings {
            timing.record(&reply);
        }
        let frame = &reply.frame;
        let motion = if frame.fallen {
            "Fell"
        } else {
            frame.motion.as_str()
        };
        if motion != self.motion {
            self.motion = motion.into();
            self.status = format!("{motion}   |   W/S walk   A/D turn\nV camera   |   R respawn");
            info!(time=frame.time, motion, pelvis=?self.poses[0].translation,"Walking policy");
        }
        Ok(Some(&self.poses))
    }
}

impl LoopTiming {
    fn record(&mut self, reply: &Reply) {
        let t = reply.frame.time;
        let (start, initial) = *self.start.get_or_insert_with(|| (Instant::now(), t));
        let wall = start.elapsed().as_secs_f64();
        if t < initial {
            *self = Self::default();
            return;
        }
        self.steps += reply.steps;
        self.ground += reply.terrain_time;
        self.runner += reply.runner_time;
        if wall < 2.0 {
            return;
        }
        let steps = f64::from(self.steps.max(1));
        info!(
            fps = f64::from(self.frames) / wall,
            realtime = (t - initial) / wall,
            simulation_time = t,
            pose_updates_per_second = steps / wall,
            terrain_ms = self.ground.as_secs_f64() * 1e3 / steps,
            runner_ms = self.runner.as_secs_f64() * 1e3 / steps,
            "Walking performance"
        );
        *self = Self {
            start: Some((Instant::now(), t)),
            ..Default::default()
        };
    }
}
