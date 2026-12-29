//! Apply the authored cockpit impulse and the external spectator orbit to
//! each freshly evaluated camera pose. Neither accumulates across frames.
use super::{Picker, Runtime, Snapshot, enu, members};
use bevy::prelude::*;
use rumoca_lab::traffic::effects::{
    ImpactEvent, ImpactMotion, SpectatorFrame, breakup_view, impact_selection, impact_view,
};

fn response(team: &Snapshot, pair: bool, reduced: bool) -> [f32; 6] {
    let arena = &team.arena;
    let subject = &arena.pilots()[team.focus];
    let time = arena.elapsed();
    let mut impact = [0.; 3];
    let mut seen = 0.;
    for e in arena.events() {
        let burst = e.kind == "burst";
        let event = ImpactEvent {
            id: e.id.into(),
            seen,
            plane: e.plane as f64,
            focus: team.focus as f64,
            part: e.part.map_or(-1., |p| p as f64),
            spark: (e.kind == "spark").into(),
            burst: burst.into(),
        }
        .project();
        seen = event.nextSeen;
        if event.selected > 0.
            && let Some(part) = e.part
            && let Some([strength, side]) =
                impact_selection(burst, part, impact[1], e.time - impact[0])
        {
            impact = [e.time, strength, side];
        }
    }
    let integrity = subject.components.into_iter().min().unwrap_or(100);
    impulse(time, impact, subject.health, integrity, pair, reduced)
}

fn impulse(
    time: f64,
    impact: [f64; 3],
    health: u8,
    integrity: u8,
    pair: bool,
    reduced: bool,
) -> [f32; 6] {
    let motion = ImpactMotion {
        elapsed: time,
        started: impact[0],
        strength: impact[1],
        health: health.into(),
        integrity: integrity.into(),
        reduced: reduced.into(),
        sharedView: pair.into(),
    }
    .project();
    if motion.enabled <= 0. {
        return [0.; 6];
    }
    impact_view(
        time,
        [
            motion.age,
            impact[1],
            impact[2],
            health as f64,
            integrity as f64,
        ],
    )
}

fn spectator(team: &Snapshot, reduced: bool) -> Option<Transform> {
    let frame = SpectatorFrame {
        elapsed: team.arena.elapsed(),
        since: if team.watching { team.since } else { -1. },
        health: team.arena.pilots()[team.focus].health.into(),
        reduced: reduced.into(),
    }
    .project();
    if frame.watching <= 0. {
        return None;
    }
    let body = team.planes[team.focus].body;
    let target = enu(body.position);
    let (east, north) = body.heading.sin_cos();
    let orbit = breakup_view([
        frame.age,
        if frame.live > 0. { -1. } else { 0. },
        east,
        north,
        0.,
        body.height,
        team.focus as f64,
    ]);
    let eye = Vec3::new(orbit[6], orbit[8], -orbit[7]);
    Some(Transform::from_translation(target + eye).looking_at(target, Vec3::Y))
}

#[derive(Default)]
pub(super) struct Track {
    prior: Option<(usize, f64, [f64; 3])>,
}

impl Track {
    fn pair(
        &mut self,
        team: &Snapshot,
        camera: &Transform,
        aspect: f32,
        gaze: Vec2,
    ) -> Option<Transform> {
        let prior = self.prior.take();
        let target = team.arena.pilots()[team.focus].target?;
        if team.arena.pilots().get(target)?.health == 0 {
            return None;
        }
        let elapsed = team.arena.elapsed();
        let (_, previous, direction) = prior
            .filter(|(focus, _, _)| *focus == team.focus)
            .unwrap_or((team.focus, -1., [0.; 3]));
        let mut row = [0.; 17];
        row[..3].copy_from_slice(&team.planes.get(team.focus)?.pose[..3]);
        row[3..6].copy_from_slice(&team.planes.get(target)?.pose[..3]);
        row[6..9].copy_from_slice(&camera.translation.as_dvec3().to_array());
        row[9..12].copy_from_slice(&direction);
        row[12..].copy_from_slice(&[
            elapsed,
            previous,
            aspect.into(),
            gaze.x.into(),
            gaze.y.into(),
        ]);
        let Some([x, y, z, cx, cy, cz, ax, ay, az]) =
            rumoca_lab::traffic::effects::duel_frame(&row)
        else {
            self.prior = prior;
            return None;
        };
        self.prior = Some((team.focus, elapsed, [x, y, z]));
        let eye = Vec3::new(cx as f32, cy as f32, cz as f32);
        let aim = Vec3::new(ax as f32, ay as f32, az as f32);
        Some(Transform::from_translation(eye).looking_at(aim, Vec3::Y))
    }
}

pub(super) fn update(
    s: Res<Picker>,
    runtime: Res<Runtime>,
    look: Res<super::super::view::Look>,
    pad: Res<super::super::pad::Pad>,
    mut track: Local<Track>,
    camera: Single<(&mut Transform, &Projection), With<super::super::SimulationCamera>>,
) {
    let Some(team) = members(&s, &runtime) else {
        track.prior = None;
        return;
    };
    let (mut camera, projection) = camera.into_inner();
    if look.pair() {
        if let Projection::Perspective(lens) = projection
            && let Some(pose) = track.pair(team, &camera, lens.aspect_ratio, pad.controller.look)
        {
            *camera = pose;
        }
    } else {
        track.prior = None;
    }
    if !s.paused
        && s.overlay.view == 0
        && let Some(orbit) = spectator(team, s.reduced_motion)
    {
        *camera = orbit;
    }
    let [pitch, yaw, roll, x, y, z] = response(team, look.pair(), s.reduced_motion);
    let displacement = camera.rotation * Vec3::new(x, y, z);
    camera.translation += displacement;
    camera.rotation *= Quat::from_euler(EulerRot::XYZ, pitch, yaw, roll);
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::launch::session::formation::Airframe;
    use rumoca_lab::traffic::arena::{Aircraft, Arena};

    #[test]
    fn reduced_motion_cuts_both_impact_and_persistent_damage_vibration() {
        for (hit, health) in [([1., 1., -1.], 100), ([0.; 3], 40)] {
            assert_ne!(impulse(1.1, hit, health, 100, false, false), [0.; 6]);
            assert_eq!(impulse(1.1, hit, health, 100, false, true), [0.; 6]);
        }
    }

    #[test]
    fn reduced_motion_keeps_the_spectator_follow_without_the_orbit() {
        let body = Aircraft {
            height: 200.,
            position: [0., 0., 200.],
            ..default()
        };
        let mut arena = Arena::new(&[1], false).unwrap();
        arena.advance(0.1, &[body]).unwrap();
        let plane = Airframe {
            body,
            name: String::new(),
            terrain_alert: false,
            pose: [0.; 7],
            links: Vec::new(),
            flow: Vec::new(),
        };
        let mut team = Snapshot::new(arena, vec![plane], 0, Some(0.));
        let steady = spectator(&team, true).unwrap();
        assert_ne!(spectator(&team, false).unwrap(), steady);
        team.since = team.arena.elapsed();
        assert_eq!(spectator(&team, false).unwrap(), steady);
    }
}
