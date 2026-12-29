//! The camera supplies only a projection. The shared display draws the
//! targeting cues from its Modelica symbology and the match observations.
use super::{Runtime, Snapshot, enu};
use bevy::prelude::*;
use rumoca_lab::deck::{
    Image as Canvas,
    helmet::{self, Contact, Overlay, Symbol},
};

fn name(image: &mut Canvas, clip: Vec4, contact: &Contact, callsign: &str, lift: f32) {
    if clip.w <= 0. {
        return;
    }
    let [w, h] = image.size().map(|v| v as f32);
    let x = (clip.x / clip.w + 1.) * w * 0.5;
    let y = (1. - clip.y / clip.w) * h * 0.5 - lift;
    if !(0.0..w).contains(&x) || !(0.0..h).contains(&y) {
        return;
    }
    let color = if contact.symbol == Symbol::Friendly {
        [102, 223, 255, 255]
    } else {
        [255, 140, 105, 255]
    };
    let mut label = callsign.to_uppercase();
    if contact.distance_m >= 1000. {
        label.push_str(&format!("  {:.1} KM", contact.distance_m / 1000.));
    } else {
        label.push_str(&format!("  {:.0} M", contact.distance_m));
    }
    let width = label.len() as i32 * 9 + 14;
    let x = x.clamp(
        (width as f32 * 0.5).min(w * 0.5),
        (w - width as f32 * 0.5).max(w * 0.5),
    );
    image.rect(
        x as i32 - width / 2,
        y as i32 - 11,
        width,
        22,
        [6, 25, 35, 198],
    );
    image.text(x, y, 11., color, &label);
}

pub(in super::super) fn draw(
    image: &mut Canvas,
    runtime: &Runtime,
    team: &Snapshot,
    camera: &Camera,
    tf: &GlobalTransform,
    cockpit: bool,
    overlay: &mut Overlay,
) {
    let matrix = camera.clip_from_view() * tf.to_matrix().inverse();
    let mut contacts = Vec::with_capacity(team.planes.len());
    let viewer = &team.arena.pilots()[team.focus];
    let observer = helmet::Observer {
        seat: team.focus,
        team: viewer.team,
        target: viewer.target,
        lock: viewer.lock,
        missiles: viewer.missiles,
        armed: team.arena.armed(),
        cockpit,
    };
    let size = image.size().map(|v| v as f32);
    if cockpit && !observer.visible(viewer.health, team.arena.winner().is_some(), size) {
        return;
    }
    for (i, pilot) in team.arena.pilots().iter().enumerate() {
        let Some(c) = viewer.contacts.get(i) else {
            continue;
        };
        let cue = observer.contact(i, pilot.team, pilot.health, c.distance);
        if !cue.label && !cue.marker {
            continue;
        }
        let body = &team.planes[i];
        let clip = matrix * enu(body.body.position).extend(1.);
        let contact = Contact {
            clip: [clip.x, clip.y, clip.w],
            distance_m: c.distance as f32,
            symbol: cue.symbol,
        };
        if cue.label {
            name(image, clip, &contact, &body.name, cue.lift);
        }
        if cue.marker {
            contacts.push(contact);
        }
    }
    let forward = tf.forward();
    let heading = forward.x.atan2(-forward.z);
    let offset = heading - team.planes[team.focus].body.heading as f32;
    let flight = if cockpit {
        runtime
            .read(helmet::SPEED)
            .zip(runtime.read(helmet::ALTITUDE))
            .map(|(s, a)| [s, a])
    } else {
        None
    };
    let [width, height] = size;
    overlay.update(
        helmet::View {
            size: [width, height],
            dock: Some([width.min(500.), (height - 95.).max(0.)]),
            heading_deg: heading.to_degrees().rem_euclid(360.),
            look_deg: offset.sin().atan2(offset.cos()).to_degrees(),
            flight,
        },
        &contacts,
    );
    overlay.paint(image);
}
