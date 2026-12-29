//! Plot committed game positions in the same north-up or track-up projection as the terrain.
use super::{
    ChartView, Reader,
    drawing::{Color, DARK, Image, WHITE, ink},
    instruments::ChartContact,
    panel::{
        AIRCRAFT_SIZE, CONTACTS, FRIENDLY, GAME_SIGNAL, OPPOSING, ROSE, TRAIL_COLORS, TRAIL_LENGTH,
        TRAILS,
    },
};

fn symbol(img: &mut Image, x: f32, y: f32, angle: f32, color: Color, clipped: bool) {
    let plane = super::instruments::Horizon {
        origin: [x, y],
        bank: -angle,
        aspect: 1.,
    };
    let size = AIRCRAFT_SIZE / 32.;
    let point = |a: f32, b: f32| plane.point(size * a, size * b);
    for (width, pen) in [(9., DARK), (5., color)] {
        let mut stroke = |a, b| img.line(a, b, width * size, pen);
        if clipped {
            stroke(point(-9., 4.), point(0., -6.));
            stroke(point(0., -6.), point(9., 4.));
        } else {
            stroke(point(0., -16.), point(0., 14.));
            stroke(point(-14., 4.), point(0., -4.));
            stroke(point(0., -4.), point(14., 4.));
            stroke(point(-6., 14.), point(0., 11.));
            stroke(point(0., 11.), point(6., 14.));
        }
    }
}

pub(super) fn chart(img: &mut Image, read: &Reader<'_>, view: ChartView) {
    if read(GAME_SIGNAL) < 0.5 || view.radius <= 0. {
        return;
    }
    let project = |east: &str, north: &str, heading: &str| {
        ChartContact::Input {
            east: read(east),
            north: read(north),
            heading: read(heading),
            radius: view.radius,
            rotation: view.rotation,
            x: ROSE.x,
            y: ROSE.y,
            pixels: ROSE.radius,
            clipX: ROSE.clipX,
            clipY: ROSE.clipY,
            trail: TRAIL_LENGTH,
        }
        .project()
    };
    for [side, east, north, heading, selected] in CONTACTS {
        let color = match read(side) {
            1. => ink(FRIENDLY),
            2. => ink(OPPOSING),
            _ => continue,
        };
        let p = project(east, north, heading);
        if read(selected) > 0. {
            img.circle(p.px, p.py, AIRCRAFT_SIZE * 0.72, 3., WHITE);
        }
        symbol(img, p.px, p.py, p.angle, color, p.clipped > 0.);
    }
    for [side, east, north, heading] in TRAILS {
        let color = match read(side) {
            1. => ink(TRAIL_COLORS[0]),
            2. => ink(TRAIL_COLORS[1]),
            _ => continue,
        };
        let p = project(east, north, heading);
        if p.clipped > 0. {
            continue;
        }
        let (x, y) = (p.px, p.py);
        let tail = [p.tailX, p.tailY];
        for (width, pen) in [(9., DARK), (4., color)] {
            img.line([x, y], tail, width, pen);
            img.circle(x, y, 4., width, pen);
        }
    }
}
