//! Keep the mapped outline (including recesses and adjoining wings) at both
//! levels. The ordinary roof slicer supplies the ridge and triangle seams.
use super::{Building, Draw, Facade, Finish, Layer, Palette, Profile, Style, quad};
use crate::rules::{hangar_elevation, hangar_shell};
mod interior;
pub(super) use interior::open;

impl Building {
    pub(super) fn airside(&self) -> bool {
        matches!(self.layer, Layer::Hangar | Layer::Terminal)
    }
}

pub(crate) fn fit(b: &mut Building, program: u8) {
    let layer = match program {
        4 => Layer::Hangar,
        5 => Layer::Terminal,
        _ => return,
    };
    let Some(profile) = Profile::new(b) else {
        return;
    };
    let [red, green, blue] = b.roof;
    let [height, rise, r, g, blue_wall, tr, tg, tb, rr, rg, rb] = hangar_shell::evaluate([
        f64::from(layer == Layer::Terminal),
        profile.span.into(),
        b.height.into(),
        f64::from(b.seed.to_le_bytes()[0]) / 255.,
        red.into(),
        green.into(),
        blue.into(),
    ])
    .map(|v| v as f32);
    b.height = height;
    b.rise = rise;
    b.layer = layer;
    b.style = Style::Masonry;
    b.colors = Palette {
        wall: [r, g, blue_wall],
        trim: [tr, tg, tb],
        glass: [0.048, 0.098, 0.142],
    };
    b.roof = [rr, rg, rb];
}

impl Facade {
    pub(super) fn airfield(
        &self,
        draw: &mut Draw<'_>,
        b: &Building,
        span: f32,
        front: bool,
        near: bool,
    ) {
        let eave = b.height - b.rise;
        let terminal = b.layer == Layer::Terminal;
        let [
            bays,
            clear,
            h,
            leaves,
            _,
            lights,
            bands,
            canopy,
            reach,
            columns,
        ] = hangar_elevation::evaluate([
            f64::from(terminal),
            self.width.into(),
            eave.into(),
            span.into(),
            f64::from(front),
        ])
        .map(|v| v as f32);
        let x = self.width * 0.5;
        let panel = |bottom, top| self.panel(x, x, bottom, top, 0.035);
        quad(draw, Finish::Trim, panel(eave - 0.31, eave));
        if self.width < 2. {
            return;
        }
        quad(draw, Finish::Inset, panel(-0.18, 0.30));
        if terminal {
            self.concourse(draw, eave, bands, lights, near);
            if front && self.width > 6. {
                self.portico(draw, canopy, reach, columns, near);
            }
        } else if bays > 0. {
            let pitch = self.width / bays;
            for i in 0..bays as usize {
                let center = (i as f32 + 0.5) * pitch;
                self.fold_door(draw, center, clear, h, leaves, near);
            }
        } else if near {
            self.clerestory(draw, eave, lights);
        }
    }

    fn fold_door(&self, draw: &mut Draw<'_>, x: f32, width: f32, h: f32, leaves: f32, near: bool) {
        let half = width * 0.5;
        quad(
            draw,
            Finish::Inset,
            self.panel(x, half + 0.12, -0.09, h + 0.08, 0.06),
        );
        if !near {
            quad(draw, Finish::Door, self.panel(x, half, 0.02, h, 0.10));
            return;
        }
        self.ledge(draw, x, half + 0.19, h + 0.03, 0.23, 0.32);
        let w = width / leaves;
        for j in 0..leaves as usize {
            let mid = x - half + (j as f32 + 0.5) * w;
            let depth = 0.12 + 0.055 * (j % 2) as f32;
            quad(
                draw,
                Finish::Door,
                self.panel(mid, w * 0.5 - 0.03, 0.03, h, depth),
            );
            quad(
                draw,
                Finish::Glass,
                self.panel(mid, w * 0.42, h * 0.60, h * 0.76, depth + 0.036),
            );
            quad(
                draw,
                Finish::Trim,
                self.panel(mid, w * 0.5 - 0.03, 0.03, 0.27, depth + 0.04),
            );
        }
    }

    fn clerestory(&self, draw: &mut Draw<'_>, height: f32, lights: f32) {
        let pitch = self.width / lights;
        for i in 0..lights as usize {
            let x = (i as f32 + 0.5) * pitch;
            quad(
                draw,
                Finish::Glass,
                self.panel(x, pitch * 0.42, height * 0.65, height * 0.82, 0.07),
            );
            self.ledge(
                draw,
                i as f32 * pitch + 0.06,
                0.055,
                0.05,
                height - 0.06,
                0.135,
            );
        }
        if self.width >= 5. {
            self.ledge(draw, 1.5, 0.65, -0.05, 2.46, 0.08);
            quad(draw, Finish::Door, self.panel(1.5, 0.52, 0., 2.25, 0.12));
            quad(draw, Finish::Glass, self.panel(1.5, 0.30, 1.35, 2., 0.16));
        }
    }

    fn concourse(&self, draw: &mut Draw<'_>, height: f32, bands: f32, lights: f32, near: bool) {
        let story = height / bands;
        let x = self.width * 0.5;
        for i in 0..bands as usize {
            let h = i as f32 * story;
            quad(
                draw,
                Finish::Glass,
                self.panel(x, x * 0.94, h + story * 0.18, h + story * 0.80, 0.065),
            );
            if !near {
                continue;
            }
            self.ledge(draw, x, x * 0.98, h + story * 0.80, 0.18, 0.48);
            for j in 0..lights as usize {
                let u = (j as f32 + 0.5) * self.width / lights;
                self.ledge(draw, u, 0.095, h + 0.02, story - 0.04, 0.15);
            }
        }
    }

    fn portico(&self, draw: &mut Draw<'_>, half: f32, reach: f32, columns: f32, near: bool) {
        let center = self.width * 0.5;
        self.ledge(draw, center, half, 3.21, 0.32, reach);
        if !near {
            return;
        }
        self.ledge(draw, center, 2.12, -0.1, 2.91, 0.24);
        for dx in [-1.5, -0.5, 0.5, 1.5] {
            quad(
                draw,
                Finish::Glass,
                self.panel(center + dx, 0.45, 0.14, 2.63, 0.29),
            );
        }
        for i in 0..=columns as usize {
            let x = center + (2. * i as f32 / columns - 1.) * (half - 0.26);
            let front = self.panel(x, 0.13, -0.17, 3.21, reach - 0.11);
            let mut back = self.panel(x, 0.13, -0.17, 3.21, reach - 0.37);
            for [a, b] in [[1, 2], [3, 0]] {
                quad(draw, Finish::Inset, [back[a], back[b], front[b], front[a]]);
            }
            back.reverse();
            quad(draw, Finish::Trim, front);
            quad(draw, Finish::Trim, back);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{geometry::building, mesh::Mesh};
    #[test]
    fn hangar_door_width_and_roof_are_independent_of_lod() {
        let mut b = Building {
            outline: vec![[0., 0.], [60., 0.], [60., 14.], [0., 14.]],
            holes: vec![],
            street: Some([30., -1.]),
            base: 170.,
            layer: Layer::Whole,
            height: 18.,
            rise: 2.,
            colors: Palette::default(),
            style: Style::House,
            roof: [0.52; 3],
            seed: 41,
        };
        fit(&mut b, 4);
        assert!(b.height < 8. && b.rise > 0.);
        let side = Facade::new([0., 0., b.base], [60., 0., b.base]).unwrap();
        let doors = |near| {
            let mut x = vec![];
            side.airfield(
                &mut |f, t| {
                    if f == Finish::Door {
                        x.extend(t.map(|p| p[0]));
                    }
                },
                &b,
                14.,
                true,
                near,
            );
            x.sort_by(f32::total_cmp);
            x
        };
        let (near, far) = (doors(true), doors(false));
        assert!(near.len() > far.len() && far.len() >= 18);
        assert!((near[0] - far[0]).abs() < 0.05);
        let mut mesh = Mesh::detailed();
        building(&mut mesh, &b, true);
        assert!(mesh.houses.is_empty());
        assert!(mesh.glb().windows(13).any(|w| w == b"normalTexture"));
    }
}
