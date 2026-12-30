//! Architectural priors for display only. One style and palette per building.
use super::{Building, Draw, Facade, Finish, quad};

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Style {
    House,
    Masonry,
    Ribbon,
    Curtain,
}

#[derive(Clone, Copy, Default)]
pub(crate) struct Palette {
    pub wall: [f32; 3],
    pub trim: [f32; 3],
    pub glass: [f32; 3],
}

impl Style {
    pub(crate) fn select(
        urban: bool,
        area: f64,
        [height, eaves]: [f64; 2],
        [district, tint]: [u8; 2],
        [parcel, variation]: [u8; 2],
        program: u8,
    ) -> (Self, Palette) {
        let [style, r, g, b, tr, tg, tb, gr, gg, gb] = crate::rules::facade_layout::evaluate([
            f64::from(urban),
            area,
            height,
            eaves,
            district.into(),
            parcel.into(),
            tint.into(),
            variation.into(),
            program.into(),
        ])
        .map(|v| v as f32);
        let style = [Self::House, Self::Masonry, Self::Ribbon, Self::Curtain][style as usize];
        (
            style,
            Palette {
                wall: [r, g, b],
                trim: [tr, tg, tb],
                glass: [gr, gg, gb],
            },
        )
    }

    pub(super) fn masonry(self) -> bool {
        matches!(self, Self::House | Self::Masonry)
    }
}

pub(super) struct Details {
    pub canopy: u8,
    pub blade: bool,
    pub glass_bottom: f32,
    pub paint: [f32; 3],
    pub hip: bool,
}

impl Building {
    pub(super) fn details(&self, width: f32, lobby: f32) -> Details {
        let [canopy, blade, glass_bottom, r, g, b, hip] = crate::rules::facade_details::evaluate([
            self.style as u8 as f64,
            width.into(),
            lobby.into(),
            (self.seed % 6) as f64,
            ((self.seed >> 8) % 4) as f64,
        ])
        .map(|v| v as f32);
        Details {
            canopy: canopy as u8,
            blade: blade > 0.,
            glass_bottom,
            paint: [r, g, b],
            hip: hip > 0.,
        }
    }
}

pub(super) struct Bays {
    pub columns: usize,
    pub floors: usize,
    lobby: f32,
    upper: usize,
    shops: usize,
    pairs: usize,
    mullions: usize,
    margin: f32,
    gap: f32,
    pub door: f32,
    pub depth: f32,
}

impl Bays {
    /// A wall is split across the diagonal from the foot of its first
    /// post to the top of its second. Both triangles use those same posts.
    pub(super) fn grid(b: &Building, [a, p, q]: super::Triangle) -> Option<[[f32; 2]; 3]> {
        if a[2] != b.base - super::WALL_DROP || b.airside() {
            return None;
        }
        let lower = a[2] == p[2];
        let c = if lower { q } else { p };
        let width = super::planar_length(c[0] - a[0], c[1] - a[1]);
        let height = c[2] - b.base;
        if crate::rules::facade_front::evaluate([width.into(), height.into(), 0., 0.])[0] < 1. {
            return None;
        }
        let layout = Self::new(b.style, width, height);
        let [u0, v0, u1, v1] = crate::rules::facade_grid::evaluate([
            a[0].into(),
            a[1].into(),
            b.style as u8 as f64,
            layout.columns as f64,
            layout.floors as f64,
            layout.pairs as f64,
            layout.mullions as f64,
            layout.upper as f64,
        ])
        .map(|v| v as f32);
        Some(if lower {
            [[u0, v0], [u1, v0], [u1, v1]]
        } else {
            [[u0, v0], [u1, v1], [u0, v1]]
        })
    }

    pub(super) fn new(style: Style, width: f32, height: f32) -> Self {
        let [
            _,
            columns,
            floors,
            lobby,
            upper,
            shops,
            pairs,
            mullions,
            margin,
            gap,
            door,
            depth,
        ] = crate::rules::facade_bays::evaluate([
            style as u8 as f64,
            0.,
            0.,
            0.,
            0.,
            width.into(),
            height.into(),
        ])
        .map(|v| v as f32);
        Self {
            columns: columns as usize,
            floors: floors as usize,
            lobby,
            upper: upper as usize,
            shops: shops as usize,
            pairs: pairs as usize,
            mullions: mullions as usize,
            margin,
            gap,
            door,
            depth,
        }
    }
}

impl Facade {
    pub(super) fn commercial(&self, draw: &mut Draw<'_>, height: f32, b: &Building, entry: bool) {
        let layout = Bays::new(b.style, self.width, height);
        let Bays {
            upper,
            lobby,
            pairs,
            ..
        } = layout;
        let curtain = b.style == Style::Curtain;
        if entry {
            self.storefront(draw, b, &layout);
        } else if b.style == Style::Masonry {
            self.paired(draw, 0., lobby, 1, false, pairs);
        } else {
            self.bands(draw, 0., lobby, 1, curtain, &layout);
        }
        if upper == 0 {
            return;
        }
        if b.style == Style::Masonry {
            self.paired(draw, lobby, height, upper, entry, pairs);
        } else {
            self.bands(draw, lobby, height, upper, curtain, &layout);
        }
    }

    fn paired(
        &self,
        draw: &mut Draw<'_>,
        start: f32,
        end: f32,
        floors: usize,
        front: bool,
        columns: usize,
    ) {
        let pitch = (end - start) / floors as f32;
        let bay = self.width / columns as f32;
        let half = (bay * 0.3).min(1.38);
        for i in 0..columns * floors {
            let x = bay * ((i % columns) as f32 + 0.5);
            let low = start + pitch * ((i / columns) as f32 + 0.19);
            let high = low + 0.58 * pitch;
            quad(draw, Finish::Glass, self.panel(x, half, low, high, 0.035));
            quad(draw, Finish::Inset, self.panel(x, 0.082, low, high, 0.061));
            quad(
                draw,
                Finish::Trim,
                self.panel(x, half + 0.10, high, high + 0.12, 0.044),
            );
            if front {
                self.ledge(draw, x, half + 0.14, low - 0.12, 0.12, 0.18);
            }
        }
        self.ledge(
            draw,
            self.width / 2.,
            self.width / 2.,
            end - 0.32,
            0.16,
            0.22,
        );
    }

    // Each pair of mullions gets its own room coordinates and light seed.
    fn bands(
        &self,
        draw: &mut Draw<'_>,
        start: f32,
        end: f32,
        floors: usize,
        curtain: bool,
        layout: &Bays,
    ) {
        let x = 0.5 * self.width;
        let half = x - layout.margin;
        let pitch = (end - start) / floors as f32;
        let gap = layout.gap;
        for floor in 0..floors {
            let base = start + floor as f32 * pitch;
            let low = base + gap * pitch;
            let high = base + (1. - 0.55 * gap) * pitch;
            let bay = half * 2. / layout.mullions as f32;
            for i in 0..layout.mullions {
                let center = x - half + (i as f32 + 0.5) * bay;
                quad(
                    draw,
                    Finish::Glass,
                    self.panel(center, bay / 2., low, high, 0.052),
                );
            }
            quad(draw, Finish::Inset, self.panel(x, half, base, low, 0.036));
            if !curtain {
                self.ledge(draw, x, half + 0.19, low - 0.12, 0.12, 0.21);
            }
        }
        let columns = layout.mullions;
        for i in 0..=columns {
            let at = x - half + 2. * half * i as f32 / columns as f32;
            let rib = self.panel(at, 0.047, start, end, if curtain { 0.165 } else { 0.075 });
            quad(draw, Finish::Trim, rib);
            if !curtain {
                continue;
            }
            let back = self.panel(at, 0.047, start, end, 0.);
            for [a, b] in [[1, 2], [2, 3], [3, 0]] {
                quad(draw, Finish::Inset, [back[a], back[b], rib[b], rib[a]]);
            }
        }
    }

    fn storefront(&self, draw: &mut Draw<'_>, b: &Building, layout: &Bays) {
        let (bays, height) = (layout.shops, layout.lobby);
        let details = b.details(self.width, height);
        let bay = self.width / bays as f32;
        let door = bays / 2;
        for i in 0..bays {
            let x = (i as f32 + 0.5) * bay;
            if i == door {
                self.entrance(draw, x, height, true, &details, layout.depth);
            } else {
                self.frontage_window(draw, x, bay, height, true);
            }
        }
        if details.canopy == 0 {
            return;
        }
        let center = (door as f32 + 0.5) * bay;
        let half = (self.width - center - 0.2).min(8.);
        if details.canopy == 1 {
            let [a, b, c, d] = self.panel(center, half, 2.76, 2.97, 1.10);
            let [l, r, ..] = self.panel(center, half, 3.43, 3.48, 0.);
            quad(draw, Finish::Door, [a, b, c, d]);
            quad(draw, Finish::Door, [d, c, r, l]);
            quad(draw, Finish::Inset, [a, l, r, b]);
            draw(Finish::Door, [l, a, d]);
            draw(Finish::Door, [r, c, b]);
        } else {
            self.ledge(draw, center, half, 3.13, 0.16, 1.3);
        }
        if details.blade {
            // A blank projecting blade sign. There is no surveyed tenant data.
            let x = center - 1.44;
            let front = self.panel(x, 0.048, 2.28, 2.77, 0.89);
            let back = self.panel(x, 0.048, 2.28, 2.77, 0.);
            quad(draw, Finish::Trim, front);
            for i in 0..4 {
                let j = (i + 1) % 4;
                quad(draw, Finish::Door, [back[i], back[j], front[j], front[i]]);
            }
        }
    }
}
