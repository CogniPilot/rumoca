//! The browser adapts the terrain hierarchy to the camera. All splits use
//! the same compiled Modelica policy, including explicit LOD comparisons.
// SPEC_0021: Exception - only compiler-generated Rust is included; template complexity is governed at its emitter.
#[allow(
    dead_code,
    unexpected_cfgs,
    non_snake_case,
    clippy::all,
    clippy::too_many_lines,
    clippy::excessive_nesting
)]
mod kernel {
    include!(concat!(env!("OUT_DIR"), "/kernel.rs"));
}

#[cfg(target_arch = "wasm32")]
mod browser;
#[cfg(target_arch = "wasm32")]
mod orbit;
#[cfg(target_arch = "wasm32")]
mod scene;

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct Tile {
    level: u8,
    x: u8,
    y: u8,
}

impl Tile {
    pub const ROOT: Self = Self {
        level: 0,
        x: 0,
        y: 0,
    };

    pub fn path(self) -> String {
        format!("{}-{}-{}.glb", self.level, self.x, self.y)
    }

    pub fn children(self) -> [Self; 4] {
        std::array::from_fn(|i| Self {
            level: self.level + 1,
            x: self.x * 2 + i as u8 % 2,
            y: self.y * 2 + i as u8 / 2,
        })
    }

    fn distance(self, view: &View) -> f64 {
        let width = view.size / f64::from(1 << self.level);
        let gap = |pos: f64, index: u8| {
            let lo = width * f64::from(index) - view.size / 2.;
            (lo - pos).max(pos - lo - width).max(0.)
        };
        gap(view.x, self.x).hypot(gap(view.z, self.y))
    }

    fn split(self, view: &View, ready: bool, previous: [f64; 2]) -> Split {
        let inputs = [
            view.size / f64::from(1 << self.level),
            view.range,
            self.distance(view),
            view.focal,
            f64::from(self.level),
            f64::from(view.selected),
            f64::from(ready),
            previous[0],
            previous[1],
            view.elapsed,
        ];
        let mut y = [0.; kernel::Y_LEN];
        kernel::refresh_algebraics(0., &mut y, &inputs).expect("finite orbit parameters");
        let output = |name| y[kernel::y_slot(name).unwrap()];
        Split {
            progress: output("progress"),
            fraction: output("fraction"),
            request: output("request") > 0.,
            target: output("target"),
        }
    }
}

pub struct View {
    pub x: f64,
    pub z: f64,
    pub size: f64,
    pub range: f64,
    pub focal: f64,
    pub selected: i8,
    pub elapsed: f64,
}

struct Split {
    progress: f64,
    fraction: f64,
    request: bool,
    target: f64,
}

#[derive(Default)]
pub struct Plan {
    pub resident: std::collections::BTreeSet<Tile>,
    fractions: std::collections::BTreeMap<Tile, [f64; 2]>,
    pub draw: std::collections::BTreeMap<Tile, [f64; 2]>,
    pub queue: Vec<Tile>,
    pub changing: bool,
}

impl Plan {
    pub fn update(&mut self, view: &View) {
        self.draw.clear();
        self.queue.clear();
        self.changing = false;
        if self.resident.contains(&Tile::ROOT) {
            self.visit(Tile::ROOT, view, 1.);
        } else {
            self.queue.push(Tile::ROOT);
        }
        self.queue
            .sort_by(|a, b| a.distance(view).total_cmp(&b.distance(view)));
    }

    fn visit(&mut self, tile: Tile, view: &View, high: f64) {
        let mut low = 0.;
        if tile.level < 3 {
            let children = tile.children();
            let ready = children.iter().all(|c| self.resident.contains(c));
            let fraction = self.fractions.entry(tile).or_default();
            let split = tile.split(view, ready, *fraction);
            *fraction = [split.progress, split.target];
            if split.request && !ready {
                self.queue
                    .extend(children.into_iter().filter(|c| !self.resident.contains(c)));
            }
            self.changing |= ready && split.target != split.progress;
            low = split.fraction * high;
            if low > 0. {
                for child in children {
                    self.visit(child, view, low);
                }
            }
        }
        if high > low {
            self.draw.insert(tile, [low, high]);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    fn camera() -> View {
        View {
            x: 0.,
            z: 0.,
            range: 150.,
            size: 1845.,
            focal: 1200.,
            selected: -1,
            elapsed: 1. / 60.,
        }
    }
    #[test]
    fn missing_child_keeps_parent_and_downloads_only_missing_quadrant() {
        let mut plan = Plan::default();
        plan.resident.insert(Tile::ROOT);
        let [a, b, c, d] = Tile::ROOT.children();
        plan.resident.extend([a, b, c]);
        plan.update(&camera());
        assert_eq!(plan.draw[&Tile::ROOT], [0., 1.]);
        assert_eq!(plan.queue, [d]);
        plan.resident.insert(d);
        plan.update(&camera());
        let split = plan.draw[&Tile::ROOT][0];
        assert!(split > 0. && split < 0.1);
        for tile in [a, b, c, d] {
            assert_eq!(plan.draw[&tile], [0., split]);
        }
    }

    #[test]
    fn zoom_and_reverse_preserve_one_owner_per_pixel() {
        let mut plan = Plan::default();
        let mut view = camera();
        view.elapsed = 3.;
        for level in [0, 1, 2, 3, 2, 0] {
            view.selected = level;
            for _ in 0..20 {
                plan.update(&view);
                plan.resident.extend(plan.queue.iter().copied());
                let mut low = 0.;
                for (tile, range) in plan.draw.iter().rev() {
                    if tile.x == 0 && tile.y == 0 {
                        assert_eq!(range[0], low);
                        low = range[1];
                    }
                }
                if !plan.draw.is_empty() {
                    assert_eq!(low, 1.);
                }
            }
            assert_eq!(plan.draw.len(), 4_usize.pow(level as u32));
            assert!(plan.draw.keys().all(|t| t.level as i8 == level));
        }
    }

    #[test]
    fn projection_prefetch_and_smoothstep() {
        let mut v = camera();
        v.range = v.size * v.focal / 850.;
        let early = Tile::ROOT.split(&v, true, [0.; 2]);
        assert!(early.request);
        assert_eq!(early.target, 0.);
        v.range = v.size * v.focal / 1100.;
        let mid = Tile::ROOT.split(&v, true, [0.; 2]);
        assert_eq!(mid.target, 1.);
        assert!(mid.fraction > 0. && mid.fraction < mid.target);
        v.range = v.size * v.focal / 1000.;
        assert_eq!(Tile::ROOT.split(&v, true, [0.3, 0.]).target, 0.);
        assert_eq!(Tile::ROOT.split(&v, true, [0.3, 1.]).target, 1.);
        v.range = 4500.;
        assert!(!Tile::ROOT.split(&v, true, [0.; 2]).request);
    }
}
