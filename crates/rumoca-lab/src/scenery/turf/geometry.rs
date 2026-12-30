//! Pack the Modelica blade profile once per style, then translate copies at each root.
use super::{Key, TurfPatch, Window};
use crate::projection::scene_projection;

scene_projection!(blade, "turf_blade");
scene_projection!(plant, "turf_plant");

pub(super) struct Root {
    pub x: f32,
    pub z: f32,
    pub y: f32,
    pub masked: bool,
    style: usize,
}

pub(super) fn roots((x, z): Key, window: &Window) -> Vec<Root> {
    let n = window.steps;
    let pitch = f64::from(window.side) / f64::from(n);
    (0..n * n)
        .map(|i| {
            let column = f64::from(x) * f64::from(n) + f64::from(i % n);
            let row = f64::from(z) * f64::from(n) + f64::from(i / n);
            let [u, v, style] =
                plant::sample(&[column, row], ["offsetX", "offsetZ", "style"]).expect("Turf.Plant");
            Root {
                x: ((column + u) * pitch) as f32,
                z: ((row + v) * pitch) as f32,
                style: style as usize,
                y: f32::NEG_INFINITY,
                masked: false,
            }
        })
        .collect()
}

fn leaf(patch: &mut TurfPatch, style: u32, leaf: u32) {
    let [
        bx,
        bz,
        dx,
        dz,
        mx,
        mz,
        tx,
        tz,
        h,
        stiff,
        nx,
        ny,
        nz,
        r,
        g,
        b,
        base,
        mid,
        tip,
        w,
        k,
    ] = blade::sample(
        &[style.into(), leaf.into()],
        [
            "baseX",
            "baseZ",
            "edgeX",
            "edgeZ",
            "midX",
            "midZ",
            "tipX",
            "tipZ",
            "height",
            "stiffness",
            "normalX",
            "normalY",
            "normalZ",
            "red",
            "green",
            "blue",
            "baseGain",
            "midGain",
            "tipGain",
            "waist",
            "knee",
        ],
    )
    .expect("Turf.Blade")
    .map(|v| v as f32);
    let offset = (patch.positions.len() / 3) as u32;
    for (x, y, z, gain) in [
        (bx - dx, 0., bz - dz, base),
        (bx + dx, 0., bz + dz, base),
        (mx - w * dx, k * h, mz - w * dz, mid),
        (mx + w * dx, k * h, mz + w * dz, mid),
        (tx, h, tz, tip),
    ] {
        patch.positions.extend([x, y, z]);
        patch.normals.extend([nx, ny, nz]);
        patch.colors.extend([r * gain, g * gain, b * gain, 1.]);
        patch.uv.extend([y, stiff]);
    }
    patch
        .indices
        .extend([0, 1, 2, 2, 1, 3, 2, 3, 4].map(|i| offset + i));
}

pub(super) fn palette(window: &Window) -> Vec<TurfPatch> {
    (0..window.styles)
        .map(|style| {
            let mut mesh = TurfPatch::default();
            for i in 0..window.leaves {
                leaf(&mut mesh, style, i);
            }
            mesh
        })
        .collect()
}

pub(super) fn emit(patch: &mut TurfPatch, roots: &[Root], styles: &[TurfPatch]) {
    let visible = roots
        .iter()
        .filter(|root| root.y.is_finite() && !root.masked);
    let count = visible.clone().count();
    let prototype = &styles[0];
    patch.positions.reserve(count * prototype.positions.len());
    patch.normals.reserve(count * prototype.normals.len());
    patch.colors.reserve(count * prototype.colors.len());
    patch.uv.reserve(count * prototype.uv.len());
    patch.indices.reserve(count * prototype.indices.len());
    for root in visible {
        let sample = &styles[root.style];
        let offset = (patch.positions.len() / 3) as u32;
        for p in sample.positions.chunks_exact(3) {
            patch
                .positions
                .extend([root.x + p[0], root.y + p[1], root.z + p[2]]);
        }
        patch.normals.extend_from_slice(&sample.normals);
        patch.colors.extend_from_slice(&sample.colors);
        patch.uv.extend_from_slice(&sample.uv);
        patch
            .indices
            .extend(sample.indices.iter().map(|i| offset + i));
    }
}
