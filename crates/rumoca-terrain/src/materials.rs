//! Three-metre repeats for building and street meshes. Courses run along U and
//! standing seams along V. Surface relief is in texels (11.72 mm each).

const SIZE: usize = 256;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Finish {
    Shingles,
    Brick,
    Metal,
    Asphalt,
    Concrete,
    #[cfg(terrain_survey)]
    Pavers,
    #[cfg(terrain_survey)]
    Coating,
}

impl Finish {
    #[cfg(terrain_survey)]
    pub(crate) const COUNT: usize = Self::Coating as usize + 1;
    #[cfg(not(terrain_survey))]
    pub(crate) const COUNT: usize = Self::Concrete as usize + 1;
}

struct Sample {
    tone: f32,
    height: f32,
    roughness: f32,
    metalness: f32,
}

fn variation(x: u32, y: u32) -> f32 {
    let v = x.wrapping_mul(0x9e3779b1) ^ y.wrapping_mul(0x85ebca77);
    let v = (v ^ (v >> 16)).wrapping_mul(0x7feb352d);
    ((v ^ (v >> 15)) >> 8) as f32 / 8388608. - 1.
}

fn smooth(t: f32) -> f32 {
    let t = t.clamp(0., 1.);
    t * t * (3. - 2. * t)
}

// Wrap the noise lattice itself so streaks continue across repeat boundaries.
pub(crate) fn noise([u, v]: [f32; 2], cols: u32, rows: u32) -> f32 {
    let (x, y) = (u * cols as f32, v * rows as f32);
    let row = |j| {
        let sample = |i| variation(i % cols, j % rows);
        let a = sample(x as u32);
        a + smooth(x.fract()) * (sample(x as u32 + 1) - a)
    };
    let a = row(y as u32);
    a + smooth(y.fract()) * (row(y as u32 + 1) - a)
}

// Return distance to the nearest joint, distance below the upper edge, and
// the tone variation shared by this entire brick or shingle.
fn course([u, v]: [f32; 2], cols: u32, rows: u32, stagger: f32) -> (f32, f32, f32) {
    let y = (v * rows as f32 + 0.35) % rows as f32;
    let row = y as u32;
    let offset = 0.5 * (row % 2) as f32 + stagger * variation(row, 352);
    let x = u * cols as f32 + offset + 0.21;
    let joint = x.fract().min(1. - x.fract()) * SIZE as f32 / cols as f32;
    let down = y.fract() * SIZE as f32 / rows as f32;
    (joint, down, variation(x as u32 % cols, row))
}

fn shingles(uv: [f32; 2], grain: f32) -> Sample {
    // The exposed edges are slightly uneven. Vary the tab widths without
    // shifting a joint independently of its neighbour.
    let warped = [
        uv[0] + 0.006 * noise(uv, 9, 8),
        uv[1] + 0.0024 * noise(uv, 11, 19),
    ];
    let (joint, down, tab) = course(warped, 10, 22, 0.14);
    let pitch = SIZE as f32 / 22.;
    let weather = noise(uv, 31, 8);
    let split = smooth(1.06 - joint + 0.18 * grain) * smooth(down / 4.);
    let overlap = smooth(1. - down / 2.65);
    let lip = smooth(1. - (pitch - down) / 1.15);
    Sample {
        tone: 232. + 16. * tab + 15. * weather + 15. * grain - 69. * overlap - 53. * split
            + 9. * lip,
        height: 0.39 * down / pitch + 0.12 * lip - 0.24 * split + 0.043 * grain,
        roughness: 216. + 9. * tab - 11. * weather + 16. * overlap,
        metalness: 0.,
    }
}

fn brick(uv: [f32; 2], grain: f32) -> Sample {
    let (joint, down, clay) = course(uv, 15, 40, 0.02);
    let bed = down.min(SIZE as f32 / 40. - down);
    let texture = noise(uv, 59, 62);
    let face = smooth((joint.min(bed) - 0.08 + 0.23 * texture) / 0.95);
    // Occasional darker fired bricks in a running bond, with recessed mortar.
    let fired = 215. + clay * 17. - 26. * smooth((-clay - 0.78) * 5.);
    Sample {
        tone: 247. + face * (fired - 247. + 13. * texture) + 8. * grain,
        height: 0.6 * face + 0.093 * texture,
        roughness: 232. - face * (27. - 12. * clay + 9. * texture),
        metalness: 0.,
    }
}

fn metal([u, v]: [f32; 2]) -> Sample {
    let x = (u * 6. + 0.11) % 6.;
    let joint = x.fract().min(1. - x.fract()) * SIZE as f32 / 6.;
    let fold = smooth((1.62 - joint) / 1.28);
    let bead = smooth(1. - (joint - 12.).abs() / 1.6);
    let runoff = noise([u, v], 106, 5);
    let patina = noise([u, v], 23, 8);
    let dirt = smooth((4. - joint) / 3.) * (1. - fold);
    let wear = smooth(0.37 + 0.28 * runoff + 0.42 * patina + 0.5 * dirt);
    Sample {
        tone: 233. + 6. * variation(x as u32, 34) - 21. * wear - 26. * dirt + 9. * fold,
        height: 2.1 * fold + 0.23 * bead + 0.21 * patina + 0.11 * noise([u, v], 61, 42),
        roughness: 112. + 58. * wear + 20. * dirt,
        metalness: 222. - 67. * wear,
    }
}

// The aggregate projects above the tar binder. Dark pits and a few lighter
// stone faces give the coarse and fine grain different optical responses.
fn asphalt(uv: [f32; 2], grain: f32) -> Sample {
    let wear = noise(uv, 6, 5) + 0.55 * noise(uv, 19, 21);
    let aggregate = noise(uv, 137, 149);
    let stone = smooth((aggregate + 0.4 * grain - 0.32) * 2.5);
    let pore = smooth((-grain - 0.3 * aggregate - 0.77) * 4.);
    Sample {
        tone: 222. + 13. * wear + 16. * aggregate + 18. * grain + 17. * stone - 44. * pore,
        height: 0.075 * grain + 0.14 * aggregate + 0.16 * stone - 0.2 * pore,
        roughness: 209. + 12. * wear - 30. * stone + 34. * pore + 12. * grain,
        metalness: 0.,
    }
}

fn concrete(uv: [f32; 2], grain: f32) -> Sample {
    let mottling = noise(uv, 5, 7) + 0.65 * noise(uv, 23, 20);
    let grit = noise(uv, 107, 113);
    let pinhole = smooth((-grain - 0.32 * grit - 0.94) * 6.);
    let worn = smooth((mottling - 0.36) * 1.8);
    Sample {
        tone: 230. + 11. * mottling + 10. * grit + 12. * grain - 56. * pinhole,
        height: 0.05 * grain + 0.059 * grit - 0.28 * pinhole,
        roughness: 221. - 26. * worn + 15. * grit + 18. * pinhole,
        metalness: 0.,
    }
}

#[cfg(terrain_survey)]
fn pavers(uv: [f32; 2], grain: f32) -> Sample {
    // 200 x 100 mm clay pavers. Mortar stays recessed across repeat seams.
    let (joint, down, clay) = course(uv, 15, 30, 0.);
    let inset = joint.min(down.min(SIZE as f32 / 30. - down));
    let grit = noise(uv, 102, 98);
    let face = smooth((inset - 0.12 + grit * 0.16) / 0.95);
    // The joints cover about a fifth of the repeat. The normal map supplies
    // their recess shading, so the neutral albedo needs only a modest contrast.
    let mortar = 184.;
    let tone = 222. + 24. * clay + 10. * noise(uv, 35, 41);
    Sample {
        tone: mortar + face * (tone - mortar) + 11. * grain,
        height: 0.68 * face + 0.063 * grain + 0.09 * grit,
        roughness: 229. - face * (30. + 16. * clay) + 11. * grit,
        metalness: 0.,
    }
}

#[cfg(terrain_survey)]
fn coating(uv: [f32; 2], grain: f32) -> Sample {
    let weathering = noise(uv, 21, 13);
    let scratch = smooth((-grain - 0.32 * weathering - 0.98) * 7.);
    Sample {
        tone: 229. + weathering * 10. + grain * 7. - scratch * 63.,
        height: 0.04 * grain - 0.17 * scratch,
        roughness: 155. + weathering * 27. + scratch * 44.,
        metalness: 0.,
    }
}

fn sample(finish: Finish, x: usize, y: usize) -> Sample {
    let uv = [x, y].map(|i| (i as f32 + 0.5) / SIZE as f32);
    let grain = variation(x as u32, y as u32);
    match finish {
        Finish::Shingles => shingles(uv, grain),
        Finish::Brick => brick(uv, grain),
        Finish::Metal => metal(uv),
        Finish::Asphalt => asphalt(uv, grain),
        Finish::Concrete => concrete(uv, grain),
        #[cfg(terrain_survey)]
        Finish::Pavers => pavers(uv, grain),
        #[cfg(terrain_survey)]
        Finish::Coating => coating(uv, grain),
    }
}

// Centred differences wrap on both axes. Green points along the glTF
// bitangent (+V, downslope). Quantize slopes before normalizing for PNG size.
fn normal(tile: &[Sample], x: usize, y: usize) -> [u8; 3] {
    let z = |col: usize, row: usize| tile[(row % SIZE) * SIZE + col % SIZE].height;
    let dx = z(x + SIZE - 1, y) - z(x + 1, y);
    let dy = z(x, y + SIZE - 1) - z(x, y + 1);
    let [a, b] = [dx, dy].map(|v| (v * 16.).round() / 32.);
    let scale = 127.5 / (a * a + b * b + 1.).sqrt();
    [a, b, 1.].map(|v| (127.5 + v * scale).round() as u8)
}

pub(crate) fn png(rgb: Vec<u8>, side: usize) -> Vec<u8> {
    // Specify the IDAT codec explicitly. Feature unification with native
    // archive readers can otherwise change the deflater and every mesh hash.
    let mut rows = Vec::with_capacity(rgb.len() + side);
    for scanline in rgb.chunks_exact(3 * side) {
        rows.push(0); // PNG filter None
        rows.extend_from_slice(scanline);
    }
    let compressed = miniz_oxide::deflate::compress_to_vec_zlib(&rows, 9);
    let mut bytes = Vec::new();
    let mut encoder = png::Encoder::new(&mut bytes, side as u32, side as u32);
    encoder.set_color(png::ColorType::Rgb);
    let mut writer = encoder.write_header().expect("in-memory material header");
    writer
        .write_chunk(png::chunk::IDAT, &compressed)
        .expect("in-memory material data");
    writer.finish().expect("in-memory material PNG");
    bytes
}

/// RGB8 PNGs in glTF order: neutral sRGB multiplier, tangent-space normal,
/// then linear roughness (G) and metalness (B).
pub fn maps(finish: Finish) -> [Vec<u8>; 3] {
    let tile: Vec<_> = (0..SIZE * SIZE)
        .map(|i| sample(finish, i % SIZE, i / SIZE))
        .collect();
    let mut maps = std::array::from_fn(|_| Vec::with_capacity(3 * SIZE * SIZE));
    let quantize = |v: f32, step: f32| ((v / step).round() * step) as u8;
    for (i, s) in tile.iter().enumerate() {
        maps[0].extend([quantize(s.tone, 3.); 3]);
        maps[1].extend(normal(&tile, i % SIZE, i / SIZE));
        maps[2].extend([255, quantize(s.roughness, 8.), quantize(s.metalness, 8.)]);
    }
    maps.map(|map| png(map, SIZE))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn check_set(finish: Finish) -> usize {
        let encoded = maps(finish);
        let size = encoded.iter().map(Vec::len).sum();
        let [color, relief, response] = encoded.map(|png| {
            let image = image::load_from_memory_with_format(&png, image::ImageFormat::Png).unwrap();
            assert_eq!(image.color(), image::ColorType::Rgb8);
            assert_eq!((image.width(), image.height()), (256, 256));
            image.into_rgb8()
        });
        assert!(color.pixels().all(|p| p[0] == p[1] && p[1] == p[2]));
        let mean = color.pixels().map(|p| u32::from(p[0])).sum::<u32>() / (SIZE * SIZE) as u32;
        assert!((210..=235).contains(&mean), "{finish:?} mean tone {mean}");
        assert!(relief.pixels().all(|p| {
            let n = p.0.map(|c| f32::from(c) / 127.5 - 1.);
            let squared_length: f32 = n.iter().map(|c| c * c).sum();
            n[2] > 0. && (squared_length - 1.).abs() < 0.015
        }));
        let min_x = relief.pixels().map(|p| p[0]).min().unwrap();
        assert!(min_x < 115, "{finish:?} minimum normal X byte {min_x}");
        assert!(
            response
                .pixels()
                .all(|p| (p[2] > 0) == (finish == Finish::Metal))
        );
        let rough = response.pixels().map(|p| p[1]);
        assert!(rough.clone().max().unwrap() - rough.min().unwrap() > 25);
        size
    }

    #[test]
    fn neutral_rgb_normal_and_metallic_roughness_fit_in_the_shared_budget() {
        let sets = [Finish::Brick, Finish::Shingles, Finish::Metal];
        let bytes: usize = sets.into_iter().map(check_set).sum();
        assert!(bytes < 300_000, "Nine PNGs encoded to {bytes} bytes");
    }

    #[test]
    fn road_and_walk_surfaces_have_distinct_nonmetallic_relief() {
        check_set(Finish::Asphalt);
        check_set(Finish::Concrete);
        check_set(Finish::Pavers);
        check_set(Finish::Coating);
        assert_ne!(maps(Finish::Asphalt), maps(Finish::Concrete));
    }

    #[test]
    fn raised_texel_faces_outward_across_both_repeat_edges() {
        let mut tile: Vec<_> = (0..SIZE * SIZE)
            .map(|_| sample(Finish::Brick, 0, 0))
            .collect();
        tile[0].height += 1.;
        assert!(normal(&tile, SIZE - 1, 0)[0] < 128);
        assert!(normal(&tile, 1, 0)[0] > 128);
        assert!(normal(&tile, 0, SIZE - 1)[1] < 128);
        assert!(normal(&tile, 0, 1)[1] > 128);
    }
}
