use super::*;
const FIELD: [f32; 12] = [0., 1., 0., 3., 2., 0., 3., 2., 3., 0., 1., 3.];
const QUAD: [u32; 6] = [0, 1, 2, 0, 2, 3];
const DRIVE: [f32; 12] = [0., 1., 0., 1.5, 1., 0., 1.5, 1., 3., 0., 1., 3.];

fn only(turf: &mut Turf) -> TurfPatch {
    let mut patches = turf.update(1., 2., 1.);
    assert_eq!(patches.len(), 1);
    assert_eq!(patches[0].key, "0,0");
    patches.pop().unwrap()
}

#[test]
fn projected_roots_follow_slopes_and_respect_reversed_paving() {
    let mut turf = Turf::new();
    turf.add(1, "Lawn", &FIELD, &QUAD).unwrap();
    let full = only(&mut turf);
    assert!(!full.positions.is_empty());
    assert!(turf.update(2., 3., 2.).is_empty());
    turf.add(9, "Asphalt", &DRIVE, &[2, 1, 0, 3, 2, 0]).unwrap();
    let half = only(&mut turf);
    assert!(half.positions.len() < full.positions.len() / 2);
    assert!(half.positions.len() > full.positions.len() / 3);
    let n = half.positions.len() / 3;
    assert_eq!(half.colors.len(), 4 * n);
    assert_eq!(half.normals.len(), 3 * n);
    assert_eq!(half.uv.len(), 2 * n);
    assert!(half.indices.iter().all(|&i| (i as usize) < n));
    for (p, uv) in half.positions.chunks_exact(3).zip(half.uv.chunks_exact(2)) {
        if uv[0] == 0. {
            assert!(p[0] > 1.5);
            assert!((p[1] - 1. - p[0] / 3.).abs() < 0.01);
        }
    }
    turf.remove(9);
    assert_eq!(only(&mut turf).positions, full.positions);
}

#[test]
fn arrival_order_and_vertical_streaming_do_not_change_a_patch() {
    let mut turf = Turf::new();
    turf.add(1, "Lawn", &FIELD, &QUAD).unwrap();
    turf.add(2, "Concrete", &DRIVE, &QUAD).unwrap();
    let first = only(&mut turf);
    assert!(turf.update(1., 80., 1.)[0].positions.is_empty());
    assert!(turf.update(1., 84., 1.).is_empty());
    assert_eq!(only(&mut turf).positions, first.positions);
    turf.remove(1);
    assert!(only(&mut turf).positions.is_empty());
    turf.add(3, "Lawn", &FIELD, &QUAD).unwrap();
    let last = only(&mut turf);
    assert_eq!(last.positions, first.positions);
    assert_eq!(last.indices, first.indices);
    assert_eq!(last.colors, first.colors);
    turf.add(2, "Foundation", &FIELD, &QUAD).unwrap();
    assert!(only(&mut turf).positions.is_empty());
    turf.remove(2);
    assert!(!only(&mut turf).positions.is_empty());
}

#[test]
fn streaming_across_negative_cells_keeps_overlapping_patches() {
    let mut turf = Turf::new();
    let mut wide = FIELD;
    for v in wide.chunks_exact_mut(3) {
        v[0] = v[0] * 32. - 64.;
    }
    turf.add(1, "Lawn", &wide, &QUAD).unwrap();
    let patches = turf.update(-0.1, 2., 0.);
    assert_eq!(patches[0].key, "-1,0");
    assert_eq!(patches.len(), turf.window.budget);
    while turf.changed {
        assert!(turf.update(-0.1, 2., 0.).len() <= turf.window.budget);
    }
    let diff = turf.update(0.1, 2., 0.);
    assert_eq!(diff.len(), 2);
    assert!(diff.iter().any(|p| p.positions.is_empty()));
    assert!(diff.iter().all(|p| p.key != "-1,0" && p.key != "0,0"));
}

#[test]
fn a_jump_to_cruise_altitude_cancels_deferred_work() {
    let mut turf = Turf::new();
    let mut lawn = FIELD;
    for p in lawn.chunks_exact_mut(3) {
        p[0] = p[0] * 32. - 48.;
        p[2] = p[2] * 32. - 48.;
    }
    turf.add(1, "Lawn", &lawn, &QUAD).unwrap();
    let first = turf.update(1., 2., 1.);
    assert_eq!(first.len(), turf.window.budget);
    assert!(turf.changed);
    let out = turf.update(1., 500., 1.);
    assert_eq!(out.len(), first.len());
    assert!(out.iter().all(|p| p.positions.is_empty()));
    assert!(!turf.changed && turf.resident.is_empty());
}

#[test]
fn distant_and_reloaded_meshes_do_not_reupload_stationary_grass() {
    let mut turf = Turf::new();
    turf.add(1, "Lawn", &FIELD, &QUAD).unwrap();
    let full = only(&mut turf);
    assert!(!full.positions.is_empty());
    let distant = [100., 0., 100., 900., 0., 120., 100., 0., 900.];
    turf.add(2, "Asphalt", &distant, &[]).unwrap();
    assert!(turf.update(1., 2., 1.).is_empty());
    turf.remove(1);
    turf.add(3, "Lawn", &FIELD, &QUAD).unwrap();
    assert!(turf.update(1., 2., 1.).is_empty());
    assert!(Turf::accepts("Interior 12"));
    assert!(!Turf::accepts("Interior 3"));
}

#[test]
fn bad_inputs_cannot_replace_a_valid_mesh() {
    let mut turf = Turf::new();
    assert!(!Turf::accepts("Lawn sprouts"));
    turf.add(2, "Lawn", &FIELD[..9], &[]).unwrap();
    assert!(turf.add(2, "Lawn", &FIELD, &[0, 1, 4]).is_err());
    assert!(turf.add(2, "Lawn", &FIELD, &[]).is_err());
    assert!(turf.add(2, "Lawn", &[f32::NAN; 9], &[]).is_err());
    assert!(!only(&mut turf).positions.is_empty());
}

#[test]
#[ignore = "requires an assembled Lab site with the scene Wasm module and Node"]
fn staged_browser_generates_identical_mesh_buffers() {
    let mut turf = Turf::new();
    turf.add(1, "Lawn", &FIELD, &QUAD).unwrap();
    turf.add(2, "Asphalt", &DRIVE, &QUAD).unwrap();
    let mesh = only(&mut turf);
    let mut bytes = Vec::new();
    for array in [&mesh.positions, &mesh.colors, &mesh.normals, &mesh.uv] {
        bytes.extend(array.iter().flat_map(|p| p.to_le_bytes()));
    }
    bytes.extend(mesh.indices.iter().flat_map(|i| i.to_le_bytes()));
    let directory = std::path::PathBuf::from(std::env::var_os("RUMOCA_LAB_SITE").unwrap())
        .join("sim/assets/modelica-render");
    let script = r#"
      import {readFileSync} from 'node:fs';
      const {default:init,Turf}=await import('./rumoca_scene.js');
      await init({module_or_path:readFileSync('./rumoca_scene_bg.wasm')});
      const [field,drive,faces]=process.argv.slice(1).map(a=>JSON.parse(a));
      const t=new Turf();
      t.add(1,'Asphalt',Float32Array.from(drive),Uint32Array.from(faces));
      t.add(2,'Lawn',Float32Array.from(field),Uint32Array.from(faces));
      const [mesh]=t.update(1,2,1);
      for(const name of ['positions','colors','normals','uv','indices'])
        process.stdout.write(Buffer.from(mesh[name]().buffer));
      mesh.free();t.free();
    "#;
    let web = std::process::Command::new("node")
        .current_dir(directory)
        .args(["--input-type=module", "-e", script])
        .args([
            format!("{FIELD:?}"),
            format!("{DRIVE:?}"),
            format!("{QUAD:?}"),
        ])
        .output()
        .unwrap();
    assert!(
        web.status.success(),
        "{}",
        String::from_utf8_lossy(&web.stderr)
    );
    assert_eq!(web.stdout.len(), bytes.len());
    assert_eq!(
        web.stdout.iter().zip(&bytes).position(|(a, b)| a != b),
        None
    );
}
