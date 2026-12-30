//! Compare the grass meshes of an assembled Lab site with the native ones.
//! Give the site directory. The site's scene module runs in Node.
use rumoca_lab::scenery::turf::Turf;
use std::{error::Error, path::PathBuf, process::Command};

const FIELD: [f32; 12] = [0., 1., 0., 3., 2., 0., 3., 2., 3., 0., 1., 3.];
const QUAD: [u32; 6] = [0, 1, 2, 0, 2, 3];
const DRIVE: [f32; 12] = [0., 1., 0., 1.5, 1., 0., 1.5, 1., 3., 0., 1., 3.];

// Load the driveway before the lawn, the reverse of the native order.
const SCRIPT: &str = r#"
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

fn native() -> Result<Vec<u8>, Box<dyn Error>> {
    let mut turf = Turf::new();
    turf.add(1, "Lawn", &FIELD, &QUAD)?;
    turf.add(2, "Asphalt", &DRIVE, &QUAD)?;
    let patches = turf.update(1., 2., 1.);
    let [mesh] = patches.as_slice() else {
        return Err(format!("expected one grass patch, found {}", patches.len()).into());
    };
    if mesh.key != "0,0" || mesh.positions.is_empty() {
        return Err("expected grass in the patch at the origin".into());
    }
    let mut bytes = Vec::new();
    for array in [&mesh.positions, &mesh.colors, &mesh.normals, &mesh.uv] {
        bytes.extend(array.iter().flat_map(|p| p.to_le_bytes()));
    }
    bytes.extend(mesh.indices.iter().flat_map(|i| i.to_le_bytes()));
    Ok(bytes)
}

fn main() -> Result<(), Box<dyn Error>> {
    let mut args = std::env::args_os().skip(1);
    let (Some(site), None) = (args.next(), args.next()) else {
        return Err("expected the assembled Lab site directory".into());
    };
    let web = Command::new("node")
        .current_dir(PathBuf::from(site).join("sim/assets/modelica-render"))
        .args(["--input-type=module", "-e", SCRIPT])
        .args([
            format!("{FIELD:?}"),
            format!("{DRIVE:?}"),
            format!("{QUAD:?}"),
        ])
        .output()?;
    if !web.status.success() {
        return Err(String::from_utf8_lossy(&web.stderr).into());
    }
    let bytes = native()?;
    if web.stdout.len() != bytes.len() {
        let sizes = (web.stdout.len(), bytes.len());
        return Err(format!("the browser wrote {} bytes, native {}", sizes.0, sizes.1).into());
    }
    if let Some(at) = web.stdout.iter().zip(&bytes).position(|(a, b)| a != b) {
        return Err(format!("the mesh buffers differ at byte {at}").into());
    }
    println!("{} mesh bytes match the browser", bytes.len());
    Ok(())
}
