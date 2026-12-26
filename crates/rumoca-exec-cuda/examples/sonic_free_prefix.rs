//! Check the direct CUDA deployment against frozen MuJoCo Warp stage outputs.

#![allow(unsafe_code)]

use rumoca_exec_cuda::{
    CUdeviceptr, CUstream, CudaDriver, CudaKernelArgument as Arg, CudaKernelStage,
};
use std::{
    collections::BTreeMap,
    error::Error,
    fs::{self, File},
    io::{BufReader, Read},
    path::Path,
};

type Result<T> = std::result::Result<T, Box<dyn Error>>;
type Buffers = BTreeMap<&'static str, CUdeviceptr>;

const BODIES: usize = 47;
const JOINTS: usize = 44;
const DOFS: usize = 61;
const QPOS: usize = 68;
const MASS_ENTRIES: usize = 654;
const BRANCHES: usize = 11;
const BRANCH_ENTRIES: usize = 84;
const WORLDS: usize = 320;
const STEPS: usize = 24;
const MODEL: &str = "2be200da3c8c4a994f2fc4a97ee6648aa6f2d266e36f0dcc5265bf63edb9bac1";
const WORD: usize = 4;
const BLOCK: u32 = 256;

const CONSTANTS: &[(&str, usize)] = &[
    ("qpos0", QPOS),
    ("body_parentid", BODIES),
    ("body_jntnum", BODIES),
    ("body_jntadr", BODIES),
    ("body_rootid", BODIES),
    ("body_mass", BODIES),
    ("body_subtreemass", BODIES),
    ("body_subtreenum", BODIES),
    ("body_pos", BODIES * 3),
    ("body_quat", BODIES * 4),
    ("body_ipos", BODIES * 3),
    ("body_iquat", BODIES * 4),
    ("body_inertia", BODIES * 3),
    ("jnt_type", JOINTS),
    ("jnt_qposadr", JOINTS),
    ("jnt_dofadr", JOINTS),
    ("jnt_bodyid", JOINTS),
    ("jnt_pos", JOINTS * 3),
    ("jnt_axis", JOINTS * 3),
    ("body_branches", BRANCH_ENTRIES),
    ("body_branch_start", BRANCHES + 1),
    ("dof_bodyid", DOFS),
    ("dof_parentid", DOFS),
    ("dof_armature", DOFS),
    ("M_rownnz", DOFS),
    ("M_rowadr", DOFS),
];

const STATE: &[(&str, usize)] = &[
    ("qpos", QPOS),
    ("xpos", BODIES * 3),
    ("xquat", BODIES * 4),
    ("xanchor", JOINTS * 3),
    ("xaxis", JOINTS * 3),
    ("xipos", BODIES * 3),
    ("xiquat", BODIES * 4),
    ("subtree_com", BODIES * 3),
    ("cinert", BODIES * 10),
    ("cdof", DOFS * 6),
    ("crb", BODIES * 10),
    ("M", MASS_ENTRIES),
];

struct Kernel {
    module: &'static str,
    symbol: &'static str,
    rows: usize,
    arguments: Vec<Arg>,
}

fn kernel(
    module: &'static str,
    symbol: &'static str,
    rows: usize,
    mut arguments: Vec<Arg>,
) -> Kernel {
    arguments.push(Arg::Unsigned(WORLDS as u32));
    Kernel {
        module,
        symbol,
        rows,
        arguments,
    }
}

fn frame_schedule(buffers: &Buffers) -> [Kernel; 4] {
    let p = |field| Arg::Address(buffers[field]);
    let d = Arg::Size;
    let u = |count| Arg::Unsigned(count as u32);
    [
        kernel(
            "kinematics",
            "Agibot089ResidentKinematics",
            BRANCHES,
            vec![
                p("qpos0"),
                p("body_parentid"),
                p("body_jntnum"),
                p("body_jntadr"),
                p("body_pos"),
                p("body_quat"),
                p("jnt_type"),
                p("jnt_qposadr"),
                p("jnt_pos"),
                p("jnt_axis"),
                p("body_branches"),
                p("body_branch_start"),
                p("qpos"),
                p("xpos"),
                p("xquat"),
                p("xanchor"),
                p("xaxis"),
            ],
        ),
        kernel(
            "inertial",
            "RumocaResidentInertialFrame",
            BODIES,
            vec![
                p("body_ipos"),
                u(1),
                p("body_iquat"),
                u(1),
                p("xpos"),
                p("xquat"),
                p("xipos"),
                p("xiquat"),
                u(BODIES),
            ],
        ),
        kernel(
            "center",
            "Agibot089SubtreeCenters",
            BODIES,
            vec![
                p("body_mass"),
                p("body_subtreemass"),
                p("body_subtreenum"),
                p("xipos"),
                p("subtree_com"),
                d(BODIES * 3),
                d(3),
            ],
        ),
        kernel(
            "center",
            "Agibot089WorldCenter",
            1,
            vec![
                p("body_mass"),
                p("body_subtreemass"),
                p("body_subtreenum"),
                p("xipos"),
                p("subtree_com"),
                p("subtree_com"),
                d(BODIES * 3),
            ],
        ),
    ]
}

fn mass_schedule(buffers: &Buffers) -> [Kernel; 4] {
    let p = |field| Arg::Address(buffers[field]);
    let d = Arg::Size;
    [
        kernel(
            "center",
            "Agibot089BodyInertias",
            BODIES,
            vec![
                p("body_rootid"),
                p("body_mass"),
                p("body_inertia"),
                p("xipos"),
                p("xiquat"),
                p("subtree_com"),
                p("cinert"),
                d(BODIES * 3),
                d(3),
                d(BODIES * 4),
                d(4),
            ],
        ),
        kernel(
            "center",
            "Agibot089MotionAxes",
            JOINTS,
            vec![
                p("body_rootid"),
                p("jnt_type"),
                p("jnt_dofadr"),
                p("jnt_bodyid"),
                p("xquat"),
                p("xanchor"),
                p("xaxis"),
                p("subtree_com"),
                p("cdof"),
            ],
        ),
        kernel(
            "mass",
            "Agibot089CompositeInertia",
            BODIES,
            vec![p("body_subtreenum"), p("cinert"), p("crb")],
        ),
        kernel(
            "mass",
            "Agibot089SparseMass",
            DOFS,
            vec![
                p("dof_bodyid"),
                p("dof_parentid"),
                p("dof_armature"),
                p("M_rownnz"),
                p("M_rowadr"),
                p("cdof"),
                p("crb"),
                p("M"),
            ],
        ),
    ]
}

fn load_buffers(driver: &CudaDriver, root: &Path) -> Result<Buffers> {
    let mut buffers = Buffers::new();
    for &(field, cells) in CONSTANTS {
        let bytes = fs::read(root.join(format!("{field}.bin")))?;
        if bytes.len() != cells * WORD {
            return Err(format!("unexpected byte count for {field}").into());
        }
        let pointer = driver.alloc_bytes(bytes.len())?;
        driver.copy_bytes_h2d(pointer, &bytes)?;
        buffers.insert(field, pointer);
    }
    for &(field, cells) in STATE {
        let mut bytes = vec![0; WORLDS * cells * WORD];
        if field == "xquat" {
            for world in bytes.chunks_exact_mut(cells * WORD) {
                world[..WORD].copy_from_slice(&1.0_f32.to_le_bytes());
            }
        }
        let pointer = driver.alloc_bytes(bytes.len())?;
        driver.copy_bytes_h2d(pointer, &bytes)?;
        buffers.insert(field, pointer);
    }
    Ok(buffers)
}

fn validate_reference(root: &Path) -> Result<BufReader<File>> {
    let manifest: serde_json::Value =
        serde_json::from_reader(File::open(root.join("reference.json"))?)?;
    let fields: Vec<_> = STATE.iter().map(|(field, _)| field).collect();
    if manifest["model_sha256"] != MODEL
        || manifest["worlds"] != WORLDS
        || manifest["steps"] != STEPS
        || manifest["branch_entries"] != BRANCH_ENTRIES
        || manifest["state_fields"] != serde_json::to_value(fields)?
    {
        return Err("expected the pinned SONIC 089 free-motion archive".into());
    }
    let input = File::open(root.join("samples.bin"))?;
    let cells: usize = STATE.iter().map(|(_, cells)| cells).sum();
    if input.metadata()?.len() != (cells * WORD * WORLDS * STEPS) as u64 {
        return Err("unexpected SONIC 089 snapshot file size".into());
    }
    Ok(BufReader::new(input))
}

fn check_stage_outputs(
    driver: &CudaDriver,
    buffers: &Buffers,
    input: &mut impl Read,
    step: usize,
) -> Result<usize> {
    let mut compared = 0;
    for &(field, cells) in &STATE[1..] {
        let mut expected = vec![0; cells * WORD * WORLDS];
        let mut actual = vec![0; expected.len()];
        input.read_exact(&mut expected)?;
        driver.copy_bytes_d2h(&mut actual, buffers[field])?;
        let different = expected
            .as_chunks::<WORD>()
            .0
            .iter()
            .zip(actual.as_chunks::<WORD>().0)
            .enumerate()
            .find(|(_, (a, b))| a != b);
        if let Some((index, (a, b))) = different {
            let expected = f32::from_le_bytes(*a);
            let actual = f32::from_le_bytes(*b);
            return Err(format!(
                "{field} step {step} world {} cell {}: expected {expected:?} ({:#010x}), got {actual:?} ({:#010x})",
                index / cells, index % cells, expected.to_bits(), actual.to_bits()
            ).into());
        }
        compared += cells * WORLDS;
    }
    Ok(compared)
}

fn replay(cubins: &Path, archive: &Path) -> Result<()> {
    let mut input = validate_reference(archive)?;
    let driver = CudaDriver::new()?;
    let buffers = load_buffers(&driver, archive)?;
    let modules = ["kinematics", "inertial", "center", "mass"]
        .into_iter()
        .map(|name| {
            Ok((
                name,
                driver.load_cubin(&cubins.join(format!("{name}.cubin")))?,
            ))
        })
        .collect::<Result<BTreeMap<_, _>>>()?;
    let kernels: Vec<_> = frame_schedule(&buffers)
        .into_iter()
        .chain(mass_schedule(&buffers))
        .collect();
    let predecessors: Vec<_> = (0..kernels.len()).map(|i| i.checked_sub(1)).collect();
    let stages = kernels
        .iter()
        .zip(&predecessors)
        .map(|(kernel, predecessor)| {
            Ok(CudaKernelStage {
                function: driver.get_function(modules[kernel.module], kernel.symbol)?,
                grid: [((WORLDS * kernel.rows) as u32).div_ceil(BLOCK), 1, 1],
                block: [BLOCK, 1, 1],
                shared_bytes: 0,
                arguments: &kernel.arguments,
                predecessors: predecessor.as_slice(),
            })
        })
        .collect::<Result<Vec<_>>>()?;
    // The module symbols and resident allocations implement the pinned fixture ABI.
    let graph = unsafe { driver.build_kernel_graph(&stages)? };
    let mut qpos = vec![0; WORLDS * QPOS * WORD];
    let mut compared = 0;
    for step in 0..STEPS {
        input.read_exact(&mut qpos)?;
        driver.copy_bytes_h2d(buffers["qpos"], &qpos)?;
        unsafe { graph.enqueue(CUstream::null())? };
        driver.synchronize()?;
        compared += check_stage_outputs(&driver, &buffers, &mut input, step)?;
    }
    println!(
        "SONIC 089 CUDA free-motion prefix: {compared} bitwise values over {WORLDS} worlds × {STEPS} snapshots"
    );
    Ok(())
}

fn main() -> Result<()> {
    let args: Vec<_> = std::env::args_os().skip(1).collect();
    let [cubins, archive] = args.as_slice() else {
        return Err("usage: sonic_free_prefix <cubin-directory> <reference-directory>".into());
    };
    replay(Path::new(cubins), Path::new(archive))
}
