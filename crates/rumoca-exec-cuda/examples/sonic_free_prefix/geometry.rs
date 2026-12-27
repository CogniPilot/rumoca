//! Publish collision geometry frames from resident body poses.

use super::{
    BODIES, Buffers, Layout, Result, WORD, check_outputs, field_names, init_state, load_constants,
    read_samples, upload_initial_buffer,
};
use rumoca_exec_cuda::CudaDriver;
use std::{fs, fs::File, io::BufReader, path::Path};

use super::resident::collision::GEOMETRIES;
pub(crate) use super::resident::collision::geometry as schedule;
const CONSTANTS: Layout = &[("geom_pos", GEOMETRIES * 3), ("geom_quat", GEOMETRIES * 4)];
const OUTPUTS: Layout = &[
    ("geom_xpos", GEOMETRIES * 3),
    ("geom_xquat", GEOMETRIES * 4),
];

pub(crate) struct Trace(BufReader<File>);

impl Trace {
    pub(crate) fn open(
        root: &Path,
        manifest: &serde_json::Value,
        worlds: usize,
    ) -> Result<Option<Self>> {
        match manifest.get("geometry_outputs") {
            None => Ok(None),
            Some(outputs) if *outputs == field_names(OUTPUTS)? => Ok(Some(Self(read_samples(
                root,
                "geometry-outputs.bin",
                OUTPUTS,
                worlds,
            )?))),
            Some(_) => Err("unexpected SONIC 089 geometry archive layout".into()),
        }
    }

    pub(crate) fn check(
        &mut self,
        driver: &CudaDriver,
        buffers: &Buffers,
        step: usize,
    ) -> Result<usize> {
        check_outputs(driver, buffers, &mut self.0, step, OUTPUTS)
    }
}

pub(crate) fn load_buffers(driver: &CudaDriver, root: &Path, buffers: &mut Buffers) -> Result<()> {
    let body_ids = fs::read(root.join("geom_bodyid.bin"))?;
    let (words, tail) = body_ids.as_chunks::<WORD>();
    if !tail.is_empty()
        || words.len() != GEOMETRIES
        || words
            .iter()
            .any(|&word| u32::from_le_bytes(word) as usize >= BODIES)
    {
        return Err("unexpected SONIC 089 collision geometry body map".into());
    }
    upload_initial_buffer(driver, buffers, "geom_bodyid", &body_ids)?;
    load_constants(driver, root, CONSTANTS, buffers)?;
    init_state(driver, OUTPUTS, buffers)
}
