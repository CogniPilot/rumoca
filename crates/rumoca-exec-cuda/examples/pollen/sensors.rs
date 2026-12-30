// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Live Pollen 3.8.1 site frames, motion and sensors. Both the physical tick
//! and the post-reset forward pass run this stage immediately after recovery.

use super::collision::SelfContact;
use crate::{
    Arg, BODIES, Buffers, CUdeviceptr, CUfunction, CudaDriver, CudaGraphStage, Path, Result, Trace,
    kernel, real, upload32,
};
use Arg::{Address, Unsigned};

const SITE_BODIES: [i32; 7] = [2, 7, 11, 11, 11, 11, 17];
const THREADS: u32 = 32;

fn validate_sites(bodies: &[i32], worlds: usize) -> Result<()> {
    if bodies.len() != worlds + SITE_BODIES.len()
        || bodies[..worlds].iter().any(|&b| b != 0)
        || bodies[worlds..] != SITE_BODIES
    {
        return Err("expected static Pollen origins followed by seven robot sites".into());
    }
    Ok(())
}

fn validate_sensors(trace: &Trace, worlds: usize, soles: [i32; 2]) -> Result<()> {
    let imu = i32::try_from(worlds)?;
    let [left, right] = soles;
    // Sensor IDs are the pinned mjtSensor enum values, in XML declaration order.
    for (key, expected) in [
        ("sensor_type", [27, 3, 3, 2, 1, 37, 42, 42, 42, 42, 42]),
        ("sensor_adr", [0, 4, 7, 10, 13, 16, 19, 20, 23, 24, 27]),
        ("sensor_dim", [4, 3, 3, 3, 3, 3, 1, 3, 1, 3, 1]),
        ("sensor_refid", [-1, -1, -1, -1, -1, -1, 1, 1, 1, 1, 2]),
        (
            "sensor_objid",
            [imu, imu, imu, imu, imu, 2, left, left, right, right, 2],
        ),
    ] {
        if trace.ints(key, expected.len())? != expected {
            return Err(format!("unsupported Pollen 28-value sensor layout ({key})").into());
        }
    }
    Ok(())
}

pub(crate) struct Sensors {
    function: CUfunction,
    args: Vec<Arg>,
    worlds: usize,
    pub(crate) sensordata: CUdeviceptr,
    pub(crate) cvel: CUdeviceptr,
    /// Seven moving sites, in original order, excluding constant environment origins.
    pub(crate) site_xpos: CUdeviceptr,
    /// Row-major 3 x 3 rotations of the same sites.
    pub(crate) site_xmat: CUdeviceptr,
}

impl Sensors {
    pub(crate) fn new(
        driver: &CudaDriver,
        trace: &Trace,
        build: &Path,
        batch: &Buffers,
        contacts: &SelfContact,
    ) -> Result<Self> {
        let worlds = batch.worlds;
        if worlds == 0
            || worlds != batch.samples
            || batch.row_capacity != super::ROWS
            || worlds > u32::MAX as usize / (batch.row_capacity * 28)
        {
            return Err("Pollen sensors require a matching live solve per world".into());
        }
        validate_sensors(trace, worlds, batch.soles)?;
        let sites = worlds + SITE_BODIES.len();
        let bodies = trace.ints("site_bodyid", sites)?;
        validate_sites(&bodies, worlds)?;
        let site = |key, width| {
            let values = trace.real_range(key, sites * width, worlds * width..sites * width)?;
            real(driver, &values)
        };
        let module = driver.load_cubin(&build.join("sensors/walking-sensors.cubin"))?;
        let function = driver.get_function(module, "MicroDuckSensors")?;
        let sensordata = driver.alloc::<f32>(worlds * 28)?;
        let cvel = driver.alloc::<f32>(worlds * BODIES * 6)?;
        let site_xpos = driver.alloc::<f32>(worlds * SITE_BODIES.len() * 3)?;
        let site_xmat = driver.alloc::<f32>(worlds * SITE_BODIES.len() * 9)?;
        let args = vec![
            Address(batch.xpos),
            Address(batch.xquat),
            Address(batch.spatial),
            Address(batch.velocity),
            Address(batch.body_mass),
            Address(batch.body_subtreemass),
            Address(batch.body_inertia),
            Address(batch.advanced),
            Address(batch.contacts),
            Address(batch.material),
            Address(contacts.found),
            Address(upload32(driver, &bodies[worlds..])?),
            Address(site("site_pos", 3)?),
            Address(site("site_quat", 4)?),
            Address(real(driver, &trace.reals("gravity", 3)?)?),
            Address(sensordata),
            Address(cvel),
            Address(site_xpos),
            Address(site_xmat),
            Address(batch.status),
            Address(batch.cursor),
            Unsigned(worlds.try_into()?),
            Unsigned(batch.row_capacity.try_into()?),
        ];
        Ok(Self {
            function,
            args,
            worlds,
            sensordata,
            cvel,
            site_xpos,
            site_xmat,
        })
    }

    pub(crate) fn stages(&self) -> [CudaGraphStage<'_>; 1] {
        [kernel(
            self.function,
            self.worlds * THREADS as usize,
            THREADS,
            &self.args,
            &[],
        )]
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn moving_sites_are_a_checked_suffix() {
        let mut bodies = vec![0, 0];
        bodies.extend(SITE_BODIES);
        assert!(validate_sites(&bodies, 2).is_ok());
        assert!(validate_sites(&bodies, 1).is_err());
        assert!(validate_sites(&bodies, 3).is_err());
        bodies.swap(3, 8);
        assert!(validate_sites(&bodies, 2).is_err());
        bodies.swap(3, 8);
        bodies[0] = 2;
        assert!(validate_sites(&bodies, 2).is_err());
    }
}
