// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the convex queue grid and its Modelica call frames together.

use super::geometry::FAMILIES;
use crate::Result;
use rumoca_exec_cuda::{
    CUdeviceptr, CUmodule, CudaDriver, CudaError, CudaFrameUse, CudaKernelArgument as Arg,
};

const FRAMED: &str = "SonicConvexPairContactsFramed";
pub(crate) const LEGACY: &str = "SonicConvexPairContacts";
const BLOCK: u32 = 64;
const CUDA_ERROR_NOT_FOUND: i32 = 500;
const CLEAR: u32 = 0x8000_0000;
const PACK: u32 = CLEAR + 1;
const RUN: u32 = CLEAR + 2;

pub(crate) struct Launch {
    grid: (u32, u32),
    rows: u32,
    frames: Option<CUdeviceptr>,
    queue: Option<CUdeviceptr>,
}

pub(crate) struct Submission {
    grid: (u32, u32),
    pub(crate) arguments: Vec<Arg>,
}

impl Submission {
    pub(crate) fn dimensions(&self) -> ([u32; 3], [u32; 3], u32) {
        ([self.grid.0, 1, 1], [self.grid.1, 1, 1], 0)
    }
}

// Six bits per type pair, in the same order as the diagnostic family launches.
const fn family_codes() -> u32 {
    assert!(FAMILIES.len() <= 5);
    let mut index = 0;
    let mut codes = 0;
    while index < FAMILIES.len() {
        let (left, right) = FAMILIES[index];
        assert!(left >= 0 && left < 8 && right >= 0 && right < 8);
        codes |= (((left as u32) << 3) | right as u32) << (6 * index);
        index += 1;
    }
    codes
}

fn queue_bytes(rows: u32, grid: (u32, u32)) -> Result<usize> {
    // One counter and one row list per family, each with room for every
    // broadphase candidate. Check device indexing and the padded grid stride.
    let families = FAMILIES.len() as u64;
    let words = (u64::from(rows) + 1) * families;
    let end = (u64::from(rows) + 31) * families;
    let stride = u64::from(grid.0) * u64::from(grid.1);
    if rows == 0 || stride == 0 || end.saturating_add(stride) > u64::from(u32::MAX) {
        return Err("convex family queue index overflow".into());
    }
    Ok(usize::try_from(words * size_of::<i32>() as u64)?)
}

fn bind_queue(
    device: &CudaDriver,
    module: CUmodule,
    rows: u32,
    grid: (u32, u32),
) -> Result<Option<CUdeviceptr>> {
    let (symbol, bytes) = match device.module_global(module, "SonicConvexFamilyQueueV1") {
        Ok(symbol) => symbol,
        Err(CudaError::ToolFailed {
            code: CUDA_ERROR_NOT_FOUND,
            ..
        }) => return Ok(None),
        Err(error) => return Err(error.into()),
    };
    let mut count = [0; 4];
    if bytes != count.len() {
        return Err("invalid convex family queue descriptor".into());
    }
    device.copy_bytes_d2h(&mut count, symbol)?;
    if u32::from_le_bytes(count) as usize != FAMILIES.len() {
        return Err("convex family count mismatch".into());
    }
    let bytes = queue_bytes(rows, grid)?;
    println!(
        "Dense convex dispatch for {} families, {bytes} queue bytes",
        FAMILIES.len()
    );
    Ok(Some(device.alloc_bytes(bytes)?))
}

impl Launch {
    pub(crate) fn bind(device: &CudaDriver, module: CUmodule, rows: u32) -> Result<Self> {
        match device.get_function(module, FRAMED) {
            Ok(_) => {}
            Err(CudaError::ToolFailed {
                code: CUDA_ERROR_NOT_FOUND,
                ..
            }) => {
                device.get_function(module, LEGACY)?;
                return Ok(Self {
                    grid: (rows.div_ceil(BLOCK), BLOCK),
                    rows,
                    frames: None,
                    queue: None,
                });
            }
            Err(error) => return Err(error.into()),
        }
        let pool = device.bind_frames(
            module,
            "SonicConvexFrameBytes",
            rows,
            crate::resident_limits::frame_budget()?,
            CudaFrameUse::GridStride { threads: BLOCK },
        )?;
        let grid = pool.grid().ok_or("missing convex worker grid")?;
        Ok(Self {
            grid,
            rows,
            frames: Some(pool.address()),
            queue: bind_queue(device, module, rows, grid)?,
        })
    }

    pub(crate) fn entry(&self) -> &'static str {
        if self.frames.is_some() {
            FRAMED
        } else {
            LEGACY
        }
    }

    pub(crate) fn submissions(&self, base: &[Arg]) -> Result<Vec<Submission>> {
        const COUNT: usize = 0;
        const STATUS: usize = 20;
        const CODES: u32 = family_codes();
        if base.len() != 23
            || !matches!(base[COUNT], Arg::Address(_))
            || !matches!(base[STATUS], Arg::Address(_))
            || !matches!(base[21], Arg::Unsigned(rows) if rows == self.rows)
            || !matches!(base[22], Arg::Unsigned(worlds) if worlds != 0)
        {
            return Err("unexpected convex launch arguments".into());
        }
        let submit = |first, second| {
            let mut arguments = base.to_vec();
            arguments.extend([Arg::Unsigned(first), Arg::Unsigned(second)]);
            arguments.extend(self.frames.map(Arg::Address));
            Submission {
                grid: self.grid,
                arguments,
            }
        };
        let Some(queue) = self.queue else {
            return Ok(FAMILIES
                .into_iter()
                .map(|(first, second)| submit(first as u32, second as u32))
                .collect());
        };
        // Clear and pack write only the queue. Evaluation reads it through
        // count, keeping all other inputs and outputs in broadphase row order.
        let mut clear = submit(CLEAR, 0);
        clear.grid.0 = 1;
        clear.arguments[STATUS] = Arg::Address(queue);
        let mut pack = submit(PACK, CODES);
        pack.arguments[STATUS] = Arg::Address(queue);
        let mut run = submit(RUN, 0);
        run.arguments[COUNT] = Arg::Address(queue);
        Ok(vec![clear, pack, run])
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn fixture() -> (Launch, Vec<Arg>) {
        let plan = Launch {
            grid: (2, BLOCK),
            rows: 96,
            frames: Some(100),
            queue: Some(200),
        };
        let mut args = (0..21).map(Arg::Address).collect::<Vec<_>>();
        args.extend([Arg::Unsigned(plan.rows), Arg::Unsigned(1)]);
        (plan, args)
    }

    #[test]
    fn dense_redirects_only_setup_status_and_evaluation_count() -> Result<()> {
        let (plan, args) = fixture();
        let stages = plan.submissions(&args)?;
        assert_eq!(stages.len(), 3);
        let codes = family_codes();
        for (index, (mode, types)) in [(CLEAR, 0), (PACK, codes), (RUN, 0)]
            .into_iter()
            .enumerate()
        {
            let stage = &stages[index];
            assert_eq!(stage.grid, (if index == 0 { 1 } else { 2 }, BLOCK));
            let args = &stage.arguments;
            assert_eq!(args.len(), 26);
            let mut pointers: [u64; 21] = std::array::from_fn(|i| i as u64);
            pointers[if mode == RUN { 0 } else { 20 }] = 200;
            for (arg, expected) in args[..21].iter().zip(pointers) {
                assert!(matches!(arg, Arg::Address(ptr) if *ptr == expected));
            }
            assert!(matches!(args[23], Arg::Unsigned(v) if v == mode));
            assert!(matches!(args[24], Arg::Unsigned(v) if v == types));
            assert!(matches!(args[25], Arg::Address(100)));
        }
        Ok(())
    }

    #[test]
    fn archived_launches_keep_family_order_and_frame_abi() -> Result<()> {
        let (mut plan, args) = fixture();
        plan.queue = None;
        for frames in [Some(100), None] {
            plan.frames = frames;
            let stages = plan.submissions(&args)?;
            assert_eq!(stages.len(), FAMILIES.len());
            for (stage, (left, right)) in stages.iter().zip(FAMILIES) {
                let args = &stage.arguments;
                assert_eq!(args.len(), 25 + usize::from(frames.is_some()));
                assert!(matches!(args[23], Arg::Unsigned(v) if v == left as u32));
                assert!(matches!(args[24], Arg::Unsigned(v) if v == right as u32));
            }
        }
        Ok(())
    }

    #[test]
    fn queue_indices_fit_device_words_and_match_allocations() -> Result<()> {
        let (plan, mut args) = fixture();
        assert_eq!(queue_bytes(96, plan.grid)?, 97 * FAMILIES.len() * 4);
        assert!(queue_bytes(0, plan.grid).is_err());
        assert!(queue_bytes(u32::MAX, plan.grid).is_err());
        assert!(queue_bytes(96, (u32::MAX, u32::MAX)).is_err());
        args[21] = Arg::Unsigned(97);
        assert!(plan.submissions(&args).is_err());
        Ok(())
    }
}
