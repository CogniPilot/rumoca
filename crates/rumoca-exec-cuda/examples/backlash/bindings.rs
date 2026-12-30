// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Shapes include all axes of Warp's vector and matrix types. The caller owns
//! the supplied addresses, which must stay live on the borrowed CUDA context.

pub(crate) use rumoca_exec_cuda::CudaKernelArgument as Arg;
use rumoca_exec_cuda::{
    CUdeviceptr, CUfunction, CUmodule, CudaDriver, CudaGraphStage, CudaKernelStage,
};
use serde::Deserialize;
use std::collections::BTreeMap;

pub(crate) type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

pub(crate) const PARENT: [i32; 17] = [0, 0, 0, 2, 3, 4, 5, 6, 2, 8, 9, 10, 2, 12, 13, 14, 15];
pub(crate) const BRANCH_START: [i32; 5] = [0, 1, 7, 12, 18];
pub(crate) const BRANCHES: [i32; 18] =
    [1, 2, 3, 4, 5, 6, 7, 2, 8, 9, 10, 11, 2, 12, 13, 14, 15, 16];

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Array {
    pub addr: CUdeviceptr,
    pub shape: Vec<usize>,
    pub dtype: String,
}

impl Array {
    fn end(&self) -> Result<CUdeviceptr> {
        let valid = matches!(self.dtype.as_str(), "f32" | "i32")
            && self.addr != 0
            && self.addr.is_multiple_of(4)
            && !self.shape.is_empty()
            && !self.shape.contains(&0);
        if !valid {
            return Err("invalid CUDA buffer type, alignment or shape".into());
        }
        let bytes = self
            .shape
            .iter()
            .try_fold(4_u64, |n, &d| n.checked_mul(d as u64));
        bytes
            .and_then(|n| self.addr.checked_add(n))
            .ok_or("CUDA extent overflow".into())
    }
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Bindings {
    pub worlds: usize,
    pub model: BTreeMap<String, Array>,
    pub data: BTreeMap<String, Array>,
}

impl Bindings {
    pub(crate) fn validate(&self) -> Result<()> {
        if self.worlds == 0 || self.worlds > u32::MAX as usize / 335 {
            return Err("expected a nonempty batch with 32-bit packed inertia offsets".into());
        }
        // Every writable array has unique storage. Read-only model views may alias.
        let mut writes = BTreeMap::new();
        for (name, array) in &self.data {
            if writes.insert(array.addr, (array.end()?, name)).is_some() {
                return Err(format!("overlapping CUDA buffer: {name}").into());
            }
        }
        let mut prior = 0;
        for (&start, &(end, name)) in &writes {
            if start < prior {
                return Err(format!("overlapping CUDA buffer: {name}").into());
            }
            prior = end;
        }
        for (name, m) in &self.model {
            if let Some((_, &(end, out))) = writes.range(..m.end()?).next_back()
                && m.addr < end
            {
                return Err(format!("model {name} overlaps data {out}").into());
            }
        }
        Ok(())
    }

    fn ptr(
        table: &BTreeMap<String, Array>,
        name: &str,
        shape: &[usize],
        dtype: &str,
    ) -> Result<CUdeviceptr> {
        let a = table
            .get(name)
            .ok_or_else(|| format!("missing CUDA binding {name}"))?;
        if a.dtype != dtype || a.shape != shape {
            return Err(format!(
                "expected {name} {dtype} {shape:?}, received {} {:?}",
                a.dtype, a.shape
            )
            .into());
        }
        a.end()?;
        Ok(a.addr)
    }

    pub(crate) fn model(&self, name: &str, shape: &[usize]) -> Result<CUdeviceptr> {
        Self::ptr(&self.model, name, shape, "f32")
    }

    pub(crate) fn model_i32(&self, name: &str, shape: &[usize]) -> Result<CUdeviceptr> {
        Self::ptr(&self.model, name, shape, "i32")
    }

    pub(crate) fn data(&self, name: &str, shape: &[usize]) -> Result<CUdeviceptr> {
        Self::ptr(&self.data, name, shape, "f32")
    }

    pub(crate) fn data_i32(&self, name: &str, shape: &[usize]) -> Result<CUdeviceptr> {
        Self::ptr(&self.data, name, shape, "i32")
    }

    /// Read immutable indices once at graph construction, never in a rollout.
    pub(crate) fn read_model_i32(
        &self,
        driver: &CudaDriver,
        name: &str,
        shape: &[usize],
    ) -> Result<Vec<i32>> {
        let address = self.model_i32(name, shape)?;
        let mut bytes = vec![0; shape.iter().product::<usize>() * 4];
        driver.copy_bytes_d2h(&mut bytes, address)?;
        Ok(bytes
            .as_chunks::<4>()
            .0
            .iter()
            .copied()
            .map(i32::from_ne_bytes)
            .collect())
    }
}

pub(crate) struct Launch {
    function: CUfunction,
    grid: u32,
    threads: u32,
    args: Vec<Arg>,
}

impl Launch {
    pub(crate) fn new(
        driver: &CudaDriver,
        module: CUmodule,
        name: &str,
        grid: u32,
        threads: u32,
        args: Vec<Arg>,
    ) -> Result<Self> {
        Ok(Self {
            function: driver.get_function(module, name)?,
            grid,
            threads,
            args,
        })
    }

    pub(crate) fn stage<'a>(&'a self, predecessors: &'a [usize]) -> CudaGraphStage<'a> {
        CudaGraphStage::Kernel(CudaKernelStage {
            function: self.function,
            grid: [self.grid, 1, 1],
            block: [self.threads, 1, 1],
            shared_bytes: 0,
            arguments: &self.args,
            predecessors,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn address_and_shape_guards_run_before_capture() {
        let array = |addr| Array {
            addr,
            shape: vec![2, 2],
            dtype: "f32".into(),
        };
        let mut b = Bindings {
            worlds: 2,
            model: BTreeMap::from([("m".into(), array(16))]),
            data: BTreeMap::from([("x".into(), array(32))]),
        };
        assert!(b.validate().is_ok());
        assert_eq!(b.data("x", &[2, 2]).unwrap(), 32);
        assert!(b.data("x", &[4]).is_err());
        assert!(b.data_i32("x", &[2, 2]).is_err());
        for address in [0, 17, 20, 28, 32, 44, 49, u64::MAX - 3] {
            b.data.insert("y".into(), array(address));
            assert!(b.validate().is_err());
        }
    }
}
