// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
//! Compare device VJPs with directional derivatives of separately called primals.

use super::Result;
use rumoca_exec_cuda::{CUmodule, CUstream, CudaDriver, DeviceReal};
use std::{ffi::c_void, path::Path, ptr};

struct Pair {
    single: CUmodule,
    double: CUmodule,
}

impl Pair {
    fn load(d: &CudaDriver, dir: &Path, file: &str) -> Result<Self> {
        Ok(Self {
            single: d.load_cubin(&dir.join("v32").join(file))?,
            double: d.load_cubin(&dir.join("v64").join(file))?,
        })
    }
}

struct Probe {
    kernel: &'static str,
    data: Vec<f64>,
    scales: Vec<f64>,
    seed: Vec<f64>,
}

impl Probe {
    fn evaluate<T: DeviceReal + Default>(
        &self,
        d: &CudaDriver,
        module: CUmodule,
        x: &[T],
    ) -> Result<Vec<T>> {
        let function = d.get_function(module, self.kernel)?;
        let stride = self.data.len() + self.seed.len();
        if !x.len().is_multiple_of(stride) {
            return Err("incomplete probe input".into());
        }
        let mut count = u32::try_from(x.len() / stride)?;
        let mut out = vec![T::default(); count as usize * (stride + self.seed.len())];
        let mut input = d.alloc::<T>(x.len())?;
        let mut result = d.alloc::<T>(out.len())?;
        d.copy_h2d(input, x)?;
        let mut args: [*mut c_void; 3] = [
            ptr::from_mut(&mut input).cast(),
            ptr::from_mut(&mut result).cast(),
            ptr::from_mut(&mut count).cast(),
        ];
        // SAFETY: The verification entry reads one packed input/seed row and writes
        // two primals and an input cotangent for each row. Both buffers outlive synchronization.
        unsafe {
            d.enqueue_kernel(
                function,
                [count.div_ceil(64), 1, 1],
                [64, 1, 1],
                CUstream::null(),
                &mut args,
                "verify pullback",
            )?
        };
        d.synchronize()?;
        d.copy_d2h(&mut out, result)?;
        d.free(input)?;
        d.free(result)?;
        Ok(out)
    }

    fn sample(&self, dir: &[f64], h: f64) -> Vec<f64> {
        let mut row: Vec<_> = self.data.iter().zip(dir).map(|(v, d)| v + d * h).collect();
        row.extend_from_slice(&self.seed);
        row
    }

    fn test(&self, d: &CudaDriver, module: &Pair, label: &str) -> Result<bool> {
        let n = self.data.len();
        let k = self.seed.len();
        let width = n + 2 * k;
        assert_eq!(self.scales.len(), n);
        let direction: Vec<_> = self
            .scales
            .iter()
            .enumerate()
            .map(|(i, s)| s * ((i * 17 + 3) as f64).sin())
            .collect();
        let base = self.sample(&direction, 0.);
        let single = self.evaluate(
            d,
            module.single,
            &base.iter().map(|x| *x as f32).collect::<Vec<_>>(),
        )?;
        let mut query = base;
        let h = 0.0001;
        for i in 0..n {
            let mut axis = vec![0.; n];
            axis[i] = self.scales[i];
            for delta in [h, -h, h / 2., -h / 2.] {
                query.extend(self.sample(&axis, delta));
            }
        }
        for delta in [0.008, 0.004, 0.002, 0.001] {
            query.extend(self.sample(&direction, delta));
        }
        let double = self.evaluate(d, module.double, &query)?;
        if !double.iter().all(|v| v.is_finite()) || !single.iter().all(|v| v.is_finite()) {
            return Err(format!("nonfinite {label}").into());
        }
        let rows: Vec<_> = double.chunks_exact(width).collect();
        let mut replay = 0.0_f64;
        for row in &rows {
            for i in 0..k {
                replay = replay.max((row[i] - row[k + i]).abs());
            }
        }
        let loss = |row: &[f64]| dot(row, &self.seed);
        let gradient = &rows[0][2 * k..];
        let mut fd = 0_f64;
        let mut fp32 = 0_f64;
        for i in 0..n {
            let y = rows[1 + 4 * i..][..4]
                .iter()
                .map(|r| loss(r))
                .collect::<Vec<_>>();
            let coarse = (y[0] - y[1]) / (2. * h);
            let fine = (y[2] - y[3]) / h;
            let estimated = (4. * fine - coarse) / 3.;
            let err = |x: f64| (x * self.scales[i] - estimated).abs() / estimated.abs().max(1.);
            if err(gradient[i]) > 1e-5 {
                eprintln!(
                    "  {label} [{i}] FD={estimated:e} AD={:e}",
                    gradient[i] * self.scales[i]
                );
            }
            fd = fd.max(err(gradient[i]));
            fp32 = fp32.max(err(single[2 * k + i] as f64));
        }
        let slope = dot(gradient, &direction);
        let remainder: Vec<_> = rows[1 + 4 * n..]
            .iter()
            .zip([0.008, 0.004, 0.002, 0.001])
            .map(|(r, delta)| (loss(r) - loss(rows[0]) - delta * slope).abs())
            .collect();
        let order = (remainder[2] / remainder[3]).log2();
        let ok = fd < 1e-5
            && fp32 < 0.002
            && replay < 1e-10
            && (remainder[2] < 1e-11 || (1.85..2.15).contains(&order));
        println!(
            "{label:20} inputs={n:2} scaled_err64={fd:0.3e} scaled_err32={fp32:0.3e} replay={replay:0.1e} Taylor={order:0.3} pass={ok}"
        );
        Ok(ok)
    }
}

fn dot(a: &[f64], b: &[f64]) -> f64 {
    a.iter().zip(b).map(|(x, y)| x * y).sum()
}

fn contact(position: [f64; 3], support: bool) -> Probe {
    let mut data = position.to_vec();
    data.extend([0.015, -0.009, 0.023, 1e5, 12., 0.8]);
    let mut scales = vec![
        0.001, 0.001, 0.001, 0.02, 0.02, 0.02, 1e5, 10., 1., 0.001, 0.001, 0.001, 0.001, 0.001,
        0.001,
    ];
    if support {
        data.extend([0., 0., -0.075, 0.16, 0.75, 0.075, 0.012]);
        scales.push(0.001);
    } else {
        // Actual upper lip of the standard carton, relative to the centre of its slot.
        data.extend([0., 0., 0.0605, 0.195, 0.0025, 0.0395]);
    }
    Probe {
        kernel: if support {
            "verify_SUPPORT"
        } else {
            "verify_FINGER"
        },
        data,
        scales,
        seed: vec![0.3, -0.62, 0.89, 0.9],
    }
}

fn step() -> Probe {
    Probe {
        kernel: "verify_STEP",
        data: vec![
            7., 0.32, 0.146, 1.35, 5., 0.169, 0.805, 0.146, 0.2, -0.2, 0., 0.08, 0.034, 0.38, 0.45,
        ],
        scales: vec![
            1., 0.03, 0.02, 0.03, 0.02, 0.02, 0.05, 0.02, 0.05, 0.1, 0.1, 0.03, 0.01, 0.15, 0.15,
        ],
        seed: vec![0.41, -0.52, 0.13, 0.4, 0.2, 0.6, 0., 1., 0.7],
    }
}

fn actor() -> Probe {
    Probe {
        kernel: "verify_ACTOR",
        data: (0..83).map(|i| 0.19 * (i as f64).cos()).collect(),
        scales: vec![0.2; 83],
        seed: vec![0.7, -0.3],
    }
}

fn feature_change(d: &CudaDriver, module: CUmodule) -> Result<bool> {
    let mut p = contact([0.16, 0.05, 0.0116], true);
    p.seed = vec![1., 0., 0., 0.];
    let mut axis = vec![0.; p.data.len()];
    axis[0] = 1.;
    let h = 1e-7;
    let mut samples = Vec::new();
    for delta in [-h, 0., h] {
        samples.extend(p.sample(&axis, delta));
    }
    let row = p.evaluate(d, module, &samples)?;
    let width = p.data.len() + 2 * p.seed.len();
    let left = (row[width] - row[0]) / h;
    let right = (row[2 * width] - row[width]) / h;
    let ad = row[width + 8];
    println!(
        "tread feature switch dFx/dx  left={left:.3} right={right:.3} AD={ad:.3} N/m (one-sided)"
    );
    Ok((left - right).abs() > 100. && (ad - left).abs().min((ad - right).abs()) < 1.)
}

pub(super) fn run(d: &CudaDriver, dir: &Path) -> Result<()> {
    let contacts = Pair::load(d, dir, "contacts/probe.cubin")?;
    let policy = Pair::load(d, dir, "ascent.cubin")?;
    let mut ok = true;
    for (name, pos, support) in [
        ("through slot", [0.02, 0.003, 0.], false),
        ("slide along lip", [0.017, 0.001, 0.0143], false),
        ("near first touch", [0.018, 0.0, 0.01401], false),
        ("rounded end", [0.01, 0.015, 0.0151], false),
        ("tread contact", [0.08, 0.05, 0.0116], true),
        ("tread edge", [0.166, 0.05, 0.0097], true),
        ("tread corner", [0.165, 0.754, 0.0098], true),
    ] {
        ok &= contact(pos, support).test(d, &contacts, name)?;
    }
    ok &= step().test(d, &policy, "step transfer")?;
    ok &= actor().test(d, &policy, "actor")?;
    ok &= feature_change(d, contacts.double)?;
    ok &= super::lift::check(d, contacts.double, contacts.single)?;
    if !ok {
        return Err("sensitivity check failed".into());
    }
    Ok(())
}
