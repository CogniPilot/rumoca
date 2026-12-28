// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare compiler-issued implementations on the same GPU and inputs.
mod timing;

use super::{BLOCK, Layout, Result, check, contact_check, run_twice};
use rumoca_exec_cuda::{CUmodule, CudaDriver};
use std::{fs::File, io::Write, path::PathBuf};

#[derive(Clone, Copy)]
struct Candidate {
    module: CUmodule,
    family: u32,
    mode: u32,
}

impl Candidate {
    fn read(driver: &CudaDriver, module: CUmodule, entry: &str) -> Result<Self> {
        let (address, bytes) = driver.module_global(module, &format!("{entry}_layout"))?;
        let mut raw = [0u8; 8];
        if bytes != raw.len() {
            return Err("invalid product header".into());
        }
        driver.copy_bytes_d2h(&mut raw, address)?;
        let family = u32::from_le_bytes(raw[..4].try_into()?);
        let mode = u32::from_le_bytes(raw[4..].try_into()?);
        if !matches!(mode, 1 | 2) {
            return Err("invalid derivative mode".into());
        }
        Ok(Self {
            module,
            family,
            mode,
        })
    }
}

struct Study {
    seed: u32,
    worlds: u32,
    modules: Vec<CUmodule>,
    raw: File,
    summary: File,
    costs: String,
}

impl Study {
    fn operator(&mut self, driver: &CudaDriver, name: &str) -> Result<()> {
        let entry = format!("rmc_product_{name}");
        let candidates = self
            .modules
            .iter()
            .map(|&module| Candidate::read(driver, module, &entry))
            .collect::<Result<Vec<_>>>()?;
        let family = candidates[0].family;
        if candidates.iter().any(|c| c.family != family)
            || candidates[0].mode != 1
            || candidates[1].mode != 2
        {
            return Err(format!("{name} has incompatible derivative implementations").into());
        }
        let data = self.replay(driver, name, &entry, &candidates)?;
        let times = timing::measure(
            driver,
            &candidates,
            &entry,
            &data,
            self.worlds,
            &mut self.raw,
        )?;
        let (fwd, rev) = (times[0].median, times[1].median);
        // Credit a change in contraction order only when the interquartile
        // ranges separate. Keep medians for the out-of-sample comparison.
        let (forward_cost, reverse_cost) = (times[0].upper, times[1].lower);
        let selected = candidates
            .get(2)
            .map_or(usize::from(forward_cost >= reverse_cost), |c| {
                (c.mode - 1) as usize
            });
        let best = fwd.min(rev);
        let elapsed = times.get(2).unwrap_or(&times[selected]).median;
        let regret = times[selected].median as f64 / best as f64;
        let mode = ["forward", "reverse"][selected];
        writeln!(
            self.summary,
            "{name}\t{family}\t{fwd}\t{rev}\t{mode}\t{elapsed}\t{regret:.6}"
        )?;
        self.costs.push_str(&format!(
            "\n[[differentiation.costs]]\nfamily = {family}\nforward_ns = {forward_cost}\nreverse_ns = {reverse_cost}\n"
        ));
        println!(
            "family={family} operator={name} forward_ns={fwd} reverse_ns={rev} selected={mode} slowdown={regret:.4}"
        );
        Ok(())
    }

    fn replay(
        &self,
        driver: &CudaDriver,
        name: &str,
        entry: &str,
        candidates: &[Candidate],
    ) -> Result<Vec<f32>> {
        let layout = format!("rmc_vjp_{name}");
        let dims = Layout::of(driver, self.modules[0], &layout)?;
        let width = dims.x + dims.y;
        let rows = self.worlds as usize;
        let mut data = Vec::with_capacity(rows.checked_mul(width).ok_or("input size overflow")?);
        data.extend(dims.points(name, self.seed, rows).flatten());
        let mut reference = Vec::new();
        for candidate in candidates {
            if Layout::of(driver, candidate.module, &layout)? != dims {
                return Err(format!("{name} layout changed").into());
            }
            let output = run_twice(driver, candidate.module, entry, &data, rows, data.len())?;
            if !output.iter().all(|v| v.is_finite()) {
                return Err(format!("{name} has a nonfinite output").into());
            }
            if reference.is_empty() {
                reference = output;
            } else {
                compare(name, dims, &reference, &output)?;
            }
        }
        Ok(data)
    }
}

fn compare(name: &str, dims: Layout, a: &[f32], b: &[f32]) -> Result<()> {
    for (i, (&left, &right)) in a.iter().zip(b).enumerate() {
        let primal = i % (dims.x + dims.y) < dims.y;
        let mismatch = if primal {
            left.to_bits() != right.to_bits()
        } else {
            (left - right).abs() > 2.0e-5 * (1.0 + left.abs().max(right.abs()))
        };
        if mismatch {
            return Err(format!("{name} product[{i}] {left} disagrees with {right}").into());
        }
    }
    Ok(())
}

pub(super) fn run(mut args: impl Iterator<Item = String>, validate: bool) -> Result<()> {
    let dir = PathBuf::from(args.next().ok_or("missing output directory")?);
    let worlds: u32 = args.next().ok_or("missing batch size")?.parse()?;
    if worlds == 0 {
        return Err("empty AD calibration".into());
    }
    let driver = CudaDriver::new()?;
    let label = if validate { "validation" } else { "fit" };
    driver.in_context(|| {
        let mut modules = Vec::new();
        for _ in 0..if validate { 3 } else { 2 } {
            modules.push(driver.load_cubin(&PathBuf::from(args.next().ok_or("missing module")?))?);
        }
        let names: Vec<_> = args.collect();
        if names.is_empty() {
            return Err("missing derivative probes".into());
        }
        let mut study = Study {
            seed: if validate { 56789 } else { super::CALIBRATION_SEED },
            worlds,
            modules,
            raw: File::create(dir.join(format!("{label}-runs.tsv")))?,
            summary: File::create(dir.join(format!("{label}.tsv")))?,
            costs: format!("# {worlds} worlds per batch. Conservative estimates: upper quartile forward, lower quartile reverse.\n[differentiation]\nmode = \"auto\"\n"),
        };
        writeln!(
            study.raw,
            "operator\tworlds\tround\tposition\tvariant\tlaunches\telapsed_ns"
        )?;
        writeln!(
            study.summary,
            "operator\tfamily\tforward_ns\treverse_ns\tselected\telapsed_ns\tslowdown"
        )?;
        for &module in &study.modules {
            for name in &names {
                check(&driver, module, name, study.seed).map_err(|e|format!("{name} failed: {e}"))?;
            }
            contact_check::check(&driver, module)?;
        }
        for name in &names {
            study.operator(&driver, name)?;
        }
        if !validate {
            std::fs::write(dir.join("selected.toml"), study.costs)?;
        }
        Ok(())
    })
}
