// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! The actor replay ABI defines node order. A library projection may be a
//! sequence of several kernels and its implementation depends on the GPU.
use super::{
    Network, Ports, Result,
    trace::{Row, Trace},
};
use std::{iter::Peekable, slice::Iter};

#[derive(Default, Clone, Copy)]
pub(super) struct Local {
    pub forward: u64,
    pub replay: u64,
    pub restore: Option<u64>,
}

pub(super) struct Observation {
    pub layers: Vec<Local>,
    pub source: u64,
    pub bytes: u64,
}

pub(super) fn plus(a: u64, b: u64) -> Result<u64> {
    a.checked_add(b)
        .ok_or_else(|| "node timing overflow".into())
}

struct Sweep<'a> {
    rows: Peekable<Iter<'a, Row<'a>>>,
    worlds: u32,
}

impl<'a> Sweep<'a> {
    fn new(rows: &'a [Row<'a>], start: &str, end: &str, worlds: u32) -> Result<(Self, u64)> {
        let begin = rows
            .iter()
            .position(|r| r.name == start)
            .ok_or_else(|| format!("missing {start}"))?;
        let stop = rows
            .iter()
            .position(|r| r.name == end)
            .ok_or_else(|| format!("missing {end}"))?;
        if rows[begin].blocks != worlds || rows[begin + 1..].iter().any(|r| r.name == start) {
            return Err(format!("invalid {start}").into());
        }
        let work = rows.get(begin + 1..stop).ok_or("invalid actor interval")?;
        Ok((
            Self {
                rows: work.iter().peekable(),
                worlds,
            },
            rows[begin].ns,
        ))
    }

    fn take(&mut self, name: &str) -> Result<&'a Row<'a>> {
        self.rows
            .next()
            .filter(|r| r.name == name)
            .ok_or_else(|| format!("missing {name}").into())
    }

    fn vector(&mut self, name: &str, width: u32) -> Result<u64> {
        let row = self.take(name)?;
        let n = u64::from(self.worlds) * u64::from(width);
        if n.div_ceil(u64::from(row.threads)) != u64::from(row.blocks) {
            return Err(format!("invalid {name} vector grid for width {width}").into());
        }
        Ok(row.ns)
    }

    fn layer(&mut self, name: &str, width: u32) -> Result<u64> {
        let row = self.take(name)?;
        if row.blocks != self.worlds || width > row.threads.saturating_mul(8) {
            return Err(format!("unsupported {name} hidden layout").into());
        }
        Ok(row.ns)
    }

    fn gemm(&mut self) -> Result<u64> {
        let mut elapsed = 0;
        while let Some(r) = self
            .rows
            .next_if(|r| !r.name.starts_with("fit_") && !r.name.starts_with("carry_"))
        {
            elapsed = plus(elapsed, r.ns)?;
        }
        if elapsed == 0 {
            return Err("missing matrix product".into());
        }
        Ok(elapsed)
    }

    fn latent(&mut self, ports: Ports) -> Result<()> {
        self.vector("fit_product_checkpoint", ports.latent)?;
        self.vector("fit_activate", ports.latent)?;
        Ok(())
    }

    fn product(&mut self, width: u32) -> Result<u64> {
        plus(self.gemm()?, self.layer("fit_hidden_record", width)?)
    }
}

pub(super) fn observe(
    trace: &Trace,
    network: &Network,
    ports: Ports,
    mask: u64,
    worlds: u32,
    bytes: u64,
) -> Result<Observation> {
    let (mut forward, _) = Sweep::new(&trace.forward, "carry_inputs", "carry_slot", worlds)?;
    let (mut reverse, source) =
        Sweep::new(&trace.reverse, "carry_recompute", "fit_normalize", worlds)?;
    let mut layers = Vec::new();
    for (i, &layer) in network.hidden.iter().enumerate() {
        if layer.splice {
            forward.gemm()?;
            forward.latent(ports)?;
            forward.vector("fit_slice", ports.history)?;
            reverse.latent(ports)?;
        }
        let width = layer.output;
        let mut price = Local {
            forward: forward.product(width)?,
            ..Local::default()
        };
        if mask & layer.bit() != 0 {
            let splice = if layer.splice {
                reverse.vector("fit_slice", ports.history)?
            } else {
                0
            };
            price.replay = plus(splice, reverse.product(width)?)?;
        } else if network
            .successor(i)
            .is_some_and(|next| mask & next.bit() != 0)
        {
            let copy = reverse.vector("fit_product_checkpoint", width)?;
            price.restore = Some(plus(copy, reverse.layer("fit_hidden_predict", width)?)?);
        }
        layers.push(price);
    }
    forward.gemm()?;
    forward.take("fit_activate")?;
    if forward.rows.next().is_some() || reverse.rows.next().is_some() {
        return Err("unpriced replay or recording nodes".into());
    }
    Ok(Observation {
        source,
        layers,
        bytes,
    })
}
