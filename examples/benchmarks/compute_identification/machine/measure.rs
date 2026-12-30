// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Wall time includes the synchronization required to consume each completed result.

use super::{
    Result, cases,
    map::{cpu_map, inputs},
    topology::{self, Cpu},
    walk,
};
use std::{
    fs::{self, File},
    hint::black_box,
    io::{BufWriter, Write},
    time::Instant,
};

fn maps(cpu: &Cpu, rounds: u32, log: &mut impl Write) -> Result<()> {
    let id = cpu.id;
    for (n, depth) in cases::maps() {
        let input = inputs(n);
        let mut out = vec![f64::NAN; n];
        cpu_map(&input, &mut out, depth)?;
        if !out.iter().all(|v| v.is_finite()) {
            return Err("incomplete host map".into());
        }
        let copies = 32768_usize.div_ceil(n * depth).clamp(1, 4096);
        for r in 1..=rounds {
            let start = Instant::now();
            for _ in 0..copies {
                cpu_map(black_box(&input), black_box(&mut out), depth)?;
                black_box(&out);
            }
            let ns = start.elapsed().as_nanos();
            writeln!(
                log,
                "cpu_map\t{id}\t{id}\t{}\t{depth}\t{r}\t{copies}\t{ns}",
                8 * n
            )?;
        }
    }
    log.flush()?;
    Ok(())
}

pub(crate) fn run(cpus: Option<&str>, rounds: u32) -> Result<()> {
    if !(3..=99).contains(&rounds) {
        return Err("expected 3 through 99 repetitions".into());
    }
    let cpus = topology::record(cpus)?;
    let mut log = BufWriter::new(File::create_new("measurements.tsv")?);
    writeln!(
        log,
        "kind\tcpu\tworkers\tbytes\tdepth\tround\toperations\telapsed_ns"
    )?;
    for group in topology::groups(&cpus) {
        walk::capture(&group, rounds, &mut log)?;
    }
    let owner = &cpus[0];
    topology::pin(owner.id)?;
    maps(owner, rounds, &mut log)?;
    #[cfg(with_cuda)]
    super::device::capture(owner, rounds, &mut log)?;
    log.flush()?;
    fs::write(
        "complete.tsv",
        format!("version\t1\nrepeats\t{rounds}\ncuda\t{}\n", cfg!(with_cuda)),
    )?;
    Ok(())
}
