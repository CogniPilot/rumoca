// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
//! Price only checked compositions. The compiler supplies invocation order,
//! live input identities and sizes. Each group of worlds occupies one buffer.

use super::{
    Result,
    data::Data,
    graph::{COMPOSITIONS, MAPS, WORLDS},
    learn::Models,
    placement::{CPU, GPU},
    round_trip as link,
    workload::{Composition, Input, Invocation, Map},
};
use rumoca_phase_schedule::layout::{self, Region, Step, Variant};
use std::{
    collections::BTreeMap,
    fs::File,
    io::{BufWriter, Write},
};

struct Profile<'a> {
    data: &'a Data,
    models: &'a Models,
    pinned: bool,
}

fn get(family: u32) -> Result<&'static Map> {
    MAPS.iter()
        .find(|m| m.family == family)
        .ok_or_else(|| "unknown map family".into())
}

fn size(values: usize) -> Result<usize> {
    let n = values
        .checked_mul(WORLDS as usize)
        .ok_or("batch size overflow")?;
    if n == 0 || n > 1 << 23 {
        return Err("buffer outside transfer calibration range".into());
    }
    Ok(n * 8)
}

fn captures(stage: &Invocation) -> Result<Vec<(Input, usize)>> {
    let mut uses = Vec::new();
    for &(index, _, values) in get(stage.family)?.inputs {
        let source = *stage.inputs.get(index).ok_or("missing capture")?;
        uses.push((source, size(values)?));
    }
    Ok(uses)
}

fn arguments(graph: &Composition) -> Result<BTreeMap<usize, usize>> {
    let mut args = BTreeMap::new();
    for stage in graph.stages {
        for (source, bytes) in captures(stage)? {
            if let Input::Argument(i) = source {
                if args.insert(i, bytes).is_some_and(|old| old != bytes) {
                    return Err("inconsistent argument sizes".into());
                }
            }
        }
    }
    Ok(args)
}

impl Profile<'_> {
    fn variant(
        &self,
        here: u32,
        operands: usize,
        bytes: usize,
        duration_ns: u64,
    ) -> Result<Variant> {
        let (there, key) = match (here, self.pinned) {
            (CPU, false) => (GPU, "upload"),
            (CPU, true) => (GPU, "pinned_upload"),
            (_, false) => (CPU, "download"),
            (_, true) => (CPU, "pinned_download"),
        };
        let conversion = self.models.cost(self.data, key, bytes, 0)?;
        Ok(Variant {
            inputs: vec![here; operands],
            output: here,
            duration_ns,
            conversions: BTreeMap::from([(there, conversion)]),
        })
    }

    fn stage(&self, map: &Map, inputs: Vec<usize>) -> Result<Region> {
        let depth = map.probe_depth()? as usize;
        let bytes = size(map.points as usize)?;
        if bytes > 8 * (1 << 19) {
            return Err("stage outside map calibration range".into());
        }
        let mut variants = Vec::new();
        for (device, key) in [(CPU, "cpu_map"), (GPU, "gpu_map")] {
            let ns = self.models.cost(self.data, key, bytes, depth)?;
            variants.push(self.variant(device, inputs.len(), bytes, ns)?);
        }
        Ok(Region { inputs, variants })
    }

    fn build(&self, graph: &Composition, start: u32, end: u32) -> Result<Vec<Region>> {
        let mut nodes = Vec::new();
        let mut ids = BTreeMap::new();
        for (input, bytes) in arguments(graph)? {
            ids.insert(input, nodes.len());
            nodes.push(Region {
                inputs: vec![],
                variants: vec![self.variant(start, 0, bytes, 0)?],
            });
        }
        let offset = nodes.len();
        for (i, stage) in graph.stages.iter().enumerate() {
            let mut inputs = Vec::new();
            for (source, bytes) in captures(stage)? {
                inputs.push(match source {
                    Input::Argument(id) => ids[&id],
                    Input::Stage(index) => {
                        if index >= i
                            || size(get(graph.stages[index].family)?.points as usize)? != bytes
                        {
                            return Err("invalid producer or buffer shape".into());
                        }
                        offset + index
                    }
                });
            }
            nodes.push(self.stage(get(stage.family)?, inputs)?);
        }
        let inputs = graph
            .results
            .iter()
            .map(|id| offset + id)
            .collect::<Vec<_>>();
        nodes.push(Region {
            variants: vec![Variant {
                inputs: vec![end; inputs.len()],
                output: end,
                duration_ns: 0,
                conversions: BTreeMap::new(),
            }],
            inputs,
        });
        Ok(nodes)
    }
}

fn device(id: u32) -> &'static str {
    if id == CPU { "cpu" } else { "gpu" }
}

fn emit(
    out: &mut impl Write,
    p: &Profile<'_>,
    graph: &Composition,
    start: u32,
    end: u32,
) -> Result<()> {
    let nodes = p.build(graph, start, end)?;
    let solution = layout::plan(&nodes, 100_000)?;
    let first = nodes.len() - 1 - graph.stages.len();
    let label = format!(
        "{}\t{}\t{}\t{}\t{WORLDS}\t{}\t{}",
        graph.family,
        device(start),
        device(end),
        p.pinned,
        solution.selection.duration_ns,
        solution.selection.evaluations
    );
    for step in &solution.steps {
        match *step {
            Step::Convert {
                producer,
                source,
                target,
                duration_ns,
            } => {
                writeln!(
                    out,
                    "{label}\tcopy\t{producer}\t-\t{}\t{}\t{duration_ns}",
                    device(source),
                    device(target)
                )?;
            }
            Step::Run {
                region,
                variant,
                duration_ns,
            } if (first..nodes.len() - 1).contains(&region) => {
                let family = graph.stages[region - first].family;
                let here = device(nodes[region].variants[variant].output);
                writeln!(
                    out,
                    "{label}\tmap\t{region}\t{family}\t{here}\t{here}\t{duration_ns}"
                )?;
            }
            Step::Run { .. } => {}
        }
    }
    Ok(())
}

// Use the compiled workstation model as the simple two-anchor reference.
// The optimizer additionally considers the learned, nonlinear link correction.
fn check_link(models: &Models) -> Result<()> {
    let mut file = File::create_new("round-trip.tsv")?;
    writeln!(file, "pinned\tbytes\tinput_ns\toutput_ns\ttransfer_ns")?;
    for (pinned, up, down) in [
        (false, "upload", "download"),
        (true, "pinned_upload", "pinned_download"),
    ] {
        let (u, ur) = models.cal.anchors[up];
        let (d, dr) = models.cal.anchors[down];
        let mut p = link::DEFAULT_P;
        for (name, x) in [
            ("machine.link.uploadNs", u),
            ("machine.link.downloadNs", d),
            ("machine.link.uploadBytesPerNs", ur),
            ("machine.link.downloadBytesPerNs", dr),
            ("hostNs", 0.),
            ("deviceNs", 0.),
        ] {
            p[link::p_slot(name).ok_or("missing link parameter")?] = x;
        }
        for bytes in [0, 8, 4 << 10, 64 << 10, 1 << 20, 16 << 20, 64 << 20] {
            for name in ["uploadBytes", "downloadBytes"] {
                p[link::p_slot(name).ok_or("missing transfer slot")?] = bytes as f64;
            }
            let mut y = [0.; link::Y_LEN];
            link::init_params(&mut p).map_err(|_| "link parameters")?;
            link::refresh_algebraics(0., &mut y, &p).map_err(|_| "transfer prediction")?;
            let value = |name| {
                link::y_slot(name)
                    .map(|i| y[i])
                    .ok_or("missing link output")
            };
            let (a, b, t) = (value("inputNs")?, value("outputNs")?, value("offloadNs")?);
            if !t.is_finite() || (bytes == 0) != (t == 0.) || t != a + b {
                return Err("invalid round trip".into());
            }
            writeln!(file, "{pinned}\t{bytes}\t{a}\t{b}\t{t}")?;
        }
    }
    Ok(())
}

pub(super) fn request(data: &Data, models: &Models) -> Result<()> {
    if data.device.is_empty() {
        return Ok(());
    }
    check_link(models)?;
    if MAPS.is_empty() {
        return Ok(());
    }
    if COMPOSITIONS.is_empty() {
        return Err("expected a checked pointwise composition of at least two maps".into());
    }
    let mut file = BufWriter::new(File::create_new("model-placement.tsv")?);
    writeln!(
        file,
        "graph\tinput\toutput\tpinned\tworlds\tpredicted_ns\tevaluations\taction\tregion\tfamily\tfrom\tto\tns"
    )?;
    for graph in COMPOSITIONS {
        for pinned in [false, true] {
            let p = Profile {
                data,
                models,
                pinned,
            };
            for (start, end) in [(CPU, CPU), (CPU, GPU), (GPU, CPU), (GPU, GPU)] {
                emit(&mut file, &p, graph, start, end)?;
            }
        }
    }
    file.flush()?;
    Ok(())
}
