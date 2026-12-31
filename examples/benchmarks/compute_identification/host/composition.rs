// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Local responses of an ordered map composition. Hold launch dependencies
//! fixed and change every invocation sharing a single family together.

use super::{
    Result,
    data::{Layout, Work},
    graph::{COMPOSITIONS, MAPS, WORLDS},
    model::{Machine, Method, Predictors, Service},
    sensitivity::Derivative,
    workload::{Composition, Input},
};
use rumoca_phase_schedule::{Group, Schedule, schedule};
use std::{
    collections::BTreeMap,
    fs::File,
    io::{BufWriter, Write},
};

type Prices = BTreeMap<u32, u64>;

fn time(graph: &Composition, prices: &Prices) -> Result<Schedule> {
    let mut launches = Vec::with_capacity(graph.stages.len());
    for stage in graph.stages {
        let predecessors = stage
            .inputs
            .iter()
            .filter_map(|source| match source {
                Input::Argument(_) => None,
                Input::Stage(i) => Some(*i),
            })
            .collect();
        launches.push(Group {
            duration_ns: prices.get(&stage.family).copied(),
            predecessors,
            resources: vec![()],
        });
    }
    Ok(schedule(&launches)?)
}

fn seeds(graph: &Composition, plan: &Schedule) -> BTreeMap<u32, f64> {
    let mut result = BTreeMap::new();
    for (stage, seed) in graph.stages.iter().zip(plan.duration_vjp(1.)) {
        *result.entry(stage.family).or_default() += seed;
    }
    result
}

fn ns(value: f64) -> Result<u64> {
    if !(value > 0. && value.round() < (1u64 << 63) as f64) {
        return Err("unrepresentable map duration".into());
    }
    Ok(value.round().max(1.) as u64)
}

struct Study<'a> {
    points: BTreeMap<u32, Vec<Service<'a>>>,
    layouts: &'a [Layout],
    model: &'a Predictors,
    scores: BufWriter<File>,
    weights: BufWriter<File>,
}

impl Study<'_> {
    fn score(&mut self, graph: &Composition, method: Method) -> Result<()> {
        let anchor = self.model.fixed;
        let mut prices = Prices::new();
        for stage in graph.stages {
            let f = stage.family;
            let points = self
                .points
                .get(&f)
                .ok_or("unknown stage in map composition")?;
            prices.insert(
                f,
                ns(self.model.estimate(method, &points[anchor].basis()?)?)?,
            );
        }
        let baseline = time(graph, &prices)?;
        let mut primary = [0.; 32];
        let mut residual = [0.; 32];
        for (family, seed) in seeds(graph, &baseline) {
            let points = &self.points[&family];
            let origin = &points[anchor];
            let pull = Derivative::at(self.model, method, origin, seed)?;
            if ns(pull.value)? != prices[&family] {
                return Err("pullback did not reproduce the priced stage".into());
            }
            for j in 0..32 {
                primary[j] += pull.primary[j];
                if let Some(head) = &pull.residual {
                    residual[j] += head[j];
                }
            }
            for (layout, point) in self.layouts.iter().zip(points) {
                let slope = pull.toward(origin, point)?;
                let price = ns(self.model.estimate(method, &point.basis()?)?)?;
                prices.insert(family, price);
                let next = time(graph, &prices)?.makespan_ns;
                let delta = i128::from(next) - i128::from(baseline.makespan_ns);
                writeln!(
                    self.scores,
                    "{}\t{method:?}\t{family}\t{seed}\t{}\t{}\t{}\t{slope}\t{delta}",
                    graph.family, layout.lanes, layout.threads, baseline.makespan_ns
                )?;
            }
            prices.insert(family, ns(pull.value)?);
        }
        for (head, gradient) in [("primary", primary), ("residual", residual)] {
            if head == "residual" && method != Method::Hybrid {
                continue;
            }
            for (index, value) in gradient.into_iter().enumerate() {
                if !value.is_finite() {
                    return Err("nonfinite composition weight sensitivity".into());
                }
                writeln!(
                    self.weights,
                    "{}\t{method:?}\t{head}\t{}\t{value}",
                    graph.family,
                    index + 1
                )?;
            }
        }
        Ok(())
    }
}

pub fn report(machine: &Machine, model: &Predictors, layouts: &[Layout]) -> Result<()> {
    if COMPOSITIONS.is_empty() {
        return Ok(());
    }
    let mut points = BTreeMap::new();
    for map in MAPS {
        let work = Work {
            groups: WORLDS,
            points: map.points,
            depth: map.probe_depth()?,
        };
        let values = layouts
            .iter()
            .map(|&layout| machine.sample(work, layout))
            .collect::<Result<_>>()?;
        points.insert(map.family, values);
    }
    let mut study = Study {
        points,
        layouts,
        model,
        scores: BufWriter::new(File::create_new("map-sensitivity.tsv")?),
        weights: BufWriter::new(File::create_new("map-weights.tsv")?),
    };
    writeln!(
        study.scores,
        "graph\tmethod\tfamily\tpath_uses\tlanes\tthreads\tbaseline_ns\tslope_ns\tchange_ns"
    )?;
    writeln!(
        study.weights,
        "graph\tmethod\thead\tweight\tduration_derivative_ns"
    )?;
    for graph in COMPOSITIONS {
        for method in [Method::Parametric, Method::Neural, Method::Hybrid] {
            study.score(graph, method)?;
        }
    }
    study.scores.flush()?;
    study.weights.flush()?;
    Ok(())
}

#[test]
fn repeated_families_receive_the_sum_of_their_cotangents() {
    use super::workload::Invocation;
    let graph = Composition {
        family: 6,
        stages: &[
            Invocation {
                family: 2,
                inputs: &[Input::Argument(0)],
            },
            Invocation {
                family: 1,
                inputs: &[Input::Stage(0)],
            },
            Invocation {
                family: 2,
                inputs: &[Input::Stage(1)],
            },
        ],
        results: &[2],
    };
    let mut prices = Prices::from([(2, 15), (1, 7)]);
    let baseline = time(&graph, &prices).unwrap();
    assert_eq!(baseline.makespan_ns, 37);
    assert_eq!(seeds(&graph, &baseline), BTreeMap::from([(2, 2.), (1, 1.)]));
    prices.insert(2, 14);
    assert_eq!(time(&graph, &prices).unwrap().makespan_ns, 35);
    assert!(time(&graph, &Prices::new()).is_err());
}
