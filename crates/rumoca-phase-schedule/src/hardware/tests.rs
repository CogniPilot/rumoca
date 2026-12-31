// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
use super::*;
use crate::graph::{Graph, Node};

struct Exact(Vec<(u64, f64)>);
impl Curve for Exact {
    fn fit(rows: &[(u64, f64)]) -> Self {
        Self(rows.to_vec())
    }
    fn estimate_ns(&self, size: u64) -> Option<f64> {
        self.0.iter().find(|(n, _)| *n == size).map(|r| r.1)
    }
}

fn row(task: Task, size: u64, ns: f64) -> Observation {
    Observation {
        task,
        kernel: Kernel::default(),
        size,
        ns,
        p95_ns: Some(1.5 * ns),
    }
}

#[test]
fn chain_choice_uses_same_device_prices_and_prefers_grouping_on_ties() {
    let chain = Op::Chain { depth: 1 };
    let inputs = [(Device::Cpu, 10.), (Device::Gpu, 5.)]
        .into_iter()
        .flat_map(|(device, grouped)| {
            [(chain, grouped), (Op::Multiply, 2.), (Op::Add, 3.)]
                .map(|(op, ns)| row(Task::Compute(device, op, 64), 4, ns))
        });
    let hardware = Hardware::<Exact>::fit(inputs);
    let prices = hardware.prices(Reduction::Ordered);
    let work = Work {
        op: chain,
        bits: 64,
        count: 4,
    };
    assert_eq!(prices.price(Device::Cpu, work).unwrap().ns, 10);
    for (device, expected) in [
        (Device::Cpu, vec![Op::Multiply, Op::Add]),
        (Device::Gpu, vec![chain]),
    ] {
        let mut steps = Vec::new();
        let total = prices.implementation(device, work, |item, _| steps.push(item.op));
        assert_eq!(steps, expected);
        assert_eq!(total, Some(5));
        assert_eq!(total, prices.run(device, &[work]));
    }
}

#[test]
fn chain_partition_can_skip_the_longest_available_kernel() {
    let device = Device::Cpu;
    let inputs = [(2, 9.), (3, 4.), (4, 6.)]
        .map(|(depth, ns)| row(Task::Compute(device, Op::Chain { depth }, 32), 8, ns));
    let hardware = Hardware::<Exact>::fit(inputs);
    let prices = hardware.prices(Reduction::Ordered);
    let chain = |depth| Work {
        op: Op::Chain { depth },
        bits: 32,
        count: 8,
    };
    let mut steps = Vec::new();
    let cost = prices.implementation(device, chain(6), |item, _| steps.push(item));
    assert!(prices.price(device, chain(6)).is_none());
    assert_eq!(steps, [chain(3), chain(3)]);
    assert_eq!(cost, Some(8));
    assert_eq!(prices.run(device, &[chain(128)]), Some(40 * 4 + 2 * 6));
}

#[test]
fn missing_chain_measurements_cannot_be_filled_from_other_shapes_or_fma() {
    let hardware = Hardware::<Exact>::fit([
        row(
            Task::Compute(Device::Cpu, Op::Chain { depth: 2 }, 64),
            4,
            5.,
        ),
        row(Task::Compute(Device::Cpu, Op::Fma, 64), 4, 1.),
        row(Task::Compute(Device::Cpu, Op::Multiply, 64), 4, 2.),
        row(Task::Compute(Device::Cpu, Op::Add, 32), 4, 3.),
        row(Task::Compute(Device::Cpu, Op::Add, 64), 8, 3.),
        row(Task::Compute(Device::Gpu, Op::Add, 64), 4, 3.),
    ]);
    let prices = hardware.prices(Reduction::Atomic);
    for depth in [0, 3, u32::MAX] {
        let work = Work {
            op: Op::Chain { depth },
            bits: 64,
            count: 4,
        };
        let cost = prices.implementation(Device::Cpu, work, |_, _| panic!("partial plan"));
        assert_eq!(cost, None);
        assert_eq!(prices.run(Device::Cpu, &[work]), None);
    }
}

#[test]
fn changed_output_residency_and_shared_uploads_change_the_plan() {
    let cpu = Device::Cpu;
    let npu = Device::Accelerator(7);
    let op = Op::Matmul { side: 0 };
    let model = Hardware::<Exact>::fit([
        row(Task::Compute(cpu, op, 32), 512, 70.),
        row(Task::Compute(npu, op, 32), 512, 10.),
        row(Task::Copy(cpu, npu), 256, 70.),
        row(Task::Copy(npu, cpu), 256, 90.),
    ]);
    let input = Node {
        inputs: vec![],
        bytes: 256,
        work: vec![],
        devices: vec![cpu],
    };
    let output = Node {
        inputs: vec![0, 0],
        bytes: 256,
        work: vec![Work {
            op: Op::Matmul { side: 8 },
            count: 1,
            bits: 32,
        }],
        devices: vec![cpu, npu],
    };
    let graph = Graph {
        nodes: vec![input, output.clone(), output],
        outputs: vec![1, 2],
    };
    let prices = model.prices(Reduction::Ordered);
    let local = graph.deploy(&prices, cpu, 100).unwrap();
    assert_eq!(local.devices, [cpu, cpu, cpu]);
    assert_eq!(local.plan.selection.duration_ns, 140);
    let resident = graph.deploy(&prices, npu, 100).unwrap();
    assert_eq!(resident.devices, [cpu, npu, npu]);
    assert_eq!(resident.plan.selection.duration_ns, 90);
}

#[test]
fn missing_capabilities_and_unavailable_precisions_are_ineligible() {
    let task = Task::Compute(Device::Gpu, Op::Add, 32);
    let model = Hardware::<Exact>::fit([row(task, 8, 15.)]);
    let prices = model.prices(Reduction::Atomic);
    let work = Work {
        op: Op::Add,
        count: 8,
        bits: 64,
    };
    assert!(prices.price(Device::Gpu, work).is_none());
    assert!(
        prices
            .price(Device::Gpu, Work { bits: 32, ..work })
            .is_some()
    );
    assert_eq!(prices.transfer(Device::Cpu, Device::Gpu, 0), Some(0));
    assert_eq!(prices.transfer(Device::Cpu, Device::Gpu, 8), None);
}

#[test]
fn partial_reductions_need_a_final_pass_and_order_permission() {
    let task = Task::Compute(Device::Gpu, Op::Sum, 32);
    let inputs = [Reduction::Atomic, Reduction::FixedTree]
        .into_iter()
        .flat_map(|reduction| {
            [64, 4096].map(|n| Observation {
                kernel: Kernel {
                    reduction,
                    threads: 64,
                    ..Kernel::default()
                },
                ..row(
                    task,
                    n,
                    if reduction == Reduction::Atomic {
                        4.
                    } else {
                        10.
                    },
                )
            })
        });
    let model = Hardware::<Exact>::fit(inputs);
    let sum = Work {
        op: Op::Sum,
        count: 4096,
        bits: 32,
    };
    let run = |r| model.prices(r).price(Device::Gpu, sum);
    assert!(run(Reduction::Ordered).is_none());
    assert_eq!(run(Reduction::FixedTree).unwrap().ns, 20);
    let fast = run(Reduction::Atomic).unwrap();
    assert_eq!(fast.ns, 8);
    assert_eq!(fast.slow_ns, Some(12));
}

#[test]
fn warn_on_sustained_mispredictions_in_both_directions() {
    let check = |samples: &[u64]| check_prediction(100, samples).unwrap().warn;
    assert!(check_prediction(100, &[245; 4]).is_none());
    assert!(check_prediction(0, &[200; 5]).is_none());
    assert!(!check(&[90, 95, 105, 102, 6000]));
    assert!(!check(&[125; 5]));
    assert!(!check(&[50, 200, 50, 200, 50]));
    assert!(check(&[350, 382, 100, 360, 410]));
    assert!(check(&[50; 7]));
}

#[test]
fn matrix_tiles_must_cover_the_entire_product() {
    let gpu = Device::Gpu;
    let task = Task::Compute(gpu, Op::Matmul { side: 0 }, 32);
    let measured = |lanes, ns| Observation {
        kernel: Kernel {
            lanes,
            threads: lanes * lanes,
            ..Kernel::default()
        },
        ..row(task, 24 * 24 * 24, ns)
    };
    let model = Hardware::<Exact>::fit([measured(16, 1.), measured(8, 20.)]);
    let op = Work {
        op: Op::Matmul { side: 24 },
        count: 1,
        bits: 32,
    };
    let choice = model.prices(Reduction::Ordered).price(gpu, op).unwrap();
    assert_eq!(choice.kernel.lanes, 8);
    assert_eq!(choice.ns, 20);
}
