use super::*;
use crate::timing::solve::{Metadata, Selection};
use rumoca_ir_solve::{BinaryOp, UnaryOp};
use rumoca_phase_schedule::graph::Graph;

fn project(ops: &[LinearOp], instances: u64) -> Export {
    let mut result = Export {
        graph: Graph {
            nodes: vec![],
            outputs: vec![],
        },
        metadata: Metadata {
            block: "derivative".into(),
            available_blocks: vec!["derivative"],
            output_index: None,
            source_precision: 64,
            precision: 64,
            instances,
            source_nodes: 0,
            origins: vec![],
        },
    };
    let mut builder = Builder {
        result: &mut result,
        calls: None,
        shared: IndexIntervals::of_intervals([0..=0, 1..=1, 3..=3]),
        owner: 0,
        program: Some(0),
        seen: BTreeMap::new(),
    };
    result.graph.outputs = builder.row(ops, 1, &BTreeSet::new()).unwrap();
    result.metadata.source_nodes = result.graph.nodes.len();
    result
}

#[test]
fn tensor_shares_adjacent_parameters_but_not_a_gap() {
    let tensor_bytes = |input_start, count| {
        let graph = project(
            &[
                LinearOp::TensorLoad {
                    dst_start: 0,
                    input: TensorInputKind::P,
                    input_start,
                    count,
                    seed_start: None,
                    lanes: 1,
                },
                LinearOp::StoreOutputRange {
                    start: 0,
                    count,
                    stride: 1,
                },
            ],
            4,
        );
        graph.graph.nodes[0].bytes
    };
    assert_eq!(tensor_bytes(0, 2), 2 * 8);
    assert_eq!(tensor_bytes(1, 3), 4 * 3 * 8);
}

#[test]
fn shared_parameters_have_one_residence_and_cuts_keep_original_ids() {
    let mut p = project(
        &[
            LinearOp::LoadP { dst: 0, index: 0 },
            LinearOp::LoadY { dst: 1, index: 0 },
            LinearOp::Binary {
                op: BinaryOp::Mul,
                lhs: 0,
                rhs: 1,
                dst: 1,
            },
            LinearOp::LoadP { dst: 2, index: 2 },
            LinearOp::Binary {
                op: BinaryOp::Sub,
                lhs: 1,
                rhs: 2,
                dst: 1,
            },
            LinearOp::StoreOutput { src: 1 },
        ],
        4,
    );
    assert_eq!(p.graph.outputs, [4]);
    assert_eq!(p.graph.nodes[2].inputs, [0, 1]);
    assert_eq!(p.graph.nodes[0].bytes, 8);
    assert_eq!(p.graph.nodes[1].bytes, 32);
    assert_eq!(p.graph.nodes[3].bytes, 32);
    p.select(&Selection {
        node: vec![4, 4],
        input_node: vec![2],
        ..Default::default()
    })
    .unwrap();
    assert_eq!(p.graph.outputs, [2]);
    assert_eq!(p.metadata.origins[0].id, 2);
    assert!(p.graph.nodes[0].work.is_empty());
    assert_eq!(p.graph.nodes[2].inputs, [0, 1]);
}

#[test]
fn only_an_unobserved_multiply_add_is_one_measured_map() {
    let mut row = vec![
        LinearOp::LoadY { dst: 0, index: 2 },
        LinearOp::Const {
            dst: 1,
            value: 0.75,
        },
        LinearOp::Const { dst: 2, value: 0.5 },
        LinearOp::Binary {
            dst: 3,
            op: BinaryOp::Mul,
            lhs: 0,
            rhs: 1,
        },
        LinearOp::Binary {
            dst: 4,
            op: BinaryOp::Add,
            lhs: 3,
            rhs: 2,
        },
        LinearOp::StoreOutput { src: 4 },
    ];
    let p = project(&row, 17);
    let node = &p.graph.nodes[p.graph.outputs[0]];
    assert_eq!(node.inputs, [0]);
    assert_eq!(
        node.work,
        [Work {
            op: Op::Chain { depth: 1 },
            count: 17,
            bits: 64
        }]
    );
    row.push(LinearOp::StoreOutput { src: 3 });
    let p = project(&row, 17);
    assert_eq!(p.graph.nodes[p.graph.outputs[1]].work[0].op, Op::Multiply);
}

#[test]
fn unpriced_ops_remain_visible_and_rectangular_products_keep_actual_sizes() {
    let p = project(
        &[
            LinearOp::LoadY { dst: 0, index: 0 },
            LinearOp::Unary {
                op: UnaryOp::Cos,
                dst: 1,
                arg: 0,
            },
            LinearOp::StoreOutput { src: 1 },
        ],
        1,
    );
    assert_eq!(p.graph.nodes[1].work[0].op, Op::Unknown);
    assert_eq!(
        work::matrix(3, 3, 1, 4, 32).unwrap(),
        [
            Work {
                op: Op::Multiply,
                count: 36,
                bits: 32
            },
            Work {
                op: Op::Add,
                count: 24,
                bits: 32
            }
        ]
    );
    assert_eq!(
        work::matrix(16, 16, 16, 2, 64).unwrap()[0].op,
        Op::Matmul { side: 16 }
    );
    assert!(work::matrix(2, 3, 1, u64::MAX, 64).is_err());
}

#[test]
fn invalid_wire_and_out_of_scope_boundary_rejected() {
    assert!(Export::from_json(b"{}", &Selection::default()).is_err());
    let mut p = project(
        &[
            LinearOp::LoadY { dst: 0, index: 0 },
            LinearOp::LoadP { dst: 1, index: 0 },
            LinearOp::StoreOutput { src: 0 },
        ],
        1,
    );
    let cut = Selection {
        node: vec![0],
        input_node: vec![1],
        ..Default::default()
    };
    assert!(p.select(&cut).is_err());
}
