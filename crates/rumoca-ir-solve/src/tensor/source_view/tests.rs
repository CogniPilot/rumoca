use super::*;
use rumoca_core::{SourceId, StructuredIndexBinder};

fn span() -> Span {
    Span::from_offsets(SourceId::from_source_name("compute_source_view.mo"), 0, 1)
}

fn scalar(indices: Vec<usize>) -> ComputeNode {
    let mut ops = vec![LinearOp::Const { dst: 0, value: 1.0 }];
    ops.extend(indices.iter().map(|_| LinearOp::StoreOutput { src: 0 }));
    ComputeNode::ScalarPrograms(
        ScalarProgramBlock::with_output_indices(vec![ops], vec![span()], indices).unwrap(),
    )
}

fn map(count: i64, start: usize, stride: isize) -> ComputeNode {
    ComputeNode::Map {
        domain: StructuredIndexDomain {
            binders: vec![StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".to_string(),
                lower: 1,
                upper: count,
                step: 1,
            }],
        },
        output_map: TensorOutputMap {
            start,
            strides: vec![AffineStencilIndexStrideTerm {
                dimension: 0,
                stride,
            }],
        },
        base_ops: vec![
            LinearOp::Const { dst: 0, value: 1.0 },
            LinearOp::StoreOutput { src: 0 },
        ],
        load_strides: Vec::new(),
        const_strides: Vec::new(),
        metadata: TensorNodeMetadata::default(),
        span: span(),
    }
}

fn matmul(m: usize, n: usize) -> ComputeNode {
    ComputeNode::MatMul {
        lhs_ops: vec![LinearOp::Const { dst: 0, value: 1.0 }],
        lhs_start: 0,
        rhs_ops: vec![LinearOp::Const { dst: 0, value: 1.0 }],
        rhs_start: 0,
        m,
        k: 1,
        n,
        lhs_pattern: crate::fixture_pattern(m, 1, false),
        rhs_pattern: crate::fixture_pattern(1, n, false),
        metadata: TensorNodeMetadata::default(),
        span: span(),
    }
}

fn linsolve() -> ComputeNode {
    ComputeNode::LinSolve {
        setup_ops: vec![LinearOp::Const { dst: 0, value: 1.0 }],
        matrix_start: 0,
        rhs_start: 0,
        n: 2,
        next_reg: 1,
        matrix_pattern: crate::fixture_pattern(2, 2, false),
        metadata: TensorNodeMetadata::default(),
        span: span(),
    }
}

#[test]
fn borrowed_source_preserves_order_native_ranges_and_sparse_affine_holes() {
    let source = ComputeBlock {
        nodes: vec![
            scalar(vec![2, 9]),
            scalar(vec![0, 1, 2]),
            matmul(2, 2),
            linsolve(),
            map(3, 8, -2),
            map(0, 100, 1),
        ],
    };
    let wire = serde_json::to_string(&source).unwrap();
    let replay: ComputeBlock = serde_json::from_str(&wire).unwrap();
    for source in [&source, &replay] {
        let view = source.checked_source_view("placement fixture").unwrap();
        assert!(std::ptr::eq(view.source(), source));
        assert_eq!(view.output_count(), 19);
        let mut visited = 0;
        let flow = view
            .visit_output_placements(|placement| {
                assert_eq!(placement.node_index(), visited);
                assert!(std::ptr::eq(placement.node(), &source.nodes[visited]));
                match (visited, placement.image()) {
                    (0, ComputeOutputImage::Explicit(indices)) => assert_eq!(*indices, &[2, 9]),
                    (1, ComputeOutputImage::Contiguous(range)) => assert_eq!(*range, 10..13),
                    (2, ComputeOutputImage::Contiguous(range)) => assert_eq!(*range, 13..17),
                    (3, ComputeOutputImage::Contiguous(range)) => assert_eq!(*range, 17..19),
                    (
                        4,
                        ComputeOutputImage::Affine {
                            domain,
                            output_map,
                            invocations,
                            ..
                        },
                    ) => {
                        assert_eq!(*invocations, 3);
                        assert_eq!(output_map.output_indices(domain).unwrap(), [8, 6, 4]);
                    }
                    (
                        5,
                        ComputeOutputImage::Affine {
                            domain,
                            output_map,
                            invocations,
                            ..
                        },
                    ) => {
                        assert_eq!(*invocations, 0);
                        assert!(output_map.output_indices(domain).unwrap().is_empty());
                    }
                    _ => panic!("source placement was changed"),
                }
                visited += 1;
                ControlFlow::<()>::Continue(())
            })
            .unwrap();
        assert_eq!(flow, ControlFlow::Continue(()));
        assert_eq!(visited, 6);
        let mut expected = vec![2, 4, 6, 8, 9];
        expected.extend(10..19);
        assert_eq!(
            source.produced_output_indices("placement fixture").unwrap(),
            expected
        );
    }
}

#[test]
fn invalid_private_source_handover_is_refused_without_an_assertion() {
    // Deliberately bypass this module's private constructor for the negative
    // control. Public callers cannot issue this invalid source capability.
    let block = ComputeBlock {
        nodes: vec![map(3, 0, -1)],
    };
    let invalid = ComputeSourceView {
        source: &block,
        context: "broken handover",
        output_count: 0,
    };
    let bounds = crate::DispatchBounds::construct(1, 1, 10).unwrap();
    let error = match invalid.native_dispatch_geometry(&bounds) {
        Ok(_) => panic!("invalid private source was accepted"),
        Err(error) => error,
    };
    assert!(matches!(&error, crate::NativeDispatchError::Source(source)
        if matches!(source.as_ref(),
            SolveProblemShapeContractError::TensorOutputMapNegativeIndex {
                node_index: 0, span: at, ..
            } if *at == span())));
    assert!(error.to_string().contains("broken handover"));
}

#[test]
fn borrowed_source_keeps_large_affine_domain_as_one_placement() {
    let source = ComputeBlock {
        nodes: vec![map(131_072, 3, 2)],
    };
    let view = source.checked_source_view("compact placement").unwrap();
    assert_eq!(view.output_count(), 262_146);
    let mut visits = 0;
    let flow = view
        .visit_output_placements(|placement| {
            let ComputeOutputImage::Affine {
                domain, output_map, ..
            } = placement.image()
            else {
                panic!("affine source was materialized");
            };
            let ComputeNode::Map {
                domain: original_domain,
                output_map: original_map,
                ..
            } = &source.nodes[0]
            else {
                unreachable!();
            };
            assert!(std::ptr::eq(*domain, original_domain));
            assert!(std::ptr::eq(*output_map, original_map));
            visits += 1;
            ControlFlow::<()>::Continue(())
        })
        .unwrap();
    assert_eq!(flow, ControlFlow::Continue(()));
    assert_eq!(visits, 1);
}

#[test]
fn borrowed_source_preflight_checks_later_nodes_before_early_stop() {
    let mut source = ComputeBlock {
        nodes: vec![scalar(vec![0]), matmul(0, 1)],
    };
    assert!(matches!(
        source.checked_source_view("preflight"),
        Err(SolveProblemShapeContractError::ZeroTensorDimension { node_index: 1, .. })
    ));
    source.nodes[0] = map(1, usize::MAX - 1, 1);
    source.nodes[1] = scalar(vec![0]);
    assert!(matches!(
        source.checked_source_view("preflight"),
        Err(SolveProblemShapeContractError::OutputIndexOverflow { node_index: 1, .. })
    ));
    source.nodes[0] = scalar(vec![0]);
    source.nodes[1] = map(3, 0, -1);
    assert!(matches!(
        source.checked_source_view("preflight"),
        Err(SolveProblemShapeContractError::TensorOutputMapNegativeIndex { node_index: 1, .. })
    ));
    source.nodes[1] = matmul(1, 1);
    let ComputeNode::MatMul { m, n, .. } = &mut source.nodes[1] else {
        unreachable!();
    };
    *m = usize::MAX;
    *n = 2;
    assert!(matches!(
        source.checked_source_view("preflight"),
        Err(SolveProblemShapeContractError::OutputIndexOverflow { node_index: 1, .. })
    ));
    source.nodes[1] = scalar(vec![5]);
    let flow = source
        .checked_source_view("preflight")
        .unwrap()
        .visit_output_placements(|placement| ControlFlow::Break(placement.node_index()))
        .unwrap();
    assert_eq!(flow, ControlFlow::Break(0));
}

#[test]
fn exact_cover_kernel_matches_the_seven_lean_controls() {
    for (expected, runs, accepted) in [
        (8, vec![0..3, 3..8], true),
        (8, vec![0..3, 4..8], false),
        (8, vec![0..4, 3..8], false),
        (8, vec![0..8, 0..8], false),
        (8, vec![0..9], false),
        (0, vec![], true),
        (0, vec![0..0], false),
    ] {
        assert_eq!(
            exact_cover_from_sorted_runs(expected, &runs),
            accepted,
            "{expected}: {runs:?}"
        );
    }
}

#[test]
fn exact_cover_kernel_agrees_with_independent_small_ordinal_counts() {
    // Exhaustively vary pairs of original runs, including zero-width,
    // reversed, overlapping and out-of-range contributions. Sorting is part
    // of Rust admission; never deduplicate the original runs.
    for expected in 0..=4 {
        for a in 0..=5 {
            for b in 0..=5 {
                for c in 0..=5 {
                    for d in 0..=5 {
                        let mut runs = vec![a..b, c..d];
                        runs.sort_unstable_by_key(|run| run.start);
                        let within = runs
                            .iter()
                            .all(|run| run.start < run.end && run.end <= expected);
                        let exactly = within
                            && (0..expected).all(|ordinal| {
                                runs.iter().filter(|run| run.contains(&ordinal)).count() == 1
                            });
                        assert_eq!(
                            exact_cover_from_sorted_runs(expected, &runs),
                            exactly,
                            "{expected}: {runs:?}"
                        );
                    }
                }
            }
        }
    }
}

#[test]
fn compact_cover_checks_interleaved_and_reverse_runs() {
    let block = ComputeBlock {
        nodes: vec![map(3, 0, 2), map(3, 5, -2)],
    };
    block.validate_exact_output_cover("interleaved", 6).unwrap();
    let invalid = ComputeBlock {
        nodes: vec![map(3, 0, 2), map(3, 4, -2)],
    };
    assert!(
        invalid
            .validate_exact_output_cover("overlapping", 6)
            .is_err()
    );
}

#[test]
fn general_affine_coalescence_accepts_injective_nonseparable_image_and_rejects_collision() {
    let domain = StructuredIndexDomain {
        binders: vec![
            StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".into(),
                lower: 1,
                upper: 3,
                step: 1,
            },
            StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: 1,
                display_name: "j".into(),
                lower: 1,
                upper: 2,
                step: 1,
            },
        ],
    };
    let make = |second_stride: isize| ComputeNode::Map {
        domain: domain.clone(),
        output_map: TensorOutputMap {
            start: 0,
            strides: vec![
                AffineStencilIndexStrideTerm {
                    dimension: 0,
                    stride: 2,
                },
                AffineStencilIndexStrideTerm {
                    dimension: 1,
                    stride: second_stride,
                },
            ],
        },
        base_ops: vec![
            LinearOp::Const { dst: 0, value: 1. },
            LinearOp::StoreOutput { src: 0 },
        ],
        load_strides: vec![],
        const_strides: vec![],
        metadata: Default::default(),
        span: span(),
    };
    let valid = ComputeBlock {
        nodes: vec![make(3), scalar(vec![1, 6])],
    };
    // Output image of the non-separable map is {0,2,3,4,5,7}.
    valid
        .validate_exact_output_cover("nonseparable", 8)
        .unwrap();
    let invalid = ComputeBlock {
        nodes: vec![make(2)],
    };
    assert!(invalid.validate_exact_output_cover("collision", 7).is_err());
}

#[test]
fn coalescence_preserves_multiplicity_before_merging_adjacency() {
    for a in 0..4 {
        for b in a + 1..=4 {
            for c in 0..4 {
                for d in c + 1..=4 {
                    let mut union = DisjointRunUnion::default();
                    union.insert(a..b, "independent first").unwrap();
                    let overlapping = (a..b).any(|index| (c..d).contains(&index));
                    let result = union.insert(c..d, "independent second");
                    assert_eq!(result.is_err(), overlapping);
                    if result.is_ok() {
                        for index in 0..=4 {
                            let expected = (a..b).contains(&index) || (c..d).contains(&index);
                            assert_eq!(
                                union
                                    .0
                                    .iter()
                                    .any(|(&start, &end)| (start..end).contains(&index)),
                                expected
                            );
                        }
                    }
                }
            }
        }
    }
}

#[test]
fn million_point_interleaved_affine_cover_retains_two_frontier_runs() {
    let start = std::time::Instant::now();
    let block = ComputeBlock {
        nodes: vec![map(500_000, 0, 2), map(500_000, 999_999, -2)],
    };
    let streams = block.exact_output_run_streams("large interleaved").unwrap();
    assert_eq!(streams.len(), 2);
    let mut merged = MergedOutputRuns::new(streams);
    let mut cursor = 0;
    while let Some(run) = merged.next() {
        assert_eq!(run, cursor..cursor + 1);
        cursor += 1;
        assert!(merged.next.len() <= 2);
    }
    assert_eq!(cursor, 1_000_000);
    eprintln!(
        "one million interleaved output runs, two-stream frontier: {:?}",
        start.elapsed()
    );
}
