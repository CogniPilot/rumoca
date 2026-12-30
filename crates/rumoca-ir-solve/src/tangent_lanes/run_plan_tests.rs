//! The rows of a sweep that one evaluation answers: the one rule of a torn
//! block's causal steps and of a projection plan's declaration runs.

use super::plan::{SweepRow, sweep_groups};
use super::*;
use crate::{
    AlgebraicProjectionBlock, AlgebraicProjectionPlan, BinaryOp, ProjectionBlocks, ProjectionStage,
    RefreshScalarProgramSource, SolveVariableStorageRole, SolveVariableStorageRun,
    SolveVariableValueKind, scalar_slot_y,
};
use std::collections::BTreeSet;

/// The rule as it is stated, pair by pair: a row joins the group before it
/// when its program is the group's and neither it nor any member depends on
/// the other's target.
fn stated_groups(rows: &[(usize, usize)], dependencies: &[Option<BTreeSet<usize>>]) -> Vec<usize> {
    let independent = |reader: usize, target: usize| {
        dependencies[reader]
            .as_ref()
            .is_some_and(|reads| !reads.contains(&target))
    };
    let mut groups = Vec::new();
    let mut start = 0;
    while start < rows.len() {
        let mut end = start + 1;
        while end < rows.len()
            && rows[end].0 == rows[start].0
            && (start..end)
                .all(|member| independent(end, rows[member].1) && independent(member, rows[end].1))
        {
            end += 1;
        }
        groups.push(end - start);
        start = end;
    }
    groups
}

/// The groups of `rows`, each a program and a target, with `dependencies`.
fn groups(rows: &[(usize, usize)], dependencies: &[Option<BTreeSet<usize>>]) -> Vec<usize> {
    let rows = rows.iter().zip(dependencies);
    sweep_groups(rows.map(|(&(program, target), reads)| SweepRow {
        program,
        target,
        reads: reads.as_ref(),
    }))
}

/// A sequence of numbers that is the same in every run.
struct Sequence(u64);

impl Sequence {
    fn below(&mut self, bound: usize) -> usize {
        self.0 = self
            .0
            .wrapping_mul(6_364_136_223_846_793_005)
            .wrapping_add(1);
        usize::try_from(self.0 >> 33).unwrap() % bound
    }
}

#[test]
fn the_groups_are_those_of_the_rule_stated_pair_by_pair() {
    let mut sequence = Sequence(0x5eed);
    let mut grouped = 0;
    for case in 0..20_000 {
        let len = sequence.below(14);
        let seeds = 2 + sequence.below(12);
        let mut program = 0;
        let rows = (0..len)
            .map(|_| {
                program += usize::from(sequence.below(6) == 0);
                (program, sequence.below(seeds))
            })
            .collect::<Vec<_>>();
        let dependencies = rows
            .iter()
            .map(|&(_, target)| {
                let mut reads = BTreeSet::new();
                if sequence.below(5) > 0 {
                    reads.insert(target);
                }
                for _ in 0..sequence.below(3) {
                    reads.insert(sequence.below(3 * seeds));
                }
                (sequence.below(12) > 0).then_some(reads)
            })
            .collect::<Vec<_>>();
        let derived = groups(&rows, &dependencies);
        assert_eq!(
            derived,
            stated_groups(&rows, &dependencies),
            "case {case}: {rows:?} {dependencies:?}"
        );
        assert_eq!(derived.iter().sum::<usize>(), len);
        grouped += derived.iter().filter(|&&group| group > 1).count();
    }
    assert!(grouped > 5_000, "{grouped} groups of several rows");
}

#[test]
fn a_row_of_unknown_dependencies_is_a_group_of_its_own() {
    let reads = |seeds: &[usize]| Some(seeds.iter().copied().collect::<BTreeSet<_>>());
    let rows = [(4, 10), (4, 11), (4, 12), (4, 13), (5, 14), (5, 15)];
    let dependencies = [
        reads(&[10, 0]),
        reads(&[11]),
        None,
        reads(&[13, 1]),
        reads(&[14]),
        reads(&[15, 14]),
    ];
    assert_eq!(groups(&rows, &dependencies), [2, 1, 1, 1, 1]);
    assert_eq!(groups(&rows[..2], &dependencies), [2]);
    assert_eq!(groups(&[], &dependencies), [0usize; 0]);
}

const ELEMENTS: usize = 7;

/// Seed index of the tangent of the unknown of `element`.
const fn unknown(element: usize) -> usize {
    1 + element
}

/// How the tangent of the run differs from `dz[i] - p[i] * dx`.
#[derive(Clone, Copy, Default)]
struct Tangent {
    /// `(element, other)`: the element also reads the unknown of `other`;
    /// an element reads one other at most.
    reads: &'static [(usize, usize)],
    /// The program draws at random.
    draws: bool,
    /// The elements from this one on are outputs of a second program.
    second_program: Option<usize>,
    /// The program has an output for each of this many elements only.
    outputs: Option<usize>,
}

/// One program of the run's tangent for `elements`.
fn tangent_program(elements: std::ops::Range<usize>, tangent: Tangent) -> Vec<LinearOp> {
    let binary = |dst, op, lhs, rhs| LinearOp::Binary { dst, op, lhs, rhs };
    let mut ops = Vec::new();
    let mut stores = Vec::new();
    for element in elements {
        let base = 8 * u32::try_from(element).unwrap();
        ops.extend([
            LinearOp::LoadSeed {
                dst: base,
                index: unknown(element),
            },
            LinearOp::LoadP {
                dst: base + 1,
                index: element,
            },
            LinearOp::LoadSeed {
                dst: base + 2,
                index: 0,
            },
            binary(base + 3, BinaryOp::Mul, base + 1, base + 2),
            binary(base + 4, BinaryOp::Sub, base, base + 3),
        ]);
        let mut result = base + 4;
        let reads = tangent.reads.iter().find(|(reader, _)| *reader == element);
        if let Some(&(_, other)) = reads {
            ops.extend([
                LinearOp::LoadSeed {
                    dst: base + 5,
                    index: unknown(other),
                },
                binary(base + 6, BinaryOp::Sub, result, base + 5),
            ]);
            result = base + 6;
        }
        stores.push(LinearOp::StoreOutput { src: result });
    }
    if tangent.draws {
        let stream = 8 * u32::try_from(ELEMENTS).unwrap();
        ops.extend([
            LinearOp::Const {
                dst: stream,
                value: 1.0,
            },
            LinearOp::ImpureRandom {
                dst: stream + 1,
                id: stream,
                call_site: 0,
            },
        ]);
    }
    ops.extend(stores);
    ops
}

/// The JVP rows of one state row and the run `z[i] = p[i] * x`: output `i`
/// is the tangent of row `i`.
fn tangent_rows(tangent: Tangent) -> ScalarProgramBlock {
    let state = vec![
        LinearOp::LoadSeed { dst: 0, index: 0 },
        LinearOp::StoreOutput { src: 0 },
    ];
    let outputs = tangent.outputs.unwrap_or(ELEMENTS);
    let divide = tangent.second_program.unwrap_or(outputs);
    let mut programs = vec![state, tangent_program(0..divide, tangent)];
    if divide < outputs {
        programs.push(tangent_program(divide..outputs, tangent));
    }
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("run_plan.mo"),
        0,
        1,
    );
    let spans = vec![span; programs.len()];
    ScalarProgramBlock::with_program_spans(programs, spans).unwrap()
}

/// The run as one declaration run of rows `1..=ELEMENTS`.
fn run_stage() -> ProjectionStage {
    ProjectionStage::SingletonDeclarationRun {
        source: RefreshScalarProgramSource::checked(0, 1).unwrap(),
        first_row: 1,
        declaration: 1,
        storage: SolveVariableStorageRun {
            base: scalar_slot_y(unknown(0)),
            scalar_count: ELEMENTS,
            role: SolveVariableStorageRole::Algebraic,
            value_kind: SolveVariableValueKind::Real,
        },
    }
}

fn plan_of(stages: Vec<ProjectionStage>) -> AlgebraicProjectionPlan {
    AlgebraicProjectionPlan {
        blocks: ProjectionBlocks::from_stages(stages).unwrap(),
    }
}

/// The group of each block of the run's plan, by its place among the groups.
fn groups_of(tangent: Tangent) -> Vec<Option<usize>> {
    let plan = plan_of(vec![run_stage()]);
    let derived = RunTangentPlan::derive(&plan, &tangent_rows(tangent));
    (0..ELEMENTS).map(|block| derived.group_of(block)).collect()
}

#[test]
fn a_declaration_run_is_one_group_of_its_program() {
    let plan = plan_of(vec![run_stage()]);
    let derived = RunTangentPlan::derive(&plan, &tangent_rows(Tangent::default()));
    let [group] = derived.groups() else {
        panic!("one group: {derived:?}");
    };
    assert_eq!(group.program(), 1);
    for block in 0..ELEMENTS {
        assert_eq!(derived.group_of(block), Some(0), "block {block}");
        assert_eq!(group.output(block), Some(block), "block {block}");
    }
    assert_eq!(group.output(ELEMENTS), None);
    assert_eq!(derived.group_of(ELEMENTS), None);
}

#[test]
fn a_run_is_divided_where_a_row_reads_the_unknown_of_another() {
    const DIVIDED_AT_FOUR: [&[(usize, usize)]; 3] = [&[(4, 1)], &[(1, 4)], &[(4, 1), (6, 2)]];
    const LAST_READS_ITS_NEIGHBOUR: &[(usize, usize)] = &[(ELEMENTS - 1, ELEMENTS - 2)];
    let reads = |reads| Tangent {
        reads,
        ..Tangent::default()
    };
    // The reader may not share an evaluation with the block it reads,
    // whichever of the two the sweep solves first. A later row of the second
    // part that reads an unknown of the first stays in its part: the sweep
    // has solved the first part by then.
    for pairs in DIVIDED_AT_FOUR {
        let groups = groups_of(reads(pairs));
        let expected = (0..ELEMENTS).map(|block| Some(usize::from(block >= 4)));
        assert_eq!(groups, expected.collect::<Vec<_>>(), "{pairs:?}");
    }
    // The first block is left alone, and a group of one is no group.
    let expected = (0..ELEMENTS).map(|block| (block > 0).then_some(0));
    assert_eq!(groups_of(reads(&[(1, 0)])), expected.collect::<Vec<_>>());
    let last = groups_of(reads(LAST_READS_ITS_NEIGHBOUR));
    assert_eq!(last[ELEMENTS - 2..], [Some(0), None]);
}

#[test]
fn a_program_whose_success_is_not_reused_keeps_its_rows_to_themselves() {
    let draws = Tangent {
        draws: true,
        ..Tangent::default()
    };
    assert_eq!(groups_of(draws), [None; ELEMENTS]);
}

#[test]
fn the_rows_of_each_program_are_a_group_of_their_own() {
    let plan = plan_of(vec![run_stage()]);
    let two = Tangent {
        second_program: Some(3),
        ..Tangent::default()
    };
    let derived = RunTangentPlan::derive(&plan, &tangent_rows(two));
    let [first, second] = derived.groups() else {
        panic!("two groups: {derived:?}");
    };
    assert_eq!((first.program(), second.program()), (1, 2));
    assert_eq!((first.output(2), first.output(3)), (Some(2), None));
    assert_eq!((second.output(2), second.output(3)), (None, Some(0)));
    assert_eq!(second.output(ELEMENTS - 1), Some(ELEMENTS - 4));
    assert_eq!(derived.group_of(2), Some(0));
    assert_eq!(derived.group_of(3), Some(1));
}

#[test]
fn a_row_that_no_output_answers_ends_the_group() {
    let short = Tangent {
        outputs: Some(ELEMENTS - 2),
        ..Tangent::default()
    };
    let mut expected = [Some(0); ELEMENTS];
    expected[ELEMENTS - 2..].fill(None);
    assert_eq!(groups_of(short), expected);
}

#[test]
fn only_the_blocks_of_a_declaration_run_are_grouped() {
    let rows = tangent_rows(Tangent::default());
    let run = plan_of(vec![run_stage()]);
    // The same singleton blocks, each a stage of its own.
    let explicit = AlgebraicProjectionPlan {
        blocks: run.blocks.scalar_blocks().to_vec().into(),
    };
    let derived = RunTangentPlan::derive(&explicit, &rows);
    assert!(derived.groups().is_empty());
    assert!((0..ELEMENTS).all(|block| derived.group_of(block).is_none()));

    // A block before the run moves its blocks, not its rows.
    let before = ProjectionStage::Explicit(AlgebraicProjectionBlock {
        rows: vec![0],
        y_indices: vec![0],
        ..Default::default()
    });
    let derived = RunTangentPlan::derive(&plan_of(vec![before, run_stage()]), &rows);
    let [group] = derived.groups() else {
        panic!("one group: {derived:?}");
    };
    assert_eq!(derived.group_of(0), None);
    assert_eq!((group.output(0), group.output(1)), (None, Some(0)));
    assert_eq!(group.output(ELEMENTS), Some(ELEMENTS - 1));
    assert_eq!(derived.group_of(ELEMENTS), Some(0));
}
