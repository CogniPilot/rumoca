//! The seed read list of a directional program: complete, and only for a
//! program whose success may stand for a repetition.

use super::*;
use crate::{TensorInputKind, resolve_indexed_slot};

fn indexed(count: usize) -> Vec<LinearOp> {
    vec![
        LinearOp::LoadP { dst: 0, index: 0 },
        LinearOp::LoadIndexedSeed {
            dst: 1,
            base: 5,
            count,
            index: 0,
        },
        LinearOp::StoreOutput { src: 1 },
    ]
}

#[test]
fn a_runtime_indexed_seed_reads_every_slot_its_index_can_select() {
    for count in [0, 1, 3] {
        let reads = reusable_seed_reads(&indexed(count)).unwrap();
        for index in [-2.0, 0.0, 0.6, 2.0, 9.0, f64::NAN] {
            let slot = resolve_indexed_slot(index, 5, count);
            assert!(reads.contains(&slot), "index {index} of {count} slots");
        }
        assert_eq!(reads.len(), count.max(1));
    }
}

#[test]
fn a_tensor_load_reads_one_seed_per_element_and_tangent_lane() {
    for (lanes, reads) in [(2, vec![2, 3, 4]), (3, (4..10).collect())] {
        let program = [
            LinearOp::LoadSeed { dst: 0, index: 4 },
            LinearOp::TensorLoad {
                dst_start: 1,
                input: TensorInputKind::Y,
                input_start: 0,
                count: 3,
                seed_start: Some(2),
                lanes,
            },
        ];
        assert_eq!(reusable_seed_reads(&program), Some(reads), "{lanes} lanes");
    }
}

#[test]
fn a_random_draw_has_no_reusable_reads() {
    let mut program = indexed(1);
    program.push(LinearOp::ImpureRandom {
        dst: 2,
        id: 0,
        call_site: 1,
    });
    assert_eq!(reusable_seed_reads(&program), None);
}

#[test]
fn a_block_gives_the_reads_of_its_own_programs_only() {
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("seed_reads.mo"),
        0,
        1,
    );
    let block = ScalarProgramBlock::with_program_spans(vec![indexed(2)], vec![span]).unwrap();
    assert_eq!(block.reusable_seed_reads(0), Some(vec![5, 6]));
    assert_eq!(block.reusable_seed_reads(1), None);
}
