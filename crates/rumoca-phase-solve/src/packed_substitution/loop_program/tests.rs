use rumoca_ir_solve::{SolveCompareOperator as Compare, SolveRealFormat};

use super::{Buffer, Index, LoopProgram, Predicate, Real, Step};

/// A working buffer `work` that the body stores through a literal and reads
/// only inside the predicates of an `If` and a `Require` (when `guarded`).
fn guarded_program(guarded: bool) -> LoopProgram {
    let read = || Index::Literal(0).read("work");
    let below = Predicate::Compare(Compare::Less, read(), Real::Literal(0.1));
    let above = Predicate::Compare(Compare::Greater, read(), Real::Literal(-0.1));
    let either = Predicate::Or(Box::new(below.clone()), Box::new(above.clone()));
    let both = Predicate::And(Box::new(below), Box::new(above));
    let store = Index::Literal(1).store("work", Real::Literal(0.3));
    let body = if guarded {
        vec![
            Step::If {
                test: either,
                body: vec![store],
            },
            Step::Require {
                test: both,
                rejected: Vec::new(),
            },
        ]
    } else {
        vec![store]
    };
    LoopProgram {
        symbol_hint: "guarded",
        real_format: SolveRealFormat::Binary64,
        direct_result: false,
        tables: Vec::new(),
        buffers: vec![Buffer {
            name: "work",
            length: 8,
            input: None,
            output: Some(0),
        }],
        body,
        status_output: None,
        tile: Vec::new(),
    }
}

/// A buffer the body reads only in a predicate is still read: the tile
/// takes it as a working buffer, and without the read it stays out.
#[test]
fn a_predicate_read_makes_a_stored_buffer_a_tile_working_buffer() {
    assert_eq!(guarded_program(true).with_tile(128, 16).tile, ["work"]);
    assert!(guarded_program(false).with_tile(128, 16).tile.is_empty());
}

/// Binary32 rounds every literal once to nearest, those inside predicates
/// included.
#[test]
fn a_binary32_program_rounds_the_literals_of_its_predicates() {
    let program = guarded_program(true).in_format(SolveRealFormat::Binary32);
    let printed = serde_json::to_string(&program.body).unwrap();
    for literal in [0.1_f32, -0.1, 0.3] {
        let bits = literal.to_bits();
        assert!(
            printed.contains(&format!("\"literal32\",\"value\":{bits}")),
            "{printed}"
        );
    }
    for literal in ["0.1", "-0.1", "0.3"] {
        assert!(
            !printed.contains(&format!("\"value\":{literal}")),
            "{printed}"
        );
    }
}
