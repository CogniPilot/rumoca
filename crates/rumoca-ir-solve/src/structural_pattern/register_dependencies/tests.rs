use super::*;

/// Cells the call-output family owning `register` has retained.
fn retained(registers: &DependencyRegisters, register: Reg) -> Option<usize> {
    let (family, _) = registers.pieces.at(register)?;
    let FamilyKind::Call { projected, .. } = &family.kind else {
        return None;
    };
    Some(projected.lock().unwrap().len())
}

fn call(registers: &mut DependencyRegisters, start: Reg, count: usize, index: usize) {
    registers.call_output(
        start,
        count,
        vec![CallInput::Whole(DependencyState::singleton(index))],
    );
}

#[test]
fn a_call_output_cell_is_projected_once_and_answers_the_same() {
    let mut registers = DependencyRegisters::default();
    call(&mut registers, 4, 3, 7);
    assert_eq!(retained(&registers, 4), Some(0));
    for _ in 0..3 {
        assert_eq!(*registers.state(5).unwrap(), DependencyState::singleton(7));
        assert_eq!(retained(&registers, 4), Some(1));
    }
    assert_eq!(*registers.state(6).unwrap(), DependencyState::singleton(7));
    assert_eq!(retained(&registers, 4), Some(2));
    // A range is answered from the family, not cell by cell.
    assert_eq!(
        registers.range(4, 3).unwrap(),
        DependencyState::singleton(7)
    );
    assert_eq!(retained(&registers, 4), Some(2));
    assert!(registers.state(7).is_none());
}

#[test]
fn a_reissued_register_is_projected_from_its_new_family() {
    let mut registers = DependencyRegisters::default();
    call(&mut registers, 4, 2, 7);
    assert_eq!(*registers.state(5).unwrap(), DependencyState::singleton(7));
    // A view captured before the register is reissued keeps the family it
    // read, with the cell that family retained.
    let captured = registers.view(4, 2).unwrap();
    call(&mut registers, 4, 2, 9);
    assert_eq!(retained(&registers, 4), Some(0));
    assert_eq!(*registers.state(5).unwrap(), DependencyState::singleton(9));
    assert_eq!(
        captured.strided(1, 1, 0).unwrap(),
        DependencyState::singleton(7)
    );
}

#[test]
fn shared_children_and_multiple_roots_include_each_parents_own_dependencies() {
    let mut registers = DependencyRegisters::default();
    registers.load(0, 3, 1, Some(12), None);
    let shared = registers.view(0, 3).unwrap();
    registers.overlay(3, 3, shared.clone(), DependencyState::singleton(2));
    registers.overlay(6, 3, shared, DependencyState::singleton(5));
    assert_eq!(
        registers
            .range(3, 6)
            .unwrap()
            .elements()
            .collect::<Vec<_>>(),
        [2, 5, 12, 13, 14]
    );
    assert_eq!(
        registers.state(7).unwrap().elements().collect::<Vec<_>>(),
        [5, 13]
    );
    assert!(registers.range(3, 7).is_none());
}

#[test]
fn only_call_output_families_retain_cells() {
    let mut registers = DependencyRegisters::default();
    registers.load(0, 4, 1, Some(10), None);
    let source = registers.view(0, 4).unwrap();
    registers.transpose(4, source, 2, 2, 1);
    for _ in 0..2 {
        assert_eq!(*registers.state(5).unwrap(), DependencyState::singleton(12));
    }
    assert_eq!(retained(&registers, 0), None);
    assert_eq!(retained(&registers, 5), None);
}

#[test]
fn scalar_loads_match_captured_interleaved_views() {
    let mut registers = DependencyRegisters::default();
    registers.load(4, 3, 2, Some(7), Some(12));
    let captured = registers.view(4, 6).unwrap();
    for (index, expected) in [7, 12, 8, 13, 9, 14].into_iter().enumerate() {
        let direct = registers.state(4 + index as Reg).unwrap();
        assert_eq!(*direct, DependencyState::singleton(expected));
        assert_eq!(*direct, captured.strided(index, 1, 0).unwrap());
    }
    registers.load(5, 2, 2, None, Some(100));
    assert_eq!(*registers.state(5).unwrap(), DependencyState::Empty);
    assert_eq!(
        *registers.state(6).unwrap(),
        DependencyState::singleton(100)
    );
    assert_eq!(
        captured.strided(2, 1, 0).unwrap(),
        DependencyState::singleton(8)
    );
    assert_eq!(*registers.state(9).unwrap(), DependencyState::singleton(14));
    assert!(registers.state(10).is_none());
}

#[test]
fn single_load_and_walk_both_reject_dependency_index_overflow() {
    let mut registers = DependencyRegisters::default();
    registers.load(0, 3, 1, Some(usize::MAX - 1), None);
    assert!(registers.state(2).is_none());
    assert!(registers.view(0, 3).unwrap().strided(2, 1, 0).is_none());
}
