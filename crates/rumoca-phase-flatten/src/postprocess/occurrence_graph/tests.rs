use super::{DefId, InstanceId, OccurrenceGraph, PathCursor, flat};
use PathCursor::At;
use flat::InstanceKind::{Aggregate, Class, Materialized};

fn add(
    model: &mut flat::Model,
    owner: Option<InstanceId>,
    declaration: Option<DefId>,
    indices: &[i64],
    kind: flat::InstanceKind,
) -> InstanceId {
    model.materialize_instance(flat::InstanceRelation {
        owner,
        declaration,
        indices: indices.into(),
        kind,
    })
}

#[test]
fn inherited_arrays_expand_in_element_order_and_stay_in_their_own_scope() {
    let mut model = flat::Model::new();
    let component = add(&mut model, None, None, &[], Aggregate);
    let scope = add(&mut model, Some(component), None, &[], Class);
    let base = add(&mut model, Some(scope), None, &[], Class);
    let field = DefId::new(9);
    let [last, first, third, second] = [[2, 2], [1, 1], [2, 1], [1, 2]]
        .map(|indices| add(&mut model, Some(base), Some(field), &indices, Materialized));
    let graph = OccurrenceGraph::build(&model);
    let array = graph.select_member(At(component), field, &[]).unwrap();
    let (shape, elements) = graph.pending_elements(array).unwrap();
    assert_eq!(shape.dimensions(), &[2, 2]);
    assert_eq!(elements, [first, second, third, last].map(At));
    assert_eq!(graph.apply_indices(array, &[2, 1]), Some(At(third)));

    let local = add(&mut model, Some(scope), Some(field), &[1, 1], Materialized);
    let graph = OccurrenceGraph::build(&model);
    assert_eq!(
        graph.select_member(At(component), field, &[1, 1]),
        Some(At(local))
    );
    assert_eq!(graph.select_member(At(component), field, &[2, 1]), None);
    assert_eq!(
        graph.select_member(At(base), field, &[1, 1]),
        Some(At(first))
    );
}

#[test]
fn duplicate_indices_and_holes_never_invent_an_element_or_shape() {
    let mut model = flat::Model::new();
    let scope = add(&mut model, None, None, &[], Class);
    let field = DefId::new(4);
    let first = add(&mut model, Some(scope), Some(field), &[1], Materialized);
    for index in [3, 3] {
        add(&mut model, Some(scope), Some(field), &[index], Materialized);
        let graph = OccurrenceGraph::build(&model);
        let array = graph.select_member(At(scope), field, &[]).unwrap();
        assert_eq!(graph.apply_indices(array, &[1]), Some(At(first)));
        assert_eq!(graph.apply_indices(array, &[2]), None);
        assert!(graph.pending_elements(array).is_none());
    }
    let graph = OccurrenceGraph::build(&model);
    assert_eq!(graph.select_member(At(scope), field, &[3]), None);
}

#[test]
fn an_aggregate_with_two_class_bodies_has_no_unique_scope() {
    let mut model = flat::Model::new();
    let component = add(&mut model, None, None, &[], Aggregate);
    let body = add(&mut model, Some(component), None, &[], Class);
    let field = DefId::new(2);
    let member = add(&mut model, Some(body), Some(field), &[], Materialized);
    let graph = OccurrenceGraph::build(&model);
    assert_eq!(
        graph.select_member(At(component), field, &[]),
        Some(At(member))
    );
    add(&mut model, Some(component), None, &[], Class);
    let graph = OccurrenceGraph::build(&model);
    assert_eq!(graph.select_member(At(component), field, &[]), None);
}
