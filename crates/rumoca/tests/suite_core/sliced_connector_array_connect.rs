//! MLS §9.1: `connect(a, b)` with array arguments connects element by element,
//! and a range slice is an ordinary array expression. An endpoint written
//! without subscripts, such as `drones.rendered` for `Entity drones[2]`, is the
//! array of `drones[i].rendered`, so a connect to a slice pairs exactly what
//! the equivalent for-loop pairs (rumoca #979).

use rumoca_ir_ast as ast;
use rumoca_ir_flat::EquationOrigin;
use rumoca_phase_flatten::flatten_ref;
use rumoca_phase_instantiate::instantiate_model;
use rumoca_phase_resolve::resolve;
use rumoca_phase_typecheck::typecheck_instanced;

const SOURCE: &str = r#"
package Sliced
  connector Rendered
    input Real x;
  end Rendered;
  model Entity
    Rendered rendered;
  equation
    rendered.x = 1;
  end Entity;
  model Sink
    parameter Integer n;
    Rendered entities[n];
  end Sink;
  model FullSlice
    Entity drones[2];
    Sink s(n = 2);
  equation
    connect(drones.rendered, s.entities[1:2]);
  end FullSlice;
  model Loop
    Entity drones[2];
    Sink s(n = 2);
  equation
    for i in 1:2 loop
      connect(drones[i].rendered, s.entities[i]);
    end for;
  end Loop;
  model PartSlice
    Entity drones[2];
    Entity gull;
    Sink s(n = 3);
  equation
    connect(drones.rendered, s.entities[1:2]);
    connect(gull.rendered, s.entities[3]);
  end PartSlice;
  model OffsetSlice
    parameter Integer o = 1;
    parameter Integer n = 2;
    Entity drone;
    Entity gulls[n];
    Sink render(n = o + n);
  equation
    connect(drone.rendered, render.entities[1]);
    connect(gulls.rendered, render.entities[o+1:o+n]);
  end OffsetSlice;
  model Render
    parameter Integer n;
    Rendered entities[n];
  end Render;
  model TwoSinks "two component arrays, each on parameter-offset slices of two sinks"
    parameter Integer nDrones = 2;
    parameter Integer nGulls = 3;
    final parameter Integer oGulls = nDrones;
    Entity drones[nDrones];
    Entity gulls[nGulls];
    Render render(n = nDrones + nGulls);
    Render collision(n = nDrones + nGulls);
  equation
    connect(drones.rendered, render.entities[1:nDrones]);
    connect(gulls.rendered, render.entities[oGulls+1:oGulls+nGulls]);
    connect(gulls.rendered, collision.entities[1:nGulls]);
    connect(drones.rendered, collision.entities[nGulls+1:nGulls+nDrones]);
  end TwoSinks;
  model NoGulls = TwoSinks(nGulls = 0) "the gull slices are empty";
  connector Outer
    Rendered r;
  end Outer;
  connector Pair = Outer[2] "the array dimension comes from the alias";
  model Box
    Pair outs;
  equation
    outs[1].r.x = 1;
    outs[2].r.x = 2;
  end Box;
  model AliasSlice
    Box box;
    Sink s(n = 3);
    Entity extra;
  equation
    connect(box.outs.r, s.entities[1:2]);
    connect(extra.rendered, s.entities[3]);
  end AliasSlice;
  model AliasLoop
    Box box;
    Sink s(n = 3);
    Entity extra;
  equation
    for i in 1:2 loop
      connect(box.outs[i].r, s.entities[i]);
    end for;
    connect(extra.rendered, s.entities[3]);
  end AliasLoop;
  model Panel
    Sink bays[3](each n=2);
  end Panel;
  model FixedPort
    Panel racks[2];
    Entity first[2,3];
    Entity second[2,3];
  equation
    connect(racks.bays.entities[1], first.rendered);
    connect(second.rendered, racks.bays.entities[2]);
  end FixedPort;
end Sliced;
"#;

fn flatten_model(model_name: &str) -> rumoca_ir_flat::Model {
    let def = rumoca_phase_parse::parse_to_ast(SOURCE, "sliced_connect.mo")
        .expect("parse should succeed");
    let mut tree = ast::ClassTree::from_parsed(def);
    tree.source_map.add("sliced_connect.mo", SOURCE);
    let parsed = rumoca_ir_ast::ParsedTree::new(tree);
    let resolved = resolve(parsed).expect("resolve should succeed");
    let tree = resolved.inner();
    let mut overlay = instantiate_model(tree, model_name).expect("instantiate should succeed");
    typecheck_instanced(tree, &mut overlay, model_name).expect("typecheck should succeed");
    flatten_ref(tree, &overlay, model_name).expect("flatten should succeed")
}

/// The connection equations a model has, as sorted `lhs = rhs` pairs, and the
/// number of scalar equations in all.
fn connections(model_name: &str) -> (Vec<String>, usize) {
    let flat = flatten_model(model_name);
    let mut pairs: Vec<String> = flat
        .equations
        .iter()
        .filter_map(|equation| match &equation.origin {
            EquationOrigin::Connection { lhs, rhs } => {
                let (a, b) = if lhs <= rhs { (lhs, rhs) } else { (rhs, lhs) };
                Some(format!("{a} = {b}"))
            }
            _ => None,
        })
        .collect();
    pairs.sort();
    let scalars = flat
        .equations
        .iter()
        .map(|equation| equation.scalar_count)
        .sum();
    (pairs, scalars)
}

#[test]
fn a_connect_to_a_range_slice_pairs_each_element_like_the_for_loop() {
    let (looped, loop_scalars) = connections("Sliced.Loop");
    assert_eq!(
        looped,
        vec![
            "drones[1].rendered.x = s.entities[1].x",
            "drones[2].rendered.x = s.entities[2].x"
        ]
    );
    let (sliced, slice_scalars) = connections("Sliced.FullSlice");
    assert_eq!(sliced, looped, "a full slice pairs what the for-loop pairs");
    assert_eq!(slice_scalars, loop_scalars, "and no equation more");
}

#[test]
fn a_partial_and_an_offset_slice_pair_each_element_once() {
    let (part, part_scalars) = connections("Sliced.PartSlice");
    assert_eq!(
        part,
        vec![
            "drones[1].rendered.x = s.entities[1].x",
            "drones[2].rendered.x = s.entities[2].x",
            "gull.rendered.x = s.entities[3].x",
        ]
    );
    // Three entities each set their x, and three connections each equate a pair.
    assert_eq!(part_scalars, 6);
    let (offset, offset_scalars) = connections("Sliced.OffsetSlice");
    assert_eq!(
        offset,
        vec![
            "drone.rendered.x = render.entities[1].x",
            "gulls[1].rendered.x = render.entities[2].x",
            "gulls[2].rendered.x = render.entities[3].x",
        ]
    );
    assert_eq!(offset_scalars, 6);
}

/// The connection sets a model's connection equations form, each sorted, so
/// rows do not depend on which spanning pairs flatten chose.
fn connection_sets(model_name: &str) -> Vec<Vec<String>> {
    let (pairs, _) = connections(model_name);
    let mut sets: Vec<Vec<String>> = Vec::new();
    for pair in &pairs {
        let (a, b) = pair.split_once(" = ").expect("a pair");
        let found: Vec<usize> = sets
            .iter()
            .enumerate()
            .filter(|(_, set)| set.iter().any(|name| name == a || name == b))
            .map(|(index, _)| index)
            .collect();
        let mut merged = vec![a.to_string(), b.to_string()];
        for index in found.into_iter().rev() {
            merged.extend(sets.remove(index));
        }
        merged.sort();
        merged.dedup();
        sets.push(merged);
    }
    sets.sort();
    sets
}

#[test]
fn two_component_arrays_on_offset_slices_of_two_sinks_join_the_right_sets() {
    let set = |entity: &str, render: usize, collision: usize| {
        let mut names = vec![
            format!("{entity}.rendered.x"),
            format!("render.entities[{render}].x"),
            format!("collision.entities[{collision}].x"),
        ];
        names.sort();
        names
    };
    let mut expected = vec![
        set("drones[1]", 1, 4),
        set("drones[2]", 2, 5),
        set("gulls[1]", 3, 1),
        set("gulls[2]", 4, 2),
        set("gulls[3]", 5, 3),
    ];
    expected.sort();
    assert_eq!(connection_sets("Sliced.TwoSinks"), expected);
    // With no gulls, their slices are empty and the drones keep their places.
    let mut drones_only = vec![set("drones[1]", 1, 1), set("drones[2]", 2, 2)];
    drones_only.sort();
    assert_eq!(connection_sets("Sliced.NoGulls"), drones_only);
}

#[test]
fn a_dimension_carried_by_a_type_alias_takes_the_range_index() {
    // `outs` is an array only through its type (`connector Pair = Outer[2]`).
    // A connect of `box.outs.r` to a slice pairs what the for-loop over
    // `box.outs[i].r` pairs, and no equation more.
    let (looped, loop_scalars) = connections("Sliced.AliasLoop");
    assert_eq!(looped.len(), 3);
    let (sliced, slice_scalars) = connections("Sliced.AliasSlice");
    assert_eq!(sliced, looped);
    assert_eq!(slice_scalars, loop_scalars);
}

#[test]
fn a_fixed_port_preserves_the_free_axes_of_enclosing_arrays() {
    let mut expected = Vec::new();
    for rack in 1..=2 {
        for bay in 1..=3 {
            for (port, group) in [(1, "first"), (2, "second")] {
                let mut pair = vec![
                    format!("{group}[{rack},{bay}].rendered.x"),
                    format!("racks[{rack}].bays[{bay}].entities[{port}].x"),
                ];
                pair.sort();
                expected.push(pair);
            }
        }
    }
    expected.sort();
    assert_eq!(connection_sets("Sliced.FixedPort"), expected);
}
