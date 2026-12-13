//! A population written over arrays lowers its derivative families to one
//! `Map` each, whatever its size. Each point of a structured family is lowered
//! by its own scalar compiler, which reads one lane of every operand: packing
//! an elementwise array operation there would materialize every lane for every
//! point, which is quadratic in the family's extent (a 3000-row population
//! took a minute and 2.4 GB to lower), and the family stays scalar.

use rumoca::Compiler;
use rumoca_ir_solve::{ComputeNode, SolveModel};
use rumoca_sim::SimOptions;

fn source(n: usize) -> String {
    format!(
        r#"
model School
  parameter Integer N = {n};
  parameter Real k[N] = {{1 + i / N for i in 1:N}};
  Real x[N](each start = 1, each fixed = true);
  Real v[N](each start = 0, each fixed = true);
equation
  der(x) = v;
  der(v) = -k .* x - 0.1 * v;
end School;
"#
    )
}

fn lower(n: usize) -> SolveModel {
    let compiled = Compiler::new()
        .model("School")
        .compile_str(&source(n), "School.mo")
        .unwrap_or_else(|error| panic!("School[{n}] compiles: {error:?}"));
    rumoca_sim::lower_dae_for_simulation(&compiled.dae, &SimOptions::default())
        .unwrap_or_else(|error| panic!("School[{n}] lowers: {error:?}"))
}

/// The derivative block's maps as (domain extent, base operation count), and
/// its node count.
fn derivative_maps(model: &SolveModel) -> (Vec<(usize, usize)>, usize) {
    let block = &model.problem.continuous.derivative_rhs;
    let maps = block
        .nodes
        .iter()
        .filter_map(|node| match node {
            ComputeNode::Map {
                domain, base_ops, ..
            } => Some((
                domain.scalar_count().expect("a valid family domain"),
                base_ops.len(),
            )),
            _ => None,
        })
        .collect();
    (maps, block.nodes.len())
}

#[test]
fn both_derivative_families_of_a_population_are_one_map_each_at_any_size() {
    let (small, small_nodes) = derivative_maps(&lower(8));
    let (large, large_nodes) = derivative_maps(&lower(200));
    // der(x) = v and der(v) = -k .* x - 0.1 * v: one Map each, over every row.
    assert_eq!(small.len(), 2, "two Maps at N = 8: {small:?}");
    assert!(small.iter().all(|(rows, _)| *rows == 8), "{small:?}");
    assert!(large.iter().all(|(rows, _)| *rows == 200), "{large:?}");
    // The lowered program does not grow with the population.
    let ops = |maps: &[(usize, usize)]| maps.iter().map(|(_, ops)| *ops).collect::<Vec<_>>();
    assert_eq!(ops(&small), ops(&large), "the base programs depend on N");
    assert_eq!(
        small_nodes, large_nodes,
        "the derivative block grows with N"
    );
}

/// The serialized Solve problem doesn't grow with the population either: the
/// given initial states and the position/velocity pairs are written as runs
/// of consecutive indices, so 200 rows serialize within a few bytes of 8.
#[test]
fn the_serialized_solve_problem_of_a_population_does_not_grow_with_it() {
    let bytes = |n: usize| {
        serde_json::to_vec(&lower(n).problem)
            .unwrap_or_else(|error| panic!("School[{n}] serializes: {error}"))
            .len()
    };
    let (small, large) = (bytes(8), bytes(200));
    assert!(
        large <= small + small / 20,
        "the Solve problem grows with N: {small} B at N = 8, {large} B at N = 200"
    );
}
