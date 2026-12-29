//! One-based CSC pattern and fixed structural column ordering.

#[derive(Clone, Debug)]
pub(super) struct Pattern {
    pub starts: Vec<i64>,
    pub rows: Vec<i64>,
    pub order: Vec<i64>,
}

impl Pattern {
    pub(super) fn new(n: usize, coordinates: &[(usize, usize)]) -> Self {
        let mut starts = vec![0; n + 1];
        starts[0] = 1;
        let mut rows = Vec::with_capacity(coordinates.len());
        let mut graph = vec![Vec::new(); n];
        for &(row, col) in coordinates {
            starts[col + 1] += 1;
            rows.push(row as i64 + 1);
            if row != col {
                graph[row].push(col);
                graph[col].push(row);
            }
        }
        for j in 0..n {
            starts[j + 1] += starts[j];
            graph[j].sort_unstable();
            graph[j].dedup();
        }
        let order = reduce_profile(&mut graph)
            .into_iter()
            .map(|column| column as i64 + 1)
            .collect();
        Self {
            starts,
            rows,
            order,
        }
    }
}

/// Reverse Cuthill-McKee on the symmetrized pattern. Keep source order on
/// ties, in particular for an already banded system. Neither the ordering
/// nor its work arrays require a dense product of the pattern.
fn reduce_profile(graph: &mut [Vec<usize>]) -> Vec<usize> {
    let degree = graph.iter().map(Vec::len).collect::<Vec<_>>();
    let by_degree = |&index: &usize| (degree[index], index);
    let mut roots: Vec<_> = (0..graph.len()).collect();
    roots.sort_unstable_by_key(by_degree);
    for neighbors in graph.iter_mut() {
        neighbors.sort_unstable_by_key(by_degree);
    }
    let mut seen = vec![false; graph.len()];
    let mut order = Vec::with_capacity(graph.len());
    for root in roots {
        if seen[root] {
            continue;
        }
        let mut next = order.len();
        seen[root] = true;
        order.push(root);
        while next < order.len() {
            let current = order[next];
            next += 1;
            order.extend(
                graph[current]
                    .iter()
                    .copied()
                    .filter(|&i| !std::mem::replace(&mut seen[i], true)),
            );
        }
    }
    order.reverse();
    let mut positions = vec![0; order.len()];
    for (j, &column) in order.iter().enumerate() {
        positions[column] = j;
    }
    if profile(graph, |i| positions[i]) < profile(graph, |i| i) {
        order
    } else {
        (0..graph.len()).collect()
    }
}

fn profile(graph: &[Vec<usize>], position: impl Fn(usize) -> usize) -> u128 {
    graph
        .iter()
        .enumerate()
        .map(|(i, neighbors)| {
            let diagonal = position(i);
            let first = neighbors
                .iter()
                .map(|&j| position(j))
                .fold(diagonal, usize::min);
            (diagonal - first) as u128
        })
        .sum()
}
