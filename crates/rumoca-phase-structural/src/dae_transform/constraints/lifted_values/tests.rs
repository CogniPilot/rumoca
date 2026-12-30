//! The walk that remembers failures must issue exactly the proofs of the
//! plain depth-first walk (kept here as the reference), node for node, and
//! must stay polynomial on chains of additive rows where the plain walk is
//! exponential.

use super::*;
use crate::dae_transform::equalities::AdditiveInvariant;
use std::collections::BTreeSet;

/// A hand-made system: variable `v`'s coordinate is source expression `v`.
struct Toy {
    states: Vec<bool>,
    /// Source expressions whose shape differs from every other one.
    odd_shapes: BTreeSet<u32>,
}

impl ValueModel for Toy {
    fn is_state(&self, variable: u32) -> Option<bool> {
        self.states.get(variable as usize).copied()
    }

    fn same_shape(&self, left: u32, right: u32) -> bool {
        self.odd_shapes.contains(&left) == self.odd_shapes.contains(&right)
            && (!self.odd_shapes.contains(&left) || left == right)
    }
}

type Row = (Vec<(u32, bool)>, Vec<(u32, bool, bool)>);

fn operands((variables, invariants): &Row) -> AdditiveOperands {
    AdditiveOperands {
        variables: variables.clone(),
        invariants: invariants
            .iter()
            .map(|&(expression, negated, zero)| AdditiveInvariant {
                expression,
                negated,
                zero,
            })
            .collect(),
    }
}

/// Rows are numbered by position; row `r`'s residual is `1000 + r`. Every
/// row is listed at every variable it holds, as `collect` does.
fn facts(variable_count: usize, rows: &[Row]) -> AdditiveValueFacts {
    let mut facts = AdditiveValueFacts {
        rows: Vec::new(),
        incident: vec![Vec::new(); variable_count],
        coordinates: (0..variable_count)
            .map(|variable| Some(variable as u32))
            .collect(),
    };
    for (index, row) in rows.iter().enumerate() {
        for &(variable, _) in &row.0 {
            facts.incident[variable as usize].push(facts.rows.len());
        }
        facts.rows.push(ValueRow {
            residual: 1000 + index as u32,
            operands: operands(row),
        });
    }
    facts
}

/// A proof as comparable text, node by node.
fn issued(proof: Option<LiftedValueProof>) -> Option<(usize, Vec<String>)> {
    proof.map(|proof| {
        let nodes = proof
            .nodes()
            .iter()
            .map(|node| match node {
                ValueNode::Source(source) => format!("source {source}"),
                ValueNode::Sum { source, terms } => format!("sum {source} {terms:?}"),
            })
            .collect();
        (proof.root(), nodes)
    })
}

/// Today's walk, verbatim but for the model trait and an attempt counter.
struct ReferenceWalk<'facts, 'model> {
    facts: &'facts AdditiveValueFacts,
    model: &'model Toy,
    owner: u32,
    visiting: Vec<bool>,
    proved: Vec<Option<usize>>,
    nodes: Vec<ValueNode>,
    row_attempts: usize,
}

impl ReferenceWalk<'_, '_> {
    fn source(&mut self, expression: u32) -> usize {
        let index = self.nodes.len();
        self.nodes.push(ValueNode::Source(expression));
        index
    }

    fn variable(&mut self, variable: u32) -> Option<usize> {
        let index = variable as usize;
        if self.visiting[index] {
            return None;
        }
        if let Some(proved) = self.proved[index] {
            return Some(proved);
        }
        let coordinate = self.facts.coordinates[index]?;
        let proof = if self.model.is_state(variable)? {
            Some(self.source(coordinate))
        } else {
            self.visiting[index] = true;
            let proof = self.definition(variable, coordinate);
            self.visiting[index] = false;
            proof
        };
        self.proved[index] = proof;
        proof
    }

    fn definition(&mut self, variable: u32, coordinate: u32) -> Option<usize> {
        let facts = self.facts;
        for &row in &facts.incident[variable as usize] {
            let row = &facts.rows[row];
            if row.residual == self.owner {
                continue;
            }
            let mut occurrences = row
                .operands
                .variables
                .iter()
                .filter(|&&(id, _)| id == variable);
            let &(_, negated) = occurrences.next()?;
            if occurrences.next().is_some() {
                continue;
            }
            self.row_attempts += 1;
            if let Some(proof) = self.sum(coordinate, &row.operands, Some((variable, negated))) {
                return Some(proof);
            }
        }
        None
    }

    fn sum(
        &mut self,
        source: u32,
        operands: &AdditiveOperands,
        solved: Option<(u32, bool)>,
    ) -> Option<usize> {
        let mut terms = Vec::new();
        let flip = solved.is_some_and(|(_, negated)| !negated);
        for &(variable, negated) in &operands.variables {
            if solved.is_some_and(|(target, _)| variable == target) {
                continue;
            }
            let coordinate = self.facts.coordinates[variable as usize]?;
            if !self.model.same_shape(source, coordinate) {
                return None;
            }
            terms.push((self.variable(variable)?, negated != flip));
        }
        for invariant in &operands.invariants {
            if !invariant.zero {
                terms.push((self.source(invariant.expression), invariant.negated != flip));
            }
        }
        let index = self.nodes.len();
        self.nodes.push(ValueNode::Sum {
            source,
            terms: terms.into_boxed_slice(),
        });
        Some(index)
    }
}

/// One lift question: the owner row's residual, the lifted variable, and
/// the definition's source expression with its operands.
struct Question {
    owner: u32,
    lifted: u32,
    definition: u32,
    operands: Row,
}

const DEFINITION: u32 = 5000;

fn reference(
    facts: &AdditiveValueFacts,
    toy: &Toy,
    question: &Question,
) -> (Option<(usize, Vec<String>)>, usize) {
    let count = facts.coordinates.len();
    let mut walk = ReferenceWalk {
        facts,
        model: toy,
        owner: question.owner,
        visiting: vec![false; count],
        proved: vec![None; count],
        nodes: Vec::new(),
        row_attempts: 0,
    };
    walk.visiting[question.lifted as usize] = true;
    let root = walk.sum(question.definition, &operands(&question.operands), None);
    let attempts = walk.row_attempts;
    (
        issued(root.map(|root| LiftedValueProof::issue(walk.nodes, root))),
        attempts,
    )
}

#[derive(Clone, Copy, Default)]
struct Controls {
    remember_every_failure: bool,
    ignore_new_proofs: bool,
}

fn remembering(
    facts: &AdditiveValueFacts,
    toy: &Toy,
    question: &Question,
    controls: Controls,
) -> (Option<(usize, Vec<String>)>, usize) {
    let mut search = facts.search();
    let mut walk = ValueWalk::new(&mut search, toy, question.owner, question.lifted);
    walk.remember_every_failure = controls.remember_every_failure;
    walk.ignore_new_proofs = controls.ignore_new_proofs;
    let root = walk.sum(question.definition, &operands(&question.operands), None);
    let attempts = walk.row_attempts;
    (
        issued(root.map(|root| LiftedValueProof::issue(walk.nodes, root))),
        attempts,
    )
}

/// The production entry point agrees with the walk driven here.
fn through_prove_in(
    search: &mut AdditiveValueSearch<'_>,
    toy: &Toy,
    question: &Question,
) -> Option<(usize, Vec<String>)> {
    issued(search.prove_in(
        toy,
        question.owner,
        question.lifted,
        question.definition,
        &operands(&question.operands),
    ))
}

fn row(variables: &[(u32, bool)]) -> Row {
    (variables.to_vec(), Vec::new())
}

/// Three variables: a = b + s1 | a = s5; b = c + s2 | b = s3;
/// c = a + s4. Asked for a first, b is proved by its *second* row (its
/// first needs c, which needs a, cut); asked for b first, by its first.
/// Variables: a 0, b 1, c 2, s1..s5 3..7 (states), lifted 8.
fn three_variables() -> (AdditiveValueFacts, Toy) {
    let rows = [
        row(&[(0, false), (1, true), (3, true)]),
        row(&[(0, false), (7, true)]),
        row(&[(1, false), (2, true), (4, true)]),
        row(&[(1, false), (5, true)]),
        row(&[(2, false), (0, true), (6, true)]),
    ];
    let states = vec![false, false, false, true, true, true, true, true, false];
    (
        facts(9, &rows),
        Toy {
            states,
            odd_shapes: BTreeSet::new(),
        },
    )
}

/// A case where a failure cut deep below a still-visited variable must be
/// searched again after a proof (rule 2): p = a + c is the only row of p;
/// c's rows reach p (cut, the shallowest) and a; a is proved after c failed.
/// Variables: p 0, a 1, b 2, c 3, s1..s6 4..9 (states), lifted 10.
fn proof_after_deep_cut() -> (AdditiveValueFacts, Toy) {
    let rows = [
        row(&[(0, false), (1, true), (3, true)]),
        row(&[(1, false), (2, true), (4, true)]),
        row(&[(1, false), (8, true)]),
        row(&[(2, false), (3, true), (5, true)]),
        row(&[(2, false), (6, true)]),
        row(&[(3, false), (0, true), (9, true)]),
        row(&[(3, false), (1, true), (7, true)]),
    ];
    let mut states = vec![true; 11];
    for variable in [0, 1, 2, 3, 10] {
        states[variable] = false;
    }
    (
        facts(11, &rows),
        Toy {
            states,
            odd_shapes: BTreeSet::new(),
        },
    )
}

fn hand_cases() -> Vec<(AdditiveValueFacts, Toy, Vec<Question>)> {
    let question = |lifted, operands: &[(u32, bool)]| Question {
        owner: 9999,
        lifted,
        definition: DEFINITION,
        operands: row(operands),
    };
    let (three, toy) = three_variables();
    let three_questions = vec![
        question(8, &[(0, false), (1, false)]),
        question(8, &[(1, false), (0, false)]),
        question(8, &[(0, false), (2, false)]),
        question(8, &[(2, false), (1, false), (0, true)]),
    ];
    let (deep, deep_toy) = proof_after_deep_cut();
    let deep_questions = vec![
        question(10, &[(0, false)]),
        question(10, &[(3, false), (0, false)]),
    ];
    // A chain whose proving row depends on the order: x1 = a; a = b; x2 = b (x1 1, x2 2
    // states; a 3, b 4), plus an owner row that must be skipped, a row
    // with a repeated variable, and a shape mismatch.
    let chain = facts(
        6,
        &[
            row(&[(1, false), (3, true)]),
            row(&[(3, false), (4, true)]),
            row(&[(2, false), (4, true)]),
            row(&[(5, false), (5, true), (1, true)]),
            row(&[(5, false), (3, true)]),
        ],
    );
    let chain_toy = Toy {
        states: vec![false, true, true, false, false, false],
        odd_shapes: BTreeSet::new(),
    };
    let chain_questions = vec![
        question(0, &[(3, false), (4, true)]),
        question(0, &[(5, false)]),
        Question {
            owner: 1001,
            lifted: 0,
            definition: DEFINITION,
            operands: row(&[(3, false)]),
        },
    ];
    let odd = facts(
        4,
        &[row(&[(1, false), (2, true)]), row(&[(1, false), (3, true)])],
    );
    let odd_toy = Toy {
        states: vec![false, false, true, true],
        odd_shapes: BTreeSet::from([2]),
    };
    let odd_questions = vec![question(0, &[(1, false)])];
    vec![
        (three, toy, three_questions),
        (deep, deep_toy, deep_questions),
        (chain, chain_toy, chain_questions),
        (odd, odd_toy, odd_questions),
    ]
}

/// A small deterministic generator, so the random systems are the same on
/// every run.
struct Lcg(u64);

impl Lcg {
    fn next(&mut self) -> u64 {
        self.0 = self
            .0
            .wrapping_mul(6_364_136_223_846_793_005)
            .wrapping_add(1_442_695_040_888_963_407);
        self.0 >> 33
    }

    fn below(&mut self, bound: u64) -> u32 {
        (self.next() % bound) as u32
    }
}

/// A random system; odd seeds build rows around a ring (each row holds a
/// variable and the next one), so that most searches meet a cut.
fn random_case(seed: u64) -> (AdditiveValueFacts, Toy, Vec<Question>) {
    let mut random = Lcg(seed);
    let ring = seed % 2 == 1;
    let count = 4 + random.below(8) as usize;
    let states = (0..count).map(|_| random.below(4) == 0).collect();
    let row_count = 3 + random.below(12) as usize;
    let rows: Vec<Row> = (0..row_count)
        .map(|row| {
            let width = 2 + random.below(3);
            let variables = (0..width)
                .map(|place| {
                    let variable = if ring && place < 2 {
                        ((row + place as usize) % count) as u32
                    } else {
                        random.below(count as u64)
                    };
                    (variable, random.below(2) == 0)
                })
                .collect();
            let invariants = if random.below(4) == 0 {
                vec![(
                    100 + random.below(50),
                    random.below(2) == 0,
                    random.below(3) == 0,
                )]
            } else {
                Vec::new()
            };
            (variables, invariants)
        })
        .collect();
    let odd_shapes = if random.below(5) == 0 {
        BTreeSet::from([random.below(count as u64)])
    } else {
        BTreeSet::new()
    };
    let questions = (0..4)
        .map(|_| {
            let definition = rows[random.below(row_count as u64) as usize].clone();
            Question {
                owner: if random.below(2) == 0 {
                    1000 + random.below(row_count as u64)
                } else {
                    9999
                },
                lifted: random.below(count as u64),
                definition: DEFINITION,
                operands: definition,
            }
        })
        .collect();
    (facts(count, &rows), Toy { states, odd_shapes }, questions)
}

/// Fixed seeds, so a red run repeats. A wrong rule shows in about 3 of
/// 1,000 plain random systems, so the count must be large.
const RANDOM_CASES: u64 = 50_000;

fn all_cases() -> Vec<(AdditiveValueFacts, Toy, Vec<Question>)> {
    let mut cases = hand_cases();
    cases.extend((0..RANDOM_CASES).map(random_case));
    cases
}

#[test]
fn remembered_failures_issue_the_plain_walks_proofs_node_for_node() {
    let mut proved = 0;
    for (case, (facts, toy, questions)) in all_cases().iter().enumerate() {
        let mut search = facts.search();
        for (index, question) in questions.iter().enumerate() {
            let (expected, _) = reference(facts, toy, question);
            let (actual, _) = remembering(facts, toy, question, Controls::default());
            assert_eq!(actual, expected, "case {case}, question {index}");
            assert_eq!(
                through_prove_in(&mut search, toy, question),
                expected,
                "case {case}, question {index}"
            );
            proved += usize::from(expected.is_some());
        }
    }
    assert!(proved > 10_000, "the cases must prove something: {proved}");
}

#[test]
fn the_proving_row_depends_on_the_order_and_stays_todays() {
    let (facts, toy) = three_variables();
    let ask = |operands: &[(u32, bool)]| Question {
        owner: 9999,
        lifted: 8,
        definition: DEFINITION,
        operands: row(operands),
    };
    let b_row = |question: &Question| {
        let (proof, _) = remembering(&facts, &toy, question, Controls::default());
        let (_, nodes) = proof.expect("a and b are provable");
        // b's coordinate is source 1: its Sum node names the row's other
        // operands, c (row 2) or s3 (row 3).
        nodes
            .iter()
            .find(|node| node.starts_with("sum 1 "))
            .cloned()
    };
    let a_first = b_row(&ask(&[(0, false), (1, false)]));
    let b_first = b_row(&ask(&[(1, false), (0, false)]));
    assert_ne!(a_first, b_first, "the order decides b's row");
    for question in [
        ask(&[(0, false), (1, false)]),
        ask(&[(1, false), (0, false)]),
    ] {
        assert_eq!(
            remembering(&facts, &toy, &question, Controls::default()).0,
            reference(&facts, &toy, &question).0
        );
    }
}

/// Controls: each rule is needed. Remembering every failure for good, or
/// keeping a cut failure after a new proof, must change some proof.
#[test]
fn controls_each_rule_is_what_keeps_the_proofs_exact() {
    for controls in [
        Controls {
            remember_every_failure: true,
            ..Controls::default()
        },
        Controls {
            ignore_new_proofs: true,
            ..Controls::default()
        },
    ] {
        let differs = all_cases().iter().any(|(facts, toy, questions)| {
            questions.iter().any(|question| {
                remembering(facts, toy, question, controls).0 != reference(facts, toy, question).0
            })
        });
        assert!(differs, "a broken rule went unseen");
    }
}

/// A ladder built like real rows: level `i` has x_i and y_i, and each of
/// them has two rows down to the next level, x_i = x_(i+1) | x_i = y_(i+1)
/// and y_i = x_(i+1) | y_i = -y_(i+1). Each row is listed at both its
/// variables, so every row also reads the level above. With no state at the
/// bottom nothing is provable, and the plain walk tries both rows at every
/// level: 2^levels.
fn ladder(levels: usize, state_at_bottom: bool) -> (AdditiveValueFacts, Toy) {
    let x = |level: usize| (2 * level) as u32;
    let y = |level: usize| (2 * level + 1) as u32;
    let count = 2 * (levels + 1) + 1;
    let mut rows = Vec::new();
    for level in 0..levels {
        rows.push(row(&[(x(level), false), (x(level + 1), true)]));
        rows.push(row(&[(x(level), false), (y(level + 1), true)]));
        rows.push(row(&[(y(level), false), (x(level + 1), true)]));
        rows.push(row(&[(y(level), false), (y(level + 1), false)]));
    }
    let mut states = vec![false; count];
    if state_at_bottom {
        states[x(levels) as usize] = true;
        states[y(levels) as usize] = true;
    }
    (
        facts(count, &rows),
        Toy {
            states,
            odd_shapes: BTreeSet::new(),
        },
    )
}

fn ladder_question(levels: usize) -> Question {
    Question {
        owner: 9999,
        lifted: (2 * (levels + 1)) as u32,
        definition: DEFINITION,
        operands: row(&[(0, false), (1, true)]),
    }
}

#[test]
fn a_ladder_that_is_exponential_today_stays_polynomial() {
    let reference_attempts = |levels| {
        let (facts, toy) = ladder(levels, false);
        reference(&facts, &toy, &ladder_question(levels)).1
    };
    let (small, larger) = (reference_attempts(10), reference_attempts(14));
    assert!(
        larger > 8 * small,
        "the plain walk grows exponentially: {small} -> {larger}"
    );
    for levels in [10, 14] {
        let (facts, toy) = ladder(levels, false);
        let question = ladder_question(levels);
        assert_eq!(
            remembering(&facts, &toy, &question, Controls::default()).0,
            reference(&facts, &toy, &question).0
        );
    }
    let attempts = |levels| {
        let (facts, toy) = ladder(levels, false);
        remembering(&facts, &toy, &ladder_question(levels), Controls::default()).1
    };
    let (twenty, forty) = (attempts(20), attempts(40));
    assert!(
        forty <= 8 * twenty.max(1),
        "remembered failures stay polynomial: {twenty} -> {forty}"
    );
    assert!(forty < 40 * 40 * 8, "a bounded number of attempts: {forty}");
}

#[test]
fn a_provable_ladder_gives_todays_proof() {
    for levels in [3, 6, 9] {
        let (facts, toy) = ladder(levels, true);
        let question = ladder_question(levels);
        let (expected, _) = reference(&facts, &toy, &question);
        assert!(
            expected.is_some(),
            "the ladder is provable from its bottom states"
        );
        assert_eq!(
            remembering(&facts, &toy, &question, Controls::default()).0,
            expected
        );
    }
}

/// Independently saturate signed balances from the available states. A row
/// can determine only its last unknown occurrence, never the withheld value.
fn closure(facts: &AdditiveValueFacts, toy: &Toy, owner: u32, lifted: u32) -> Vec<bool> {
    let mut known = toy.states.clone();
    loop {
        let mut changed = false;
        for row in facts.rows.iter().filter(|row| row.residual != owner) {
            let mut missing = row
                .operands
                .variables
                .iter()
                .map(|&(v, _)| v)
                .filter(|&v| !known[v as usize]);
            if let Some(target) = missing.next()
                && target != lifted
                && missing.next().is_none()
            {
                known[target as usize] = true;
                changed = true;
            }
        }
        if !changed {
            return known;
        }
    }
}

fn check_exclusions(facts: &AdditiveValueFacts, toy: &Toy, mask: u32) {
    let mut search = facts.search();
    for owner in facts.rows.iter().map(|r| r.residual).chain([u32::MAX]) {
        for lifted in 1..=3 {
            let expected = closure(facts, toy, owner, lifted);
            for target in 1..=3 {
                let terms = operands(&row(&[(target, false)]));
                let proof = search.prove_in(toy, owner, lifted, 500, &terms);
                assert_eq!(
                    proof.is_some(),
                    expected[target as usize],
                    "mask {mask:08b}, owner {owner}, lifted {lifted}, target {target}"
                );
            }
        }
    }
}

#[test]
fn independent_proofs_match_closure_for_small_balance_graphs() {
    let toy = Toy {
        states: vec![true, false, false, false],
        odd_shapes: BTreeSet::new(),
    };
    let balances = [
        row(&[(1, false), (0, true)]),
        row(&[(2, false), (0, true)]),
        row(&[(3, false), (0, true)]),
        row(&[(1, false), (2, true)]),
        row(&[(2, false), (3, true)]),
        row(&[(3, false), (1, true)]),
        row(&[(1, false), (2, true), (3, true)]),
        row(&[(1, false), (2, true), (2, true)]),
    ];
    for mask in 0..(1 << balances.len()) {
        let rows: Vec<_> = balances
            .iter()
            .enumerate()
            .filter(|(index, _)| mask & (1 << index) != 0)
            .map(|(_, balance)| balance.clone())
            .collect();
        check_exclusions(&facts(4, &rows), &toy, mask);
    }
}

#[test]
fn repeated_coordinates_check_dimensions_once_and_keep_all_signed_terms() {
    struct CountingModel(std::cell::Cell<usize>);
    impl ValueModel for CountingModel {
        fn is_state(&self, variable: u32) -> Option<bool> {
            Some(variable == 0)
        }

        fn same_shape(&self, _: u32, _: u32) -> bool {
            self.0.set(self.0.get() + 1);
            true
        }
    }

    let model = CountingModel(std::cell::Cell::new(0));
    let facts = facts(3, &[row(&[(1, false), (0, true)])]);
    let terms = operands(&row(&[(1, false), (0, true), (1, true), (0, false)]));
    let proof = facts
        .search()
        .prove_in(&model, 2000, 2, DEFINITION, &terms)
        .unwrap();
    let ValueNode::Sum { terms, .. } = &proof.nodes()[proof.root()] else {
        panic!("expected a signed sum");
    };
    assert_eq!(
        terms.as_ref(),
        &[(1, false), (0, true), (1, true), (0, false)]
    );
    assert_eq!(model.0.get(), 2);
}

#[test]
fn sparse_queries_reset_shape_refusals_and_lifted_coordinates() {
    let count = 8_000;
    let facts = facts(count, &[]);
    let toy = Toy {
        states: vec![true; count],
        odd_shapes: BTreeSet::from([1]),
    };
    let mut search = facts.search();
    let terms = operands(&row(&[(1, false)]));
    for (source, lifted, expected) in [(2, 3, false), (1, 3, true), (1, 1, false), (1, 2, true)] {
        let proof = search.prove_in(&toy, 2000, lifted, source, &terms);
        assert_eq!(proof.is_some(), expected);
        assert_eq!(search.touched.len(), if lifted == 1 { 1 } else { 2 });
    }
}
