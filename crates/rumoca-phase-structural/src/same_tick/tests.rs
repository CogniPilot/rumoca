mod event_fact_tests;

use rumoca_core::{SourceMap, Span, TypeId, VarName};

use super::reads::{
    collect_condition_same_instant_reads_except, collect_condition_same_instant_reads_pruned,
};
use super::*;

#[test]
fn selected_value_writers_are_opaque_and_clock_exchange_is_typed_refused() {
    let text = "discrete Boolean m[2]; m[1]=true; m[2]=false;";
    let mut sources = SourceMap::new();
    let source = sources.add("SelectedClockOwner.mo", text);
    let at = dae::DaeProvenance::source(Span::from_offsets(source, 0, text.len())).unwrap();
    let model = dae::Dae::construct(sources, |model| {
        let ty = model.types(|types| {
            types.derived(dae::ValueType::array(dae::ScalarType::Boolean, [2]), at)
        })?;
        let variable = model.variables(|variables| {
            variables.discrete_value(
                VarName::new("m"),
                ty,
                at,
                dae::VariableAttributes::default(),
            )
        })?;
        let targets = [
            model.discrete_value_element(variable, &[1], at)?,
            model.discrete_value_element(variable, &[2], at)?,
        ];
        let value = model.expressions(|expressions| {
            expressions.at(at).literal(dae::DaeLiteral::Boolean(true))
        })?;
        model.b1c_selected(targets, |topology| {
            topology.selected_owner(at, targets, |owner| owner.always(at, [(value, at); 2]))?;
            Ok(())
        })
    })
    .unwrap();
    model.inspect(|view| {
            let definitions = SameTickDefinitions::derive(view, &oriented_plan(view)).unwrap();
            let variable = view.variables().next().unwrap().0;
            assert!(definitions.definition(variable.index()).is_none());
            assert!(!definitions.refreshes_on_tick(variable.index()));
            let producer = SameTickProducer {
                read_context: SameTickReadContext::ClockPartition,
                clock_domains: vec![0],
                targets: vec![variable],
                value_reads: vec![],
                condition_reads: vec![],
                span: at.span(),
            };
            assert!(matches!(issue_same_tick_schedule(view, &definitions, &[producer], &BTreeSet::new(), &ClockCoincidence::never()),
                Err(SameTickOrderError::UnsupportedSelectedTarget { span, .. }) if span == at.span()));
        });
}

#[test]
fn condition_read_projection_prunes_only_the_issued_expression() {
    let mut sources = SourceMap::new();
    let source = sources.add("entry-read.mo", "discrete Integer n; discrete Real a;");
    let at = dae::DaeProvenance::source(Span::from_offsets(source, 0, 35)).unwrap();
    let model = dae::Dae::construct(sources, |model| {
        let variables = define_fixture_variables(model, at)?;
        let rows = define_fixture_rows(model, variables, at)?;
        define_fixture_equations(model, Wiring::Aliases, variables, rows, at)?;
        let (integer_guard, real_guard) = model.expressions(|expressions| {
            let n = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::DiscreteValue(variables.n))?;
            let a = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::DiscreteReal(variables.a))?;
            let one = expressions.at(at).literal(dae::DaeLiteral::Integer(1))?;
            let zero = expressions.at(at).literal(dae::DaeLiteral::Real(0.0))?;
            Ok((
                expressions
                    .at(at)
                    .binary(dae::BinaryOperator::GreaterEqual, n, one)?,
                expressions
                    .at(at)
                    .binary(dae::BinaryOperator::Greater, a, zero)?,
            ))
        })?;
        model.conditions(|conditions| {
            let integer = conditions.reserve(at)?;
            conditions.define(integer, dae::ConditionInput::Discrete(integer_guard), at)?;
            let real = conditions.reserve(at)?;
            conditions.define(real, dae::ConditionInput::Discrete(real_guard), at)?;
            let both = conditions.reserve(at)?;
            conditions.define(both, dae::ConditionInput::And(integer, real), at)
        })
    })
    .unwrap();
    model.inspect(|view| {
        let root = view.conditions().last().unwrap().0;
        let dae::ConditionOperation::Discrete(integer_guard) =
            view.conditions().next().unwrap().1.operation()
        else {
            panic!("issued integer condition");
        };
        let index = |name: &str| {
            view.variables()
                .find(|(_, v)| v.name().as_str() == name)
                .unwrap()
                .0
                .index()
        };
        let mut direct = BTreeSet::new();
        collect_condition_same_instant_reads(view, root, &mut direct);
        assert_eq!(direct, BTreeSet::from([index("n"), index("a")]));
        let mut projected = BTreeSet::new();
        collect_condition_same_instant_reads_pruned(
            view,
            root,
            &BTreeSet::new(),
            |id| id == integer_guard,
            &mut projected,
        );
        assert_eq!(projected, BTreeSet::from([index("a")]));
    });
}

/// Which same-tick paths the fixture wires between its coordinates.
///
/// One fixture shape for every test keeps each test's *own* assertion about
/// ordering, refusal, or closure the only thing that varies, so a
/// regression cannot hide behind a differently shaped model.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Wiring {
    /// `aAlias = a` (matching value types, so the causal elimination owns
    /// it) and `nAlias = n` as a `B.1c` value alias of the Integer producer
    /// (which the causal elimination declines entirely).
    Aliases,
    /// The `Aliases` wiring plus a second, conflicting definition of
    /// `ambiguous`: two writers, so no exact definition exists.
    AliasesAndAmbiguousWriter,
}

#[derive(Clone, Copy)]
struct FixtureVariables<'dae> {
    a: dae::DiscreteRealId<'dae>,
    b: dae::DiscreteRealId<'dae>,
    n: dae::DiscreteValueId<'dae>,
    a_alias: dae::AlgebraicId<'dae>,
    n_alias: dae::DiscreteValueId<'dae>,
    ambiguous: dae::AlgebraicId<'dae>,
}

struct FixtureRows<'dae> {
    alias: dae::ExprId<'dae>,
    ambiguous: [dae::ExprId<'dae>; 2],
    n_value: dae::ExprId<'dae>,
    n_alias_value: dae::ExprId<'dae>,
}

fn define_fixture_variables<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    at: dae::DaeProvenance,
) -> Result<FixtureVariables<'dae>, dae::DaeConstructionError> {
    let (real, integer) = dae.types(|types| {
        Ok((
            types.intern(
                TypeId::new(0),
                dae::ValueType::scalar(dae::ScalarType::Real),
                at,
            )?,
            types.intern(
                TypeId::new(1),
                dae::ValueType::scalar(dae::ScalarType::Integer),
                at,
            )?,
        ))
    })?;
    dae.variables(|variables| {
        Ok(FixtureVariables {
            a: variables.discrete_real(
                VarName::new("a"),
                real,
                at,
                dae::VariableAttributes::default(),
            )?,
            b: variables.discrete_real(
                VarName::new("b"),
                real,
                at,
                dae::VariableAttributes::default(),
            )?,
            n: variables.discrete_value(
                VarName::new("n"),
                integer,
                at,
                dae::VariableAttributes::default(),
            )?,
            a_alias: variables.algebraic(
                VarName::new("aAlias"),
                real,
                at,
                dae::VariableAttributes::default(),
            )?,
            n_alias: variables.discrete_value(
                VarName::new("nAlias"),
                integer,
                at,
                dae::VariableAttributes::default(),
            )?,
            ambiguous: variables.algebraic(
                VarName::new("ambiguous"),
                real,
                at,
                dae::VariableAttributes::default(),
            )?,
        })
    })
}

fn define_fixture_rows<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    variables: FixtureVariables<'dae>,
    at: dae::DaeProvenance,
) -> Result<FixtureRows<'dae>, dae::DaeConstructionError> {
    dae.expressions(|expressions| {
        let a_read = expressions
            .at(at)
            .coordinate(dae::CoordinateInput::DiscreteReal(variables.a))?;
        let b_read = expressions
            .at(at)
            .coordinate(dae::CoordinateInput::DiscreteReal(variables.b))?;
        expressions
            .at(at)
            .coordinate(dae::CoordinateInput::PreDiscreteReal(variables.a))?;
        let n_read = expressions
            .at(at)
            .coordinate(dae::CoordinateInput::DiscreteValue(variables.n))?;
        expressions
            .at(at)
            .coordinate(dae::CoordinateInput::DiscreteValue(variables.n_alias))?;
        let a_alias_read = expressions
            .at(at)
            .coordinate(dae::CoordinateInput::Algebraic(variables.a_alias))?;
        let ambiguous_read = expressions
            .at(at)
            .coordinate(dae::CoordinateInput::Algebraic(variables.ambiguous))?;
        let one = expressions.at(at).literal(dae::DaeLiteral::Integer(1))?;
        Ok(FixtureRows {
            alias: expressions.at(at).binary(
                dae::BinaryOperator::Subtract,
                a_alias_read,
                a_read,
            )?,
            ambiguous: [
                expressions
                    .at(at)
                    .binary(dae::BinaryOperator::Subtract, ambiguous_read, a_read)?,
                expressions
                    .at(at)
                    .binary(dae::BinaryOperator::Subtract, ambiguous_read, b_read)?,
            ],
            n_value: one,
            n_alias_value: n_read,
        })
    })
}

fn define_fixture_equations<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    wiring: Wiring,
    variables: FixtureVariables<'dae>,
    rows: FixtureRows<'dae>,
    at: dae::DaeProvenance,
) -> Result<(), dae::DaeConstructionError> {
    let ambiguous = if wiring == Wiring::AliasesAndAmbiguousWriter {
        rows.ambiguous.as_slice()
    } else {
        &[]
    };
    dae.continuous(|continuous| {
        continuous.equation(at, |equation| equation.residual(rows.alias))?;
        for &residual in ambiguous {
            continuous.equation(at, |equation| equation.residual(residual))?;
        }
        Ok(())
    })?;
    dae.b1c([variables.n, variables.n_alias], |topology| {
        topology.owner(at, [variables.n], |owner| {
            owner.always(at, [(rows.n_value, at)])
        })?;
        topology.owner(at, [variables.n_alias], |owner| {
            owner.always(at, [(rows.n_alias_value, at)])
        })?;
        Ok(())
    })
}

fn fixture(wiring: Wiring) -> dae::Dae {
    fixture_with(wiring, |_, _, _| Ok(()))
}

fn fixture_with(
    wiring: Wiring,
    extra: impl for<'dae> FnOnce(
        &mut dae::DaeConstruction<'dae>,
        FixtureVariables<'dae>,
        dae::DaeProvenance,
    ) -> Result<(), dae::DaeConstructionError>,
) -> dae::Dae {
    let mut sources = SourceMap::new();
    let text = "discrete Real a; discrete Real b; discrete Integer n; \
                    Real aAlias; Integer nAlias; Real ambiguous;";
    let source = sources.add("same-tick.mo", text);
    let span = Span::from_offsets(source, 0, text.len());
    let at = dae::DaeProvenance::source(span).unwrap();
    dae::Dae::construct(sources, |dae| {
        let variables = define_fixture_variables(dae, at)?;
        let rows = define_fixture_rows(dae, variables, at)?;
        define_fixture_equations(dae, wiring, variables, rows, at)?;
        extra(dae, variables, at)
    })
    .expect("the same-tick fixture is a valid DAE")
}

/// Distinct source activation and body predicates may read the same
/// coordinate (MLS §8.5 / SOLVE-C58). Only the activation's issued
/// condition identity is excluded, never all reads of that coordinate.
fn trigger_body_fixture() -> dae::Dae {
    fixture_with(Wiring::Aliases, |dae, variables, at| {
        let values = dae.expressions(|expressions| {
            let current = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::DiscreteReal(variables.a))?;
            let previous = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::PreDiscreteReal(variables.a))?;
            let zero = expressions.at(at).literal(dae::DaeLiteral::Real(0.0))?;
            Ok([
                expressions
                    .at(at)
                    .binary(dae::BinaryOperator::GreaterEqual, current, zero)?,
                expressions
                    .at(at)
                    .binary(dae::BinaryOperator::Greater, current, previous)?,
                expressions
                    .at(at)
                    .binary(dae::BinaryOperator::Greater, previous, zero)?,
            ])
        })?;
        define_trigger_body_conditions(dae, values, at)
    })
}

fn define_trigger_body_conditions<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    values: [dae::ExprId<'dae>; 3],
    at: dae::DaeProvenance,
) -> Result<(), dae::DaeConstructionError> {
    dae.conditions(|conditions| {
        let mut ids = Vec::new();
        for value in values {
            let id = conditions.reserve(at)?;
            conditions.define(id, dae::ConditionInput::Discrete(value), at)?;
            ids.push(id);
        }
        for body in [ids[1], ids[2]] {
            let guard = conditions.reserve(at)?;
            conditions.define(guard, dae::ConditionInput::And(ids[0], body), at)?;
        }
        Ok(())
    })
}

#[test]
fn trigger_identity_pruning_retains_the_same_coordinate_body_read() {
    trigger_body_fixture().inspect(|view| {
        let trigger = view.condition_id(0).unwrap();
        let body = view.condition_id(1).unwrap();
        let guard = view.condition_id(3).unwrap();
        assert_ne!(trigger, body, "independently issued predicates");
        let definitions = SameTickDefinitions::derive(view, &oriented_plan(view)).unwrap();
        let probe = Probe { view, definitions };
        let expected = BTreeSet::from([probe.index("a")]);
        let mut reads = BTreeSet::new();
        collect_condition_same_instant_reads(view, trigger, &mut reads);
        assert_eq!(reads, expected, "source trigger reads the coordinate");
        reads.clear();
        collect_condition_same_instant_reads_except(
            view,
            guard,
            &BTreeSet::from([trigger]),
            &mut reads,
        );
        assert_eq!(reads, expected, "body keeps its same-instant dependency");
    });
}

#[test]
fn trigger_identity_pruning_omits_the_trigger_only_dependency() {
    trigger_body_fixture().inspect(|view| {
        let trigger = view.condition_id(0).unwrap();
        let mut reads = BTreeSet::new();
        collect_condition_same_instant_reads_except(
            view,
            trigger,
            &BTreeSet::from([trigger]),
            &mut reads,
        );
        assert!(
            reads.is_empty(),
            "entry-only activation orders no body read"
        );
    });
}

#[test]
fn trigger_identity_pruning_keeps_pre_only_body_reads_in_the_history_lane() {
    trigger_body_fixture().inspect(|view| {
        let trigger = view.condition_id(0).unwrap();
        let guard = view.condition_id(4).unwrap();
        let mut reads = BTreeSet::new();
        collect_condition_same_instant_reads_except(
            view,
            guard,
            &BTreeSet::from([trigger]),
            &mut reads,
        );
        assert!(
            reads.is_empty(),
            "pre(a) does not observe a current producer"
        );
    });
}

/// One branded view plus the derived definitions, so a test names
/// coordinates the way the model author wrote them.
struct Probe<'dae> {
    view: dae::DaeView<'dae>,
    definitions: SameTickDefinitions<'dae>,
}

fn probe<R>(wiring: Wiring, body: impl for<'dae> FnOnce(&Probe<'dae>) -> R) -> R {
    fixture(wiring).inspect(|view| {
        let definitions = SameTickDefinitions::derive(view, &oriented_plan(view)).unwrap();
        body(&Probe { view, definitions })
    })
}

/// The fixture's causal discrete plan; every fixture row orients.
fn oriented_plan(view: dae::DaeView<'_>) -> crate::CausalDiscretePlan<'_> {
    match crate::CausalDiscretePlan::derive(view) {
        Ok(plan) => plan,
        Err(error) => panic!("fixture discrete rows orient: {error}"),
    }
}

impl<'dae> Probe<'dae> {
    fn variable(&self, name: &str) -> dae::VariableId<'dae> {
        self.view
            .variables()
            .find(|(_, node)| node.name().as_str() == name)
            .map(|(id, _)| id)
            .unwrap_or_else(|| panic!("fixture declares `{name}`"))
    }

    fn index(&self, name: &str) -> u32 {
        self.variable(name).index()
    }

    /// The bare same-instant read of one coordinate.
    fn read_of(&self, name: &str) -> dae::ExprId<'dae> {
        let target = self.index(name);
        (0..self.view.expression_count())
            .filter_map(|index| self.view.expression_id(index))
            .find(|&expression| {
                let mut reads = BTreeSet::new();
                collect_same_instant_reads(self.view, expression, &mut reads);
                reads.len() == 1
                    && reads.contains(&target)
                    && matches!(
                        self.view
                            .expression(expression)
                            .map(|node| node.operation()),
                        Some(dae::ExpressionOperation::Coordinate(_))
                    )
            })
            .unwrap_or_else(|| panic!("fixture contains a bare read of `{name}`"))
    }

    /// The one declaration span the fixture was built at.
    fn span(&self) -> Span {
        let expression = self
            .view
            .expression_id(0)
            .expect("the fixture declares expressions");
        self.view
            .expression(expression)
            .expect("checked fixture expression resolves")
            .provenance()
            .span()
    }

    fn producer(&self, target: &str, reads: &[dae::ExprId<'dae>]) -> SameTickProducer<'dae> {
        self.producer_on(target, reads, &[0])
    }

    fn producer_on(
        &self,
        target: &str,
        reads: &[dae::ExprId<'dae>],
        clock_domains: &[u32],
    ) -> SameTickProducer<'dae> {
        SameTickProducer {
            read_context: SameTickReadContext::ClockPartition,
            clock_domains: clock_domains.to_vec(),
            targets: vec![self.variable(target)],
            value_reads: reads.to_vec(),
            condition_reads: Vec::new(),
            span: self.span(),
        }
    }

    fn issue(
        &self,
        producers: &[SameTickProducer<'dae>],
    ) -> Result<Vec<SameTickStep<'dae>>, SameTickOrderError> {
        self.issue_with(producers, &ClockCoincidence::never())
    }

    fn issue_with(
        &self,
        producers: &[SameTickProducer<'dae>],
        coincidence: &ClockCoincidence,
    ) -> Result<Vec<SameTickStep<'dae>>, SameTickOrderError> {
        issue_same_tick_schedule(
            self.view,
            &self.definitions,
            producers,
            &BTreeSet::new(),
            coincidence,
        )
        .map(|schedule| schedule.steps)
    }

    /// The issued schedule rendered as names, so an assertion states the
    /// order a reader can check against the model text.
    fn issue_names(&self, producers: &[SameTickProducer<'dae>]) -> Vec<String> {
        self.issue_names_with(producers, &ClockCoincidence::never())
    }

    fn issue_names_with(
        &self,
        producers: &[SameTickProducer<'dae>],
        coincidence: &ClockCoincidence,
    ) -> Vec<String> {
        self.issue_with(producers, coincidence)
            .expect("the fixture schedule is issuable")
            .into_iter()
            .map(|step| match step {
                SameTickStep::Producer(index) => {
                    variable_name(self.view, producers[index].targets[0].index())
                }
                SameTickStep::IntermediateDefinition { variable, .. } => {
                    format!("<{}>", variable_name(self.view, variable.index()))
                }
            })
            .collect()
    }
}

#[test]
fn a_reverse_ordered_reader_is_issued_after_its_producer() {
    probe(Wiring::Aliases, |probe| {
        let a_read = probe.read_of("a");
        // Caller order is reader-first, exactly as the model text writes it.
        let producers = [probe.producer("b", &[a_read]), probe.producer("a", &[])];
        assert_eq!(probe.issue_names(&producers), ["a", "b"]);
    });
}

#[test]
fn an_exact_alias_is_issued_between_its_producer_and_its_reader() {
    probe(Wiring::Aliases, |probe| {
        let alias_read = probe.read_of("aAlias");
        let producers = [probe.producer("b", &[alias_read]), probe.producer("a", &[])];
        assert_eq!(probe.issue_names(&producers), ["a", "<aAlias>", "b"]);
    });
}

/// The F2 regression: a discrete-VALUE producer read through an alias the
/// causal elimination declines. Before the fix `nAlias` was silently
/// treated as current at tick entry, so the reader consumed the previous
/// tick's `n` and the issued schedule contained no intermediate at all.
#[test]
fn an_alias_of_a_discrete_value_producer_is_issued_as_an_intermediate() {
    probe(Wiring::Aliases, |probe| {
        assert!(
            CausalDefinitions::derive(probe.view)
                .definition_for_variable(probe.variable("nAlias"))
                .is_none(),
            "the causal elimination must not own this alias, or the test \
                 would not exercise the same-tick derivation"
        );
        let alias_read = probe.read_of("nAlias");
        let producers = [probe.producer("b", &[alias_read]), probe.producer("n", &[])];
        assert_eq!(probe.issue_names(&producers), ["n", "<nAlias>", "b"]);
    });
}

/// The F3 regression: inserting the alias must not hide the cycle. Before
/// the fix this exact shape was accepted and executed in an invented order.
#[test]
fn a_cycle_through_a_discrete_value_alias_is_rejected() {
    probe(Wiring::Aliases, |probe| {
        let alias_read = probe.read_of("nAlias");
        let b_read = probe.read_of("b");
        let producers = [
            probe.producer("b", &[alias_read]),
            probe.producer("n", &[b_read]),
        ];
        let error = probe
            .issue(&producers)
            .expect_err("a same-tick cycle through an alias must be rejected");
        assert!(
            matches!(error, SameTickOrderError::Cycle { .. }),
            "expected a cycle rejection, got {error:?}"
        );
    });
}

#[test]
fn a_direct_same_tick_cycle_is_rejected() {
    probe(Wiring::Aliases, |probe| {
        let a_read = probe.read_of("a");
        let b_read = probe.read_of("b");
        let producers = [
            probe.producer("b", &[a_read]),
            probe.producer("a", &[b_read]),
        ];
        assert!(matches!(
            probe.issue(&producers),
            Err(SameTickOrderError::Cycle { .. })
        ));
    });
}

#[test]
fn opposite_reads_on_disjoint_clocks_observe_held_entry_values() {
    probe(Wiring::Aliases, |probe| {
        let a_read = probe.read_of("a");
        let b_read = probe.read_of("b");
        let producers = [
            probe.producer_on("b", &[a_read], &[1]),
            probe.producer_on("a", &[b_read], &[2]),
        ];
        assert_eq!(probe.issue_names(&producers), ["b", "a"]);
    });
}

/// A whole-interval `shiftSample`/`subSample` reader lives on a clock
/// identity distinct from its source's, yet the two clocks fire together.
/// With the coincidence proved, the cross-clock read orders exactly like a
/// same-clock read, independent of caller (source equation) order.
#[test]
fn coincident_domains_order_a_cross_clock_read() {
    probe(Wiring::Aliases, |probe| {
        let a_read = probe.read_of("a");
        let coincidence = ClockCoincidence::of_pairs([(1, 2)]);
        // Caller order is reader-first, exactly as the model text writes it.
        let producers = [
            probe.producer_on("b", &[a_read], &[2]),
            probe.producer_on("a", &[], &[1]),
        ];
        assert_eq!(probe.issue_names_with(&producers, &coincidence), ["a", "b"]);
        // The owner-first caller order issues the same schedule.
        let swapped = [
            probe.producer_on("a", &[], &[1]),
            probe.producer_on("b", &[a_read], &[2]),
        ];
        assert_eq!(probe.issue_names_with(&swapped, &coincidence), ["a", "b"]);
    });
}

/// The same producers with no coincidence proof keep the held-entry read:
/// caller order is preserved because no exchange edge exists.
#[test]
fn never_coincident_domains_keep_the_caller_order() {
    probe(Wiring::Aliases, |probe| {
        let a_read = probe.read_of("a");
        let producers = [
            probe.producer_on("b", &[a_read], &[2]),
            probe.producer_on("a", &[], &[1]),
        ];
        assert_eq!(probe.issue_names(&producers), ["b", "a"]);
    });
}

/// Mutual same-instant reads across two coincident clocks are a genuine
/// same-tick algebraic loop and are rejected, mirroring the cross-clock
/// construction rejection in the Solve lowering.
#[test]
fn coincident_opposite_reads_are_rejected_as_a_cycle() {
    probe(Wiring::Aliases, |probe| {
        let a_read = probe.read_of("a");
        let b_read = probe.read_of("b");
        let producers = [
            probe.producer_on("b", &[a_read], &[1]),
            probe.producer_on("a", &[b_read], &[2]),
        ];
        assert!(matches!(
            probe.issue_with(&producers, &ClockCoincidence::of_pairs([(1, 2)])),
            Err(SameTickOrderError::Cycle { .. })
        ));
    });
}

#[test]
fn one_shared_domain_keeps_a_multi_clock_cycle_rejected() {
    probe(Wiring::Aliases, |probe| {
        let a_read = probe.read_of("a");
        let b_read = probe.read_of("b");
        let producers = [
            probe.producer_on("b", &[a_read], &[1, 2]),
            probe.producer_on("a", &[b_read], &[2, 3]),
        ];
        assert!(matches!(
            probe.issue(&producers),
            Err(SameTickOrderError::Cycle { .. })
        ));
    });
}

/// SDO-002's exception set: a history-lane read carries a strictly earlier
/// instant, so it orders nothing. Two producers reading each other's `pre`
/// lane are simultaneous, not cyclic.
#[test]
fn history_lane_reads_order_nothing() {
    probe(Wiring::Aliases, |probe| {
        let pre_a = (0..probe.view.expression_count())
            .filter_map(|index| probe.view.expression_id(index))
            .find(|&expression| {
                matches!(
                    probe
                        .view
                        .expression(expression)
                        .map(|node| node.operation()),
                    Some(dae::ExpressionOperation::Coordinate(
                        dae::CoordinateView::PreDiscreteReal(_)
                    ))
                )
            })
            .expect("fixture exposes a pre() coordinate");
        let mut reads = BTreeSet::new();
        collect_same_instant_reads(probe.view, pre_a, &mut reads);
        assert!(reads.is_empty(), "a pre() lane is not a same-instant read");
        let a_read = probe.read_of("a");
        let producers = [probe.producer("b", &[pre_a]), probe.producer("a", &[pre_a])];
        assert_eq!(probe.issue_names(&producers), ["b", "a"]);
        // ... while the ordinary read of the same coordinate does order.
        let ordered = [probe.producer("b", &[a_read]), probe.producer("a", &[])];
        assert_eq!(probe.issue_names(&ordered), ["a", "b"]);
    });
}

#[test]
fn two_producers_claiming_one_target_are_rejected() {
    probe(Wiring::Aliases, |probe| {
        let producers = [probe.producer("a", &[]), probe.producer("a", &[])];
        assert!(matches!(
            probe.issue(&producers),
            Err(SameTickOrderError::DuplicateOwner { .. })
        ));
    });
}

/// A target an event transaction owns commits before the issued order runs,
/// so it is current at tick entry. An always-active discrete definition
/// that aliases it still refreshes before a clocked consumer; otherwise
/// the consumer would read the alias's previous-event storage.
#[test]
fn a_transaction_owned_read_is_current_at_tick_entry() {
    probe(Wiring::Aliases, |probe| {
        let alias_read = probe.read_of("nAlias");
        let producers = [probe.producer("b", &[alias_read])];
        let excluded = BTreeSet::from([probe.index("n")]);
        let steps = issue_same_tick_schedule(
            probe.view,
            &probe.definitions,
            &producers,
            &excluded,
            &ClockCoincidence::never(),
        )
        .expect("a transaction-owned read is schedulable")
        .steps;
        assert!(matches!(
            steps.as_slice(),
            [
                SameTickStep::IntermediateDefinition { variable, .. },
                SameTickStep::Producer(0)
            ] if variable.index() == probe.index("nAlias")
        ));
    });
}

#[test]
fn an_unclocked_discrete_definition_refreshes_before_its_clocked_reader() {
    probe(Wiring::Aliases, |probe| {
        let alias_read = probe.read_of("nAlias");
        let producers = [probe.producer("b", &[alias_read])];
        assert_eq!(probe.issue_names(&producers), ["<n>", "<nAlias>", "b"]);
    });
}

/// Failing closed: a coordinate this module cannot refresh, whose value
/// depends on a producer of the partition, is a construction rejection
/// rather than a silent tick-entry read.
#[test]
fn a_producer_reachable_read_with_no_exact_definition_fails_construction() {
    probe(Wiring::AliasesAndAmbiguousWriter, |probe| {
        assert!(
            probe
                .definitions
                .definition(probe.index("ambiguous"))
                .is_none(),
            "two writers leave no exact definition"
        );
        let ambiguous_read = probe.read_of("ambiguous");
        let producers = [
            probe.producer("b", &[ambiguous_read]),
            probe.producer("a", &[]),
        ];
        let error = probe
            .issue(&producers)
            .expect_err("an unrefreshable producer-reachable read must fail");
        assert!(
            matches!(
                &error,
                SameTickOrderError::UnrefreshableRead { name, .. } if name == "ambiguous"
            ),
            "expected an unrefreshable-read rejection naming `ambiguous`, got {error:?}"
        );
    });
}

/// The same unrefreshable coordinate is harmless when nothing it depends on
/// is produced by the partition: its tick-entry value holds for the tick.
#[test]
fn an_unrefreshable_read_that_reaches_no_producer_is_admitted() {
    probe(Wiring::AliasesAndAmbiguousWriter, |probe| {
        let ambiguous_read = probe.read_of("ambiguous");
        let producers = [probe.producer("n", &[ambiguous_read])];
        assert_eq!(probe.issue_names(&producers), ["n"]);
    });
}

/// The fusion oracle: program granularity must see through the same aliases
/// the issued order does, or restoring family fusion would hide a same-tick
/// read behind one fused entry read.
#[test]
fn the_read_closure_follows_aliases_to_their_producers() {
    probe(Wiring::Aliases, |probe| {
        let closure = probe
            .definitions
            .read_closure(probe.view, &[probe.read_of("nAlias")], &[])
            .unwrap();
        assert!(closure.contains(&probe.index("nAlias")));
        assert!(
            closure.contains(&probe.index("n")),
            "the closure of a read of `nAlias` must reach `n`"
        );
        let unrelated = probe
            .definitions
            .read_closure(probe.view, &[probe.read_of("b")], &[])
            .unwrap();
        assert_eq!(unrelated, BTreeSet::from([probe.index("b")]));
    });
}
