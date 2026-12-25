use super::*;

pub(super) fn representative_event_partition() -> SolveEventPartition {
    SolveEventPartition {
        root_conditions: ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::LoadTime { dst: 0 },
                LinearOp::LoadP { dst: 1, index: 0 },
                LinearOp::Compare {
                    dst: 2,
                    op: CompareOp::Ge,
                    lhs: 0,
                    rhs: 1,
                },
                LinearOp::StoreOutput { src: 2 },
            ]],
            fixture_provenance(),
        )
        .expect("root scalar fixture is computable"),
        root_relation_memory_targets: vec![Some(scalar_slot_p(2))],
        root_zero_domains: vec![RootZeroDomain::Previous],
        root_relation_refresh_roles: vec![RootRelationRefreshRole::Frozen],
        // `time >= p[0]` reads time and a parameter no event writes.
        pass_fixed_relation_roots: vec![0],
        scheduled_time_events: vec![0.1],
        ..SolveEventPartition::default()
    }
}
