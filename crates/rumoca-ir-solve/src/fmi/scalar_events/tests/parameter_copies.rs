use rumoca_core::{
    IndexBinderProvenance, SourceId, Span, StructuredIndexBinder, StructuredIndexDomain,
};

use super::{Kind, Role, input, problem};
use crate::{
    AffineStencilLoadStride, ComputeNode, DiscreteEventPreMode, DiscreteRowRole,
    IntegratorHistoryEffect, LinearOp, PreParamBinding, PreParamSource, SolveModel,
    StructuredDiscreteTargetMap, StructuredDiscreteUpdate, TensorNodeMetadata, TensorOutputMap,
    scalar_slot_p,
};

fn copy_model(kind: Kind) -> SolveModel {
    let span = Span::from_offsets(SourceId::from_source_name("parameter-copy.mo"), 0, 1);
    let domain = StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".into(),
            lower: 1,
            upper: 2,
            step: 1,
        }],
    };
    let dense = TensorOutputMap::dense_contiguous(0, &domain).unwrap();
    let mut source = input(0, 2, kind);
    source.role = Role::Parameter;
    let mut target = input(2, 2, kind);
    target.role = Role::DiscreteValue;
    let mut problem = problem(7, vec![source, target]);
    problem.solve_layout.compiled_parameter_len = 7;
    problem.solve_layout.pre_param_bindings = (0..2)
        .map(|offset| PreParamBinding {
            dest_p_index: 4 + offset,
            source: PreParamSource::P { index: 2 + offset },
            clock_schedule: None,
        })
        .collect();
    problem.discrete.structured_rhs.nodes = vec![ComputeNode::Map {
        domain,
        output_map: dense.clone(),
        base_ops: vec![
            LinearOp::LoadP { dst: 0, index: 0 },
            LinearOp::StoreOutput { src: 0 },
        ],
        load_strides: vec![AffineStencilLoadStride {
            op_position: 0,
            terms: dense.strides.clone(),
        }],
        const_strides: Vec::new(),
        metadata: TensorNodeMetadata::default(),
        span,
    }];
    problem.discrete.structured_updates = vec![StructuredDiscreteUpdate {
        node_index: 0,
        target: StructuredDiscreteTargetMap {
            base: scalar_slot_p(2),
            map: dense,
        },
        role: DiscreteRowRole::Equation,
        pre_mode: DiscreteEventPreMode::FollowCurrent,
        observation_refresh: false,
        integrator_history_effect: IntegratorHistoryEffect::Preserve,
        clock_owner: None,
    }];
    SolveModel {
        problem,
        ..Default::default()
    }
}

#[test]
fn fmi_parameter_copy_reserves_contiguous_seed_history() {
    for kind in [Kind::Integer, Kind::Boolean] {
        let model = copy_model(kind);
        let profile = super::super::validate(&model).unwrap();
        let view = serde_json::to_value(profile).unwrap();
        assert_eq!(
            view["parameter_copies"]["runs"],
            serde_json::json!([
                {"source": 0, "target": 2, "count": 2, "pre": 4, "history_offset": 0}
            ])
        );
        assert_eq!(view["seed_history_count"], 2);
    }
}

#[test]
fn fmi_parameter_copy_refuses_noncontiguous_seed_history() {
    let mut model = copy_model(Kind::Integer);
    model.problem.solve_layout.pre_param_bindings[1].dest_p_index = 6;
    assert_eq!(
        super::super::validate(&model).unwrap_err(),
        "the C profile requires a contiguous parameter copy for a structured discrete equation",
    );
}
