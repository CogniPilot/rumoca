use super::{CodegenError, Json, PureCallFamilies, prepare_typed_body, route_calls};
use minijinja::Value;
use rumoca_ir_solve as solve;
use rumoca_phase_solve::map_workers::{
    SolveMapCompletion, SolveOrderedLaneStage, prove_ordered_lane_stages,
};

#[derive(serde::Serialize)]
struct StageView {
    owner: solve::SolvePureCallOwnerId,
    operation: usize,
    worker: Json,
    captures: usize,
    lanes: usize,
    lower: i64,
    step: i64,
    offsets: [u32; 5],
    columns: u32,
    ordered_faults: bool,
}

impl PureCallFamilies {
    pub(in crate::codegen) fn ordered_lane_stages_value(
        &self,
        table: &solve::SolvePureCallTable,
        arithmetic: solve::SolveDeviceArithmetic,
    ) -> Result<Value, CodegenError> {
        let stages = prove_ordered_lane_stages(table, arithmetic)
            .into_iter()
            .filter(|stage| {
                let id = stage.site().0.index();
                self.symbols[id as usize] == id
            })
            .map(|stage| self.ordered_lane_stage(stage))
            .collect::<Result<Vec<_>, _>>()?;
        Ok(Value::from_serialize(stages))
    }

    fn ordered_lane_stage(
        &self,
        stage: SolveOrderedLaneStage<'_>,
    ) -> Result<StageView, CodegenError> {
        let (owner, operation) = stage.site();
        let body = stage.worker();
        prepare_typed_body(body, self.local_budget)?;
        let worker = serde_json::to_value(body)
            .map_err(|error| CodegenError::template(error.to_string()))?;
        let domain = stage.map().domain();
        let binder = &domain.binders[0];
        let lanes = domain
            .scalar_count()
            .map_err(|error| CodegenError::template(error.to_string()))?;
        Ok(StageView {
            owner,
            operation,
            worker: route_calls(worker, &self.symbols)?,
            captures: stage.captures().len(),
            lanes,
            lower: binder.lower,
            step: binder.step,
            offsets: *stage.reduction().offsets(),
            columns: stage.reduction().columns(),
            ordered_faults: stage.map().completion() == SolveMapCompletion::OrderedFault,
        })
    }
}
