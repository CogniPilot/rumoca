//! Template access to the Solve-owned bodies and occurrence identities.

use std::sync::Arc;

use minijinja::Value;
use minijinja::value::{Enumerator, Object, ObjectRepr};
use rumoca_ir_solve as solve;

use crate::errors::CodegenError;

#[derive(Debug)]
pub(super) struct ConditionalOccurrence(pub Arc<solve::FunctionConditionalProgram>);

impl Object for ConditionalOccurrence {}

#[derive(Debug)]
struct ConditionalBody(solve::LinearOp);

impl Object for ConditionalBody {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Map
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        super::scalar_program_plan::op_field(&self.0, None, key.as_str()?)
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Str(super::scalar_program_plan::op_keys(&self.0))
    }
}

fn conditional_op(program: &Arc<solve::FunctionConditionalProgram>) -> solve::LinearOp {
    solve::LinearOp::FunctionConditional {
        dst_start: 0,
        capture_start: 0,
        program: Arc::clone(program),
    }
}

#[derive(Debug)]
struct PlacedConditionalBody(solve::LinearOp, solve::ConditionalWorkspace);

impl Object for PlacedConditionalBody {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Map
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        let field = key.as_str()?;
        if field == "workspace" {
            return Some(Value::from_serialize(self.1));
        }
        super::scalar_program_plan::op_field(&self.0, None, field)
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Str(super::scalar_program_plan::op_keys(&self.0))
    }
}

#[derive(Debug)]
struct EventRegions {
    catalog: solve::ConditionalRegionCatalog,
    workspaces: Vec<solve::ConditionalWorkspace>,
}

impl EventRegions {
    fn new(discrete: &solve::DiscreteSolveSystem) -> Option<Self> {
        let catalog = solve::ConditionalRegionCatalog::derive(discrete);
        let workspaces = rumoca_pass_workspace::conditional_workspaces(&catalog)?;
        debug_assert_eq!(catalog.bodies().len(), workspaces.len());
        Some(Self {
            catalog,
            workspaces,
        })
    }

    fn extent(&self) -> usize {
        self.workspaces
            .iter()
            .map(solve::ConditionalWorkspace::extent)
            .max()
            .unwrap_or(0)
    }
}

pub(super) fn fmi_workspace(
    component: &solve::fmi::FmiCCodegenView,
) -> Result<(Value, Option<solve::fmi::EventWorkspace>), CodegenError> {
    if !component.uses_scalar_events() {
        return Ok((Value::default(), None));
    }
    let regions = EventRegions::new(&component.problem().discrete)
        .ok_or(CodegenError::UnboundedFmiWorkspace { span: None })?;
    let workspace = component
        .event_workspace_request(regions.extent())
        .and_then(|request| rumoca_pass_workspace::event_workspace(&request))
        .ok_or(CodegenError::UnboundedFmiWorkspace { span: None })?;
    Ok((Value::from_object(regions), Some(workspace)))
}

impl Object for EventRegions {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Map
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        if key.as_str() == Some("bodies") {
            let bodies: Vec<_> = self
                .catalog
                .bodies()
                .iter()
                .zip(self.workspaces.iter().copied())
                .map(|(program, workspace)| {
                    Value::from_object(PlacedConditionalBody(conditional_op(program), workspace))
                })
                .collect();
            return Some(Value::from(bodies));
        }
        let key = key.downcast_object_ref::<ConditionalOccurrence>()?;
        self.catalog.region_id(&key.0).map(Value::from)
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Str(&["bodies"])
    }
}

#[derive(Debug)]
struct EventCatalog(solve::ConditionalRegionCatalog);

impl Object for EventCatalog {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Map
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        if key.as_str() == Some("bodies") {
            let bodies: Vec<_> = self
                .0
                .bodies()
                .iter()
                .map(|program| Value::from_object(ConditionalBody(conditional_op(program))))
                .collect();
            return Some(Value::from(bodies));
        }
        let key = key.downcast_object_ref::<ConditionalOccurrence>()?;
        self.0.region_id(&key.0).map(Value::from)
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Str(&["bodies"])
    }
}

pub(super) fn catalog_value(discrete: &solve::DiscreteSolveSystem) -> Value {
    Value::from_object(EventCatalog(solve::ConditionalRegionCatalog::derive(
        discrete,
    )))
}

#[cfg(test)]
mod tests {
    use minijinja::Value;
    use minijinja::value::ValueKind;
    use rumoca_ir_solve as solve;

    use super::ConditionalBody;

    #[test]
    fn a_conditional_body_is_a_map_of_its_op_fields() {
        let body = Value::from_object(ConditionalBody(solve::LinearOp::LoadTime { dst: 3 }));
        assert_eq!(body.kind(), ValueKind::Map);
        let keys: Vec<String> = body
            .try_iter()
            .expect("a map iterates its keys")
            .map(|key| key.to_string())
            .collect();
        assert_eq!(keys, ["kind", "dst"]);
        assert!(
            !body
                .get_attr("kind")
                .expect("kind is a field")
                .is_undefined()
        );
    }
}

pub(super) fn inline_conditional_layout() -> Value {
    minijinja::context! { result => (), registers => (), child => () }
}
