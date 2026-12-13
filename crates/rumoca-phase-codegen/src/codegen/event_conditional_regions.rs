//! Template access to the Solve-owned bodies and occurrence identities.

use std::sync::Arc;

use minijinja::Value;
use minijinja::value::{Enumerator, Object, ObjectRepr};
use rumoca_ir_solve as solve;

#[derive(Debug)]
pub(super) struct ConditionalOccurrence(pub Arc<solve::FunctionConditionalProgram>);

impl Object for ConditionalOccurrence {}

#[derive(Debug)]
struct ConditionalBody(solve::LinearOp, Option<solve::ConditionalWorkspace>);

impl Object for ConditionalBody {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Map
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        let field = key.as_str()?;
        if field == "workspace" {
            return self.1.map(Value::from_serialize);
        }
        super::scalar_program_plan::op_field(&self.0, None, field)
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Str(super::scalar_program_plan::op_keys(&self.0))
    }
}

#[derive(Debug)]
pub(super) struct EventRegions {
    catalog: solve::ConditionalRegionCatalog,
    workspaces: Vec<solve::ConditionalWorkspace>,
}

impl EventRegions {
    pub(super) fn new(discrete: &solve::DiscreteSolveSystem) -> Option<Self> {
        let catalog = solve::ConditionalRegionCatalog::derive(discrete);
        let workspaces = rumoca_pass_workspace::conditional_workspaces(&catalog)?;
        Some(Self {
            catalog,
            workspaces,
        })
    }

    pub(super) fn extent(&self) -> usize {
        self.workspaces
            .iter()
            .map(solve::ConditionalWorkspace::extent)
            .max()
            .unwrap_or(0)
    }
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
                .enumerate()
                .map(|(index, program)| {
                    Value::from_object(ConditionalBody(
                        solve::LinearOp::FunctionConditional {
                            dst_start: 0,
                            capture_start: 0,
                            program: Arc::clone(program),
                        },
                        self.workspaces.get(index).copied(),
                    ))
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

pub(super) fn catalog_value(discrete: &solve::DiscreteSolveSystem) -> Value {
    Value::from_object(EventRegions {
        catalog: solve::ConditionalRegionCatalog::derive(discrete),
        workspaces: Vec::new(),
    })
}

#[cfg(test)]
mod tests {
    use minijinja::Value;
    use minijinja::value::ValueKind;
    use rumoca_ir_solve as solve;

    use super::ConditionalBody;

    #[test]
    fn a_conditional_body_is_a_map_of_its_op_fields() {
        let body = Value::from_object(ConditionalBody(solve::LinearOp::LoadTime { dst: 3 }, None));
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
