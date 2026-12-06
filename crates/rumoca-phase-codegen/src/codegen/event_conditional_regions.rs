//! Template access to the Solve-owned bodies and occurrence identities.

use std::sync::Arc;

use minijinja::Value;
use minijinja::value::{Enumerator, Object, ObjectRepr};
use rumoca_ir_solve as solve;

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

#[derive(Debug)]
struct EventRegions(solve::ConditionalRegionCatalog);

impl Object for EventRegions {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Map
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        if key.as_str() == Some("bodies") {
            let bodies: Vec<_> = self
                .0
                .bodies()
                .iter()
                .map(|program| {
                    Value::from_object(ConditionalBody(solve::LinearOp::FunctionConditional {
                        dst_start: 0,
                        capture_start: 0,
                        program: Arc::clone(program),
                    }))
                })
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
    Value::from_object(EventRegions(solve::ConditionalRegionCatalog::derive(
        discrete,
    )))
}
