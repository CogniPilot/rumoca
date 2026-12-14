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

pub(super) fn inline_conditional_layout() -> Value {
    minijinja::context! { result => (), registers => (), child => () }
}

#[cfg(test)]
mod tests {
    use minijinja::Value;
    use minijinja::value::ValueKind;
    use rumoca_ir_solve as solve;

    use super::{ConditionalBody, EventRegions, catalog_value, conditional_op};
    use rumoca_core::{SourceId, Span};

    fn map_keys(value: &Value) -> Vec<String> {
        assert_eq!(value.kind(), ValueKind::Map);
        value
            .try_iter()
            .expect("a map iterates its keys")
            .map(|key| key.to_string())
            .collect()
    }

    fn conditional_system() -> solve::DiscreteSolveSystem {
        let literal = |value| {
            vec![
                solve::LinearOp::Const { dst: 0, value },
                solve::LinearOp::StoreOutput { src: 0 },
            ]
        };
        let program = solve::FunctionConditionalProgram::checked(
            0,
            vec![1],
            [(literal(1.0), literal(3.0))],
            literal(2.0),
        )
        .expect("checked scalar conditional");
        let row = vec![
            conditional_op(&program.into()),
            solve::LinearOp::StoreOutput { src: 0 },
        ];
        let source = SourceId::from_source_name("conditional.mo");
        solve::DiscreteSolveSystem {
            rhs: solve::ScalarProgramBlock::with_program_spans(
                vec![row],
                vec![Span::from_offsets(source, 0, 1)],
            )
            .expect("checked discrete row"),
            ..Default::default()
        }
    }

    #[test]
    fn placed_event_bodies_preserve_the_catalog_fields_and_expose_their_workspace() {
        let discrete = conditional_system();
        let regions = Value::from_object(EventRegions::new(&discrete).expect("bounded workspace"));
        assert_eq!(map_keys(&regions), ["bodies"]);
        let first_body = |catalog: &Value| {
            let bodies = catalog.get_attr("bodies").expect("body list");
            assert_eq!(bodies.len(), Some(1));
            bodies.get_item_by_index(0).expect("first body")
        };
        let placed = first_body(&regions);
        let original = first_body(&catalog_value(&discrete));
        assert_eq!(map_keys(&placed), map_keys(&original));
        let occurrence = placed.get_attr("conditional_region").expect("occurrence");
        assert_eq!(regions.get_item(&occurrence).unwrap(), Value::from(0));
        let workspace = placed.get_attr("workspace").expect("placement");
        assert_eq!(workspace.get_attr("extent").unwrap(), Value::from(2));
    }

    #[test]
    fn a_conditional_body_is_a_map_of_its_op_fields() {
        let body = Value::from_object(ConditionalBody(solve::LinearOp::LoadTime { dst: 3 }));
        assert_eq!(map_keys(&body), ["kind", "dst"]);
        assert!(
            !body
                .get_attr("kind")
                .expect("kind is a field")
                .is_undefined()
        );
    }
}
