//! Content-addressed families of the issued pure-call owners a C component
//! emits.
//!
//! One Modelica function called with the same argument types from many
//! components issues one owner per call site, and those owners carry the same
//! typed body. Two owners belong to one family exactly when their primal and
//! directional interfaces and bodies serialize identically once source
//! provenance is dropped and every nested call names its callee's family
//! instead of its owner id. Equal serializations render equal C, so each
//! family is emitted once, under the lowest owner id of its members, and every
//! call site (nested calls and scalar-program calls alike) is routed to that
//! symbol.

use std::collections::BTreeMap;
use std::sync::{Arc, OnceLock};

use minijinja::Value;
use rayon::prelude::*;
use rumoca_ir_solve as solve;
use rumoca_phase_solve::call_reachability::ReachableCallOwners;
use rumoca_phase_solve::packed_substitution::PackedCallPaths;
use serde_json::Value as Json;

use super::solve_lazy::lazy_map;
use crate::errors::CodegenError;

mod canonical;
mod cuda_maps;
mod demand;
mod device;
mod json_view;
mod reverse;
mod routed;
pub(super) use demand::{demand_suffix, scalar_boolean_call_value, scalar_packed_call_value};
pub(super) use routed::primal_closure;

/// Project the issued register aliases into the numeric names printed by C.
fn register_alias_roots(homes: &[Json]) -> Json {
    Json::Array(
        homes
            .iter()
            .enumerate()
            .map(|(id, home)| {
                if home["home"].as_str() == Some("register")
                    && let Some(root) = home["register"]
                        .as_u64()
                        .and_then(|root| usize::try_from(root).ok())
                    && homes
                        .get(root)
                        .is_some_and(|home| home["home"].as_str() == Some("own"))
                {
                    return Json::from(root);
                }
                Json::from(id)
            })
            .collect(),
    )
}

fn project_register_roots(storage: &mut Json) {
    let Some(storage) = storage.as_object_mut() else {
        return;
    };
    if !storage.contains_key("register_roots")
        && let Some(homes) = storage
            .get("aliases")
            .and_then(|aliases| aliases["homes"].as_array())
    {
        storage.insert("register_roots".into(), register_alias_roots(homes));
    }
}

/// Target-neutral view of a checked typed function owner (primal or
/// directional), exactly the fields the typed-function templates read.
#[derive(serde::Serialize)]
struct OwnerView<'a, Body> {
    id: solve::SolvePureCallOwnerId,
    inputs: &'a [solve::SolveValueType],
    outputs: &'a [solve::SolvePureCallOutput],
    body: Body,
    source_predicate_outputs: BTreeMap<usize, usize>,
}

enum PreparedOwner {
    Unreachable,
    Shared(solve::SolvePureCallOwnerId),
    Body(u32, Json, Option<Json>),
}

fn publish_prepared_owner(
    view: PreparedOwner,
    families: &mut BTreeMap<String, u32>,
    symbols: &mut Vec<u32>,
    owners: &mut Vec<Json>,
    directional: &mut Vec<Json>,
) -> Result<(), CodegenError> {
    let (id, mut primal, mut direction) = match view {
        PreparedOwner::Unreachable => {
            symbols.push(u32::MAX);
            return Ok(());
        }
        PreparedOwner::Shared(source) => {
            symbols.push(symbols[source.index() as usize]);
            return Ok(());
        }
        PreparedOwner::Body(id, primal, direction) => (id, primal, direction),
    };
    route_family(&mut primal, id, symbols)?;
    if let Some(direction) = &mut direction {
        route_family(direction, id, symbols)?;
    }
    let key = canonical::key(&primal, direction.as_ref())
        .map_err(|error| CodegenError::template(error.to_string()))?;
    let representative = *families.entry(key).or_insert(id);
    symbols.push(representative);
    if representative == id {
        owners.push(primal);
        directional.extend(direction);
    }
    Ok(())
}

/// The owners one C component emits and the symbol every call site uses.
#[derive(Debug)]
pub(super) struct PureCallFamilies {
    /// Per owner id, the owner id of its family representative.
    symbols: Vec<u32>,
    variants: std::collections::BTreeSet<String>,
    /// Relative scalar ranges published by a demand-specialized value entry.
    value_entry_ranges: BTreeMap<String, Vec<[usize; 2]>>,
    integer_deployment: solve::SolveIntegerDeployment,
    packed: Arc<PackedCallPaths>,
    /// Representative primal owners, in owner order.
    owners: Arc<Vec<Json>>,
    /// Representative directional owners, in owner order.
    directional: Arc<Vec<Json>>,
    emit_directional: bool,
    /// Whether any emitted body hands a callee's assertions to its own
    /// observer, the only user of `rmc_forward_assertion`.
    forwards_assertions: bool,
    /// Whether any emitted body checks an assertion, the only caller of
    /// `rmc_observe_assertion`.
    observes_assertions: bool,
    /// Owners a scalar call passes Binary32 literal images
    /// (`typed_literal_calls`).
    typed_literal_owners: std::collections::BTreeSet<usize>,
    lane_integer_literals: Arc<super::typed_literal_calls::LaneIntegerLiterals>,
    /// The target's local array budget every typed frame is placed under
    /// (SOLVE-C152), 0 without a target profile.
    local_budget: u64,
    cuda_maps: Vec<Json>,
    cuda_inline_copy_bytes: u32,
    cuda_copy_unroll: u32,
    cuda_scalarize_extent: u32,
    cuda_pair: crate::CudaPairLaunch,
    cuda_pullback: crate::CudaPullback,
    cuda_map_compositions: Vec<cuda_maps::MapComposition>,
    cuda_map_bodies: BTreeMap<String, Json>,
}

impl PureCallFamilies {
    #[cfg(test)]
    pub(super) fn new(table: &solve::SolvePureCallTable) -> Result<Self, CodegenError> {
        Self::new_for_forms(table, true, 0, None)
    }

    fn new_for_forms(
        table: &solve::SolvePureCallTable,
        emit_directional: bool,
        local_budget: u64,
        reachable: Option<&ReachableCallOwners>,
    ) -> Result<Self, CodegenError> {
        let mut families = BTreeMap::new();
        let mut symbols = Vec::with_capacity(table.owners().len());
        let mut owners = Vec::new();
        let mut directional = Vec::new();
        let batch_size = rayon::current_num_threads().saturating_mul(2);
        for batch in table.owners().chunks(batch_size) {
            // The views are independent. Commit each one in issue order so
            // every routed call already has its canonical callee.
            let views = batch
                .par_iter()
                .map(|owner| {
                    prepare_owner_views(
                        owner,
                        emit_directional,
                        local_budget,
                        table.shared_body_source(owner.id()),
                        reachable.is_none_or(|selection| selection.contains(owner.id())),
                    )
                })
                .collect::<Vec<_>>();
            for view in views {
                publish_prepared_owner(
                    view?,
                    &mut families,
                    &mut symbols,
                    &mut owners,
                    &mut directional,
                )?;
            }
        }
        let forwards_assertions = owners.iter().chain(&directional).any(forwards_assertion);
        let observes_assertions = owners.iter().chain(&directional).any(observes_assertion);
        Ok(Self {
            symbols,
            variants: Default::default(),
            value_entry_ranges: BTreeMap::new(),
            integer_deployment: Default::default(),
            packed: Default::default(),
            forwards_assertions,
            observes_assertions,
            typed_literal_owners: std::collections::BTreeSet::new(),
            lane_integer_literals: Arc::default(),
            owners: owners.into(),
            directional: directional.into(),
            emit_directional,
            local_budget,
            cuda_maps: Vec::new(),
            cuda_inline_copy_bytes: 0,
            cuda_copy_unroll: 1,
            cuda_scalarize_extent: 0,
            cuda_pair: crate::CudaPairLaunch::default(),
            cuda_pullback: crate::CudaPullback::default(),
            cuda_map_compositions: Vec::new(),
            cuda_map_bodies: BTreeMap::new(),
        })
    }

    /// `{ owners: [...] }`, the table shape `functions(table, ...)` reads.
    pub(super) fn owners_value(&self) -> Value {
        minijinja::context! {
            owners => json_view::array_value(Arc::clone(&self.owners)),
            forwards_assertions => self.forwards_assertions,
            observes_assertions => self.observes_assertions,
            cuda_maps => Value::from_serialize(&self.cuda_maps),
            cuda_inline_copy_bytes => self.cuda_inline_copy_bytes,
            cuda_copy_unroll => self.cuda_copy_unroll,
            cuda_scalarize_extent => self.cuda_scalarize_extent,
            cuda_pair => Value::from_serialize(self.cuda_pair),
            cuda_pullback => Value::from_serialize(&self.cuda_pullback),
            cuda_map_compositions => Value::from_serialize(&self.cuda_map_compositions),
            cuda_map_bodies => Value::from_serialize(&self.cuda_map_bodies),
            cooperative_scratch_cells => self.owners.iter()
                .filter_map(|owner| owner["cooperative_factor"]["scratch_cells"].as_u64())
                .max().unwrap_or(0),
            cooperative_map_cells => self.owners.iter()
                .filter_map(|owner| owner["warp_map_cells"].as_u64())
                .max().unwrap_or(0),
        }
    }

    /// Forward-mode owners of the emitted families that have one, in owner
    /// order. Directional scalar programs (`PureCallDirectional`) evaluate
    /// these bodies with adjacent primal and tangent operands, exactly as the
    /// typed evaluator's directional mode does; nested calls inside them
    /// dispatch to directional owners as well.
    pub(super) fn directional_value(&self) -> Value {
        json_view::array_value(Arc::clone(&self.directional))
    }

    /// Owner id -> emitted symbol id, indexed by `op.owner`.
    #[cfg(test)]
    pub(super) fn symbols(&self) -> &[u32] {
        &self.symbols
    }

    pub(super) fn typed_literal_owners_value(&self) -> Value {
        Value::from_serialize(&self.typed_literal_owners)
    }

    pub(super) fn lane_integer_tables(&self) -> Value {
        self.lane_integer_literals.table_view()
    }

    /// Issue the typed literal entries of the families scalar calls pass
    /// Binary32 literal images.
    pub(super) fn mark_typed_literal_entries(
        &mut self,
        problem: &solve::SolveProblem,
        artifacts: &solve::SolveArtifacts,
    ) {
        self.typed_literal_owners =
            super::typed_literal_calls::typed_literal_owners(problem, artifacts);
        super::typed_literal_calls::mark_typed_entries(
            Arc::make_mut(&mut self.owners).as_mut_slice(),
            &self.typed_literal_owners,
            &self.symbols,
        );
    }

    pub(super) fn symbols_value(&self) -> Value {
        Value::from_serialize(&self.symbols)
    }

    pub(super) fn variants_value(&self) -> Value {
        Value::from_serialize(
            self.variants
                .iter()
                .map(|v| (v, true))
                .collect::<BTreeMap<_, _>>(),
        )
    }

    #[cfg(test)]
    pub(super) fn owners(&self) -> &[Json] {
        &self.owners
    }
}

/// Whether any object field inside `json` satisfies `field`, searched
/// depth-first through every nested object and array.
fn any_field(json: &Json, field: &impl Fn(&str, &Json) -> bool) -> bool {
    match json {
        Json::Object(fields) => fields
            .iter()
            .any(|(key, value)| field(key, value) || any_field(value, field)),
        Json::Array(items) => items.iter().any(|item| any_field(item, field)),
        _ => false,
    }
}

/// Whether any call operation inside `json` forwards child assertions.
fn forwards_assertion(json: &Json) -> bool {
    any_field(json, &|key, value| {
        key == "assertion_forwarding"
            && value
                .as_array()
                .is_some_and(|bindings| !bindings.is_empty())
    })
}

/// Whether any body inside `json` checks an assertion, the only caller of
/// `rmc_observe_assertion`.
fn observes_assertion(json: &Json) -> bool {
    any_field(json, &|key, value| {
        key == "operation" && value.as_str() == Some("check_assertion")
    })
}

/// Derived directional bodies stay in the retained model, outside canonical wire JSON.
pub(super) fn directional_owners_value(
    table: &solve::SolvePureCallTable,
) -> Result<Value, CodegenError> {
    let mut entries = Vec::new();
    for owner in table.owners() {
        let Some(direction) = owner.directional() else {
            continue;
        };
        // Validate the link to each primal assertion even if a template
        // never asks for the directional program. The checked body and
        // interfaces are shared with the table until a field is requested.
        let predicates = source_predicate_outputs(owner, direction.outputs(), true)?;
        let id = owner.id();
        let direction = direction.clone();
        let body = OnceLock::new();
        entries.push(lazy_map(
            &[
                "id",
                "inputs",
                "outputs",
                "body",
                "source_predicate_outputs",
            ],
            move |key| match key {
                "id" => Some(Value::from_serialize(id)),
                "inputs" => Some(Value::from_serialize(direction.inputs())),
                "outputs" => Some(Value::from_serialize(direction.outputs())),
                "body" => Some(
                    body.get_or_init(|| Value::from_serialize(direction.body()))
                        .clone(),
                ),
                "source_predicate_outputs" => Some(Value::from_serialize(&predicates)),
                _ => None,
            },
        ));
    }
    Ok(Value::from_iter(entries))
}

/// A straight-line scalar body needs neither aggregate storage nor a nested
/// callee. Keep other owners absent: their ordinary inline projection may
/// still be valid, but no typed call may dispatch to one of them here.
pub(super) fn fixed_scalar_owner(
    owner: &solve::SolvePureCallOwner,
) -> Result<Option<Json>, CodegenError> {
    use solve::SolveOperation as Op;
    let body = owner.body();
    if owner
        .outputs()
        .iter()
        .any(|o| o.kind() != solve::SolvePureCallOutputKind::Result)
        || body
            .slots()
            .iter()
            .any(|s| !s.value_type().dimensions().is_empty())
        || body
            .register_types()
            .iter()
            .any(|ty| !ty.dimensions().is_empty())
        || body.operations().iter().any(|entry| {
            !matches!(
                entry.operation(),
                Op::Constant { .. }
                    | Op::Load { .. }
                    | Op::Store { .. }
                    | Op::Unary { .. }
                    | Op::Binary { .. }
                    | Op::Compare { .. }
                    | Op::Convert { .. }
                    | Op::Select { .. }
            )
        })
    {
        return no_fixed_scalar_owner();
    }
    prepare_typed_body(body, 0)?;
    owner_entry_json(owner, false, body).map(Some)
}

/// The owner has no fixed scalar view. The caller may still inline its
/// checked program, but cannot issue a typed call to this owner.
fn no_fixed_scalar_owner() -> Result<Option<Json>, CodegenError> {
    Ok(Option::None)
}

fn owner_entry_json(
    owner: &solve::SolvePureCallOwner,
    directional: bool,
    body: &solve::TypedProgram,
) -> Result<Json, CodegenError> {
    let (inputs, outputs) = if directional {
        let direction = owner
            .directional()
            .ok_or_else(|| CodegenError::template("missing directional C view"))?;
        (direction.inputs(), direction.outputs())
    } else {
        (owner.inputs(), owner.outputs())
    };
    let view = OwnerView {
        id: owner.id(),
        inputs,
        outputs,
        body: body.host_print_view(),
        source_predicate_outputs: source_predicate_outputs(owner, outputs, directional)?,
    };
    serde_json::to_value(view).map_err(|error| CodegenError::template(error.to_string()))
}

fn prepare_owner_views(
    owner: &solve::SolvePureCallOwner,
    emit_directional: bool,
    local_budget: u64,
    shared: Option<solve::SolvePureCallOwnerId>,
    reachable: bool,
) -> Result<PreparedOwner, CodegenError> {
    if let Some(source) = shared {
        return Ok(if reachable {
            PreparedOwner::Shared(source)
        } else {
            PreparedOwner::Unreachable
        });
    }
    // FMI bounds the whole table. Even a body with no surviving call site
    // needs a checked frame, though it needs no serialized view.
    prepare_typed_body(owner.body(), local_budget)?;
    let direction = owner.directional();
    if emit_directional && let Some(direction) = direction {
        prepare_typed_body(direction.body(), local_budget)?;
    }
    if !reachable {
        return Ok(PreparedOwner::Unreachable);
    }
    let primal = owner_entry_json(owner, false, owner.body())?;
    let directional = emit_directional
        .then_some(direction)
        .flatten()
        .map(|direction| owner_entry_json(owner, true, direction.body()))
        .transpose()?;
    Ok(PreparedOwner::Body(owner.id().index(), primal, directional))
}

fn source_predicate_outputs(
    owner: &solve::SolvePureCallOwner,
    outputs: &[solve::SolvePureCallOutput],
    directional: bool,
) -> Result<BTreeMap<usize, usize>, CodegenError> {
    outputs
        .iter()
        .enumerate()
        .filter(|(_, output)| output.assertion_level().is_some())
        .map(|(output, _)| {
            let source = if directional {
                owner
                    .directional_primal_output_index(output)
                    .ok_or_else(|| {
                        CodegenError::template("directional assertion has no checked source output")
                    })?
            } else {
                output
            };
            Ok((output, source))
        })
        .collect()
}

fn prepare_typed_body(body: &solve::TypedProgram, local_budget: u64) -> Result<(), CodegenError> {
    rumoca_phase_workspace::prepare_host_program(body, local_budget).ok_or_else(|| {
        CodegenError::UnboundedFmiWorkspace {
            span: body.operations().first().map(|issued| issued.provenance()),
        }
    })
}

/// Template scalar literal from the canonical inactive diagnostic-cell owner.
pub(super) fn inactive_assertion_message(scalar: Value) -> Result<Value, minijinja::Error> {
    let invalid = |error| minijinja::Error::new(minijinja::ErrorKind::InvalidOperation, error);
    let scalar = serde_json::to_value(scalar).map_err(|error| invalid(error.to_string()))?;
    let scalar = serde_json::from_value::<solve::SolveScalarType>(scalar)
        .map_err(|error| invalid(error.to_string()))?;
    Ok(Value::from_serialize(
        solve::SolveValue::inactive_assertion_message(scalar),
    ))
}

/// Each callee already has a representative when its caller is issued.
fn route_family(json: &mut Json, id: u32, symbols: &[u32]) -> Result<(), CodegenError> {
    rename_calls(json, &mut |callee| {
        symbols.get(callee).copied().ok_or_else(|| {
            CodegenError::template(format!(
                "pure-call owner {id} calls owner {callee}, which is not issued before it"
            ))
        })
    })
}

fn route_calls(mut json: Json, symbols: &[u32]) -> Result<Json, CodegenError> {
    rename_calls(&mut json, &mut |callee| {
        symbols
            .get(callee)
            .copied()
            .ok_or_else(|| CodegenError::template(format!("unknown pure-call owner {callee}")))
    })?;
    Ok(json)
}

/// Rewrite the callee of every nested `call` operation.
fn rename_calls(
    json: &mut Json,
    rename: &mut impl FnMut(usize) -> Result<u32, CodegenError>,
) -> Result<(), CodegenError> {
    match json {
        Json::Object(fields) => {
            let mut call = false;
            for (key, value) in fields.iter_mut() {
                call |= key == "operation" && value.as_str() == Some("call");
                if value.is_object() || value.is_array() {
                    rename_calls(value, rename)?;
                }
                if key == "storage" {
                    project_register_roots(value);
                }
            }
            if call {
                let owner = fields
                    .get_mut("owner")
                    .ok_or_else(|| CodegenError::template("pure call names no owner"))?;
                let callee = owner
                    .as_u64()
                    .and_then(|owner| usize::try_from(owner).ok())
                    .ok_or_else(|| CodegenError::template("pure call names no owner"))?;
                *owner = Json::from(rename(callee)?);
            }
            Ok(())
        }
        Json::Array(items) => items
            .iter_mut()
            .try_for_each(|value| rename_calls(value, rename)),
        _ => Ok(()),
    }
}

#[cfg(test)]
mod tests;
