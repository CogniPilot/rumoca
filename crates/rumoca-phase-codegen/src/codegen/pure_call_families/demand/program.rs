//! Attach the Solve liveness facts to the C view without changing a typed body.
use super::{CodegenError, Demand, Json, owner_entry_json, route_calls};
use crate::codegen::packed_substitution;
use rumoca_ir_solve::{
    self as solve, SolveLiveness, SolveOperation as Op, SolveOutputDemand as Outputs,
};
use rumoca_phase_solve::covered_fills::PreparedCoveredFills;
use rumoca_phase_solve::deferred_carries::PreparedDeferredCarries;
use rumoca_phase_solve::grouped_prefix::GroupedPrefixCalls;
use rumoca_phase_solve::identity_results::{IdentityResults, PreparedIdentityResults};
use rumoca_phase_solve::literal_call_inputs::LiteralInputRegion as Region;
use rumoca_phase_solve::packed_substitution::{PackedCallContext, PackedCallPaths};
use rumoca_phase_solve::read_only_fills::PreparedReadOnlyFills;
use rumoca_phase_solve::staged_outputs::{PreparedStagedOutputs, PrivateStagedOutputs};
use rumoca_phase_solve::status_call_demands;
use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;

pub(super) struct Linker<'a, 'table> {
    pub(super) table: &'table solve::SolvePureCallTable,
    pub(super) symbols: &'a [u32],
    pub(super) integer_deployment: solve::SolveIntegerDeployment,
    pub(super) deferred: Option<&'a PreparedDeferredCarries<'table>>,
    pub(super) grouped_prefix: Option<&'a GroupedPrefixCalls<'table>>,
    pub(super) identities: Option<PreparedIdentityResults<'table>>,
    pub(super) packed: &'a PackedCallPaths,
    pub(super) packed_expansion: usize,
    /// The target's local array budget (SOLVE-C152).
    pub(super) local_budget: u64,
    pub(super) staged_outputs: Option<PreparedStagedOutputs<'table>>,
    pub(super) private_outputs: Option<PrivateStagedOutputs<'table>>,
    pub(super) read_only_fills: PreparedReadOnlyFills<'table>,
    /// Fills no read can observe (`covered_fills`).
    pub(super) covered_fills: PreparedCoveredFills<'table>,
    /// The work estimate of every outermost fold whose passes may run on
    /// independent workers (`prove_fold_workers`) and whose work pays for a
    /// fork, by enclosing program address and operation index.
    pub(super) parallel_folds: std::collections::BTreeMap<(usize, usize), u64>,
    /// Per owner: where it is called and what its body holds
    /// (`SolvePureCallTable::loop_callees`).
    pub(super) loop_callees: Vec<solve::SolveLoopCallee>,
}

impl<'table> Linker<'_, 'table> {
    /// Whether the entry printed for `family` is placed at its call sites:
    /// one of its owners is called inside a loop, and the entry is short:
    /// either the body itself or a unilateral prefix's dispatch to its
    /// issued kernel and its separately printed fallback. The owners of one
    /// family share one body, so they differ only in where they are called.
    fn family_placed_at_calls(&self, family: usize) -> bool {
        let dispatch = self.packed.unilateral_prefix(family).is_some();
        self.symbols
            .iter()
            .zip(&self.loop_callees)
            .any(|(&id, callee)| {
                id as usize == family && callee.called_in_loop && (callee.short_body || dispatch)
            })
    }

    /// Whether a specialized entry of `source_owner` is placed at its call
    /// sites. It prints that owner's body with fewer outputs or bound
    /// inputs, so it is no longer than the body the fact measured: it is
    /// placed when that owner is. A packed entry is printed without a body,
    /// and a specialized entry has no unilateral dispatch.
    fn specialized_placed_at_calls(&self, source_owner: usize) -> bool {
        self.loop_callees
            .get(source_owner)
            .is_some_and(|callee| callee.placed_at_calls())
    }

    pub(super) fn family(&self, owner: usize) -> Result<usize, CodegenError> {
        self.symbols
            .get(owner)
            .filter(|&&id| id != u32::MAX)
            .map(|&id| id as usize)
            .ok_or_else(|| CodegenError::template("typed call has no family"))
    }

    pub(super) fn admits_bound_inputs(&self, demand: &Demand) -> bool {
        let owner = &self.table.owners()[demand.source_owner()];
        let body = if demand.directional {
            let Some(owner) = owner.directional() else {
                return false;
            };
            owner.body()
        } else {
            owner.body()
        };
        demand
            .constant_booleans
            .iter()
            .all(|binding| body.boolean_input_slot(binding.input).is_some())
    }

    pub(super) fn link_complete(
        &self,
        views: &mut [Json],
        directional: bool,
        pending: &mut BTreeSet<Demand>,
    ) -> Result<(), CodegenError> {
        let mut entry = Entry {
            linker: self,
            directional,
            pending,
            deferred: self.deferred,
            private_outputs: self.private_outputs.as_ref().filter(|_| !directional),
            read_only_fills: &self.read_only_fills,
            covered_fills: &self.covered_fills,
            prefix_context: None,
            depth: 0,
            transitions: 0,
            forwarded_call: None,
        };
        for view in views {
            let family = view["id"]
                .as_u64()
                .ok_or_else(|| CodegenError::template("missing typed family id"))?
                as usize;
            if !directional && let Some(plan) = self.packed.owner_leaf(family) {
                view["packed_leaf"] = packed_substitution::leaf_view(plan)?;
                continue;
            }
            let (body, _) = entry.interface(family)?;
            if !directional {
                self.attach_owner_identities(family, &mut view["body"])?;
                self.attach_staged_output(family, body, view)?;
            }
            if !directional && let Some(plan) = self.packed.unilateral_prefix(family) {
                view["unilateral_prefix"] = serde_json::to_value(plan)
                    .map_err(|error| CodegenError::template(error.to_string()))?;
            }
            if !directional && self.family_placed_at_calls(family) {
                view["placed_at_calls"] = Json::Bool(true);
            }
            entry.forwarded_call = forwarded_call(view);
            entry.body(family, body, &mut view["body"], &Outputs::all())?;
        }
        Ok(())
    }

    /// Return true when a packed implementation supplies the complete body.
    fn attach_packed_context(&self, index: usize, view: &mut Json) -> Result<bool, CodegenError> {
        let context = self
            .packed
            .context(index)
            .ok_or_else(|| CodegenError::template("missing packed arithmetic context"))?;
        view["literal_inputs"] = serde_json::to_value(context.literal_inputs().collect::<Vec<_>>())
            .map_err(|error| CodegenError::template(error.to_string()))?;
        if let Some(plan) = &context.leaf {
            view["packed_leaf"] = packed_substitution::leaf_view(plan)?;
            if let Some(factor) = context.cooperative_factor() {
                view["cooperative_factor"] = serde_json::to_value(factor)
                    .map_err(|error| CodegenError::template(error.to_string()))?;
            }
            return Ok(true);
        }
        if let Some(plan) = context.device_gather() {
            view["device_gather"] =
                packed_substitution::device_gather_view(plan, self.packed_expansion)?;
            return Ok(true);
        }
        mark_packed_calls(&mut view["body"], context)?;
        Ok(false)
    }

    pub(super) fn specialized(
        &self,
        demand: &Demand,
        scalar_entry: bool,
        observation: bool,
        pending: &mut BTreeSet<Demand>,
    ) -> Result<(Json, u64), CodegenError> {
        let source_owner = demand.source_owner();
        let owner = &self.table.owners()[source_owner];
        let bound;
        let bound_deferred;
        let bound_outputs;
        let bound_fills;
        let bound_covered;
        let mut entry = Entry {
            linker: self,
            directional: demand.directional,
            pending,
            deferred: self.deferred,
            private_outputs: self
                .private_outputs
                .as_ref()
                .filter(|_| !demand.directional),
            read_only_fills: &self.read_only_fills,
            covered_fills: &self.covered_fills,
            prefix_context: demand.prefix_context.map(|(context, _)| context),
            depth: 0,
            transitions: 0,
            forwarded_call: None,
        };
        let (body, outputs) = entry.interface(source_owner)?;
        if demand.reads.len() != outputs.len() {
            return Err(CodegenError::template(
                "typed output demand has the wrong arity",
            ));
        }
        let reads = demand.reads.clone();
        let (body, specialized_bytes, identities) = if demand.constant_booleans.is_empty() {
            let identities = self
                .primal_identities(demand)
                .map(|plans| plans.for_owner(source_owner));
            (body, 0, identities)
        } else {
            let identities;
            (bound, identities) = self
                .bind_inputs(demand, body)
                .ok_or_else(|| CodegenError::template("invalid typed Boolean call bindings"))?;
            let bytes = match bound.host_workspace_bytes() {
                Some(bytes) => bytes,
                None => {
                    super::super::prepare_typed_body(&bound, self.local_budget)?;
                    bound
                        .host_workspace_bytes()
                        .ok_or(CodegenError::UnboundedFmiWorkspace {
                            span: Some(owner.provenance()),
                        })?
                }
            };
            if self.deferred.is_some() {
                bound_deferred = rumoca_phase_solve::deferred_carries::prepare_deferred_body(
                    &bound,
                    (!demand.directional).then_some(self.packed),
                );
                entry.deferred = Some(&bound_deferred);
            }
            if entry.private_outputs.is_some() {
                bound_outputs = PrivateStagedOutputs::for_body(&bound);
                entry.private_outputs = Some(&bound_outputs);
            }
            bound_fills = PreparedReadOnlyFills::for_body(&bound);
            entry.read_only_fills = &bound_fills;
            bound_covered = self.covered_fills.for_body(&bound, demand.directional);
            entry.covered_fills = &bound_covered;
            (bound.as_ref(), bytes, identities)
        };
        let view = owner_entry_json(owner, demand.directional, body)?;
        let mut view = route_calls(view, self.symbols)?;
        attach_entry_demand(&mut view, demand, scalar_entry, observation)?;
        if !demand.directional
            && let Some(plan) = self.packed.owner_leaf(source_owner)
        {
            view["packed_leaf"] = packed_substitution::leaf_view(plan)?;
            return Ok((view, specialized_bytes));
        }
        if let Some((index, _)) = demand.packed_context
            && self.attach_packed_context(index, &mut view)?
        {
            return Ok((view, specialized_bytes));
        }
        if !demand.directional && self.specialized_placed_at_calls(source_owner) {
            view["placed_at_calls"] = Json::Bool(true);
        }
        if let Some(count) = status_call_demands::supplied_value_pointers(outputs, &reads) {
            view["scalar_output_pointer_count"] = Json::from(count);
        }
        if let Some(identities) = identities {
            attach_identity_results(&mut view["body"], &identities)?;
        }
        if !demand.directional && reads.first().copied() == Some(true) {
            self.attach_staged_output(source_owner, body, &mut view)?;
        }
        entry.forwarded_call = forwarded_call(&view);
        entry.body(source_owner, body, &mut view["body"], &Outputs::of(reads))?;
        Ok((view, specialized_bytes))
    }

    fn attach_owner_identities(&self, owner: usize, body: &mut Json) -> Result<(), CodegenError> {
        if let Some(identities) = &self.identities {
            attach_identity_results(body, &identities.for_owner(owner))?;
        }
        Ok(())
    }

    fn primal_identities(&self, demand: &Demand) -> Option<&PreparedIdentityResults<'table>> {
        self.identities.as_ref().filter(|_| !demand.directional)
    }

    fn bind_inputs(
        &self,
        demand: &Demand,
        body: &solve::TypedProgram,
    ) -> Option<(Arc<solve::TypedProgram>, Option<Arc<IdentityResults>>)> {
        let inputs = &demand.constant_booleans;
        if let Some(plans) = self.primal_identities(demand) {
            let (bound, plan) = plans.bind_owner(demand.source_owner(), inputs)?;
            Some((bound, Some(plan)))
        } else {
            Some((Arc::new(body.bind_boolean_inputs(inputs)?), None))
        }
    }

    fn attach_staged_output(
        &self,
        owner: usize,
        body: &solve::TypedProgram,
        view: &mut Json,
    ) -> Result<(), CodegenError> {
        if view["body"]["identity_aliases"].is_object() {
            return Ok(());
        }
        if let Some(plan) = self
            .staged_outputs
            .as_ref()
            .and_then(|plans| plans.get(owner, body))
        {
            view["staged_call_output"] = serde_json::to_value(plan)
                .map_err(|error| CodegenError::template(error.to_string()))?;
        }
        Ok(())
    }
}

fn attach_entry_demand(
    view: &mut Json,
    demand: &Demand,
    scalar_entry: bool,
    observation: bool,
) -> Result<(), CodegenError> {
    view["symbol"] = Json::String(demand.symbol());
    view["typed_only"] = Json::Bool(!scalar_entry);
    if observation {
        view["observation_entry"] = Json::Bool(true);
    }
    for (output, &read) in array(&mut view["outputs"])?.iter_mut().zip(&demand.reads) {
        if !read {
            output["omitted"] = Json::Bool(true);
        }
    }
    Ok(())
}

struct CallContexts {
    prefix: Option<(usize, u32)>,
    packed: Option<(usize, u32)>,
    /// The call site passes every result fresh private cells.
    private: bool,
}

struct Entry<'a, 'table> {
    linker: &'a Linker<'a, 'table>,
    directional: bool,
    pending: &'a mut BTreeSet<Demand>,
    deferred: Option<&'a PreparedDeferredCarries<'a>>,
    private_outputs: Option<&'a PrivateStagedOutputs<'a>>,
    read_only_fills: &'a PreparedReadOnlyFills<'a>,
    covered_fills: &'a PreparedCoveredFills<'a>,
    prefix_context: Option<usize>,
    /// Body nesting: 1 while linking the entry body itself.
    depth: usize,
    /// Enclosing fold transition bodies of the body being linked.
    transitions: usize,
    /// The entry body's call whose result the template forwards into the
    /// caller's output (`staged_call_output`).
    forwarded_call: Option<usize>,
}

impl<'table> Entry<'_, 'table> {
    fn interface(
        &self,
        family: usize,
    ) -> Result<
        (
            &'table solve::TypedProgram,
            &'table [solve::SolvePureCallOutput],
        ),
        CodegenError,
    > {
        let owner = &self.linker.table.owners()[family];
        if self.directional {
            let direction = owner.directional().ok_or_else(|| {
                CodegenError::template("directional typed call has no directional body")
            })?;
            Ok((direction.body(), direction.outputs()))
        } else {
            Ok((owner.body(), owner.outputs()))
        }
    }

    fn body(
        &mut self,
        family: usize,
        body: &solve::TypedProgram,
        view: &mut Json,
        demand: &Outputs,
    ) -> Result<(), CodegenError> {
        if self.directional {
            return self.entered_body(body, view, demand, true, body.integer_intervals());
        }
        // Binding Boolean loads preserves operation and register ordinals
        // and can only restrict the original owner's possible executions.
        let table = self.linker.table;
        table
            .with_primal_intervals(table.owners()[family].id(), |facts| {
                self.entered_body(body, view, demand, true, facts)
            })
            .ok_or_else(|| CodegenError::template("missing typed owner intervals"))?
    }

    fn entered_body(
        &mut self,
        body: &solve::TypedProgram,
        view: &mut Json,
        demand: &Outputs,
        prune_regions: bool,
        intervals: solve::SolveIntegerIntervals<'_>,
    ) -> Result<(), CodegenError> {
        self.depth += 1;
        let linked = self.entered_operations(body, view, demand, prune_regions, intervals);
        self.depth -= 1;
        linked
    }

    fn entered_operations(
        &mut self,
        body: &solve::TypedProgram,
        view: &mut Json,
        demand: &Outputs,
        prune_regions: bool,
        intervals: solve::SolveIntegerIntervals<'_>,
    ) -> Result<(), CodegenError> {
        let (live, selections) =
            rumoca_phase_solve::shared_selections::SharedScalarSelections::prepare(body, demand);
        if !selections.is_empty() {
            view["shared_selections"] = serde_json::to_value(selections)
                .map_err(|error| CodegenError::template(error.to_string()))?;
        }
        if prune_regions
            && !demand.is_all()
            && self.private_outputs.is_some()
            && let Some(fills) = rumoca_phase_solve::fill_widening::demanded_fills(body, &live)
        {
            view["print"]["converted_fills"] = Json::from(fills);
        }
        if let Some(carries) = self
            .deferred
            .and_then(|plan| plan.private_staged_host(body))
        {
            view["fold_carry_abis"] = serde_json::json!({ "private_staged_host": carries });
        }
        self.attach_bound_updates(body, view)?;
        self.attach_direct_fold_edits(body, view)?;
        self.attach_read_only_fills(body, view)?;
        let deployment = self.linker.integer_deployment;
        let frame = intervals.integer_frame(deployment);
        view["integer_frame"] = serde_json::to_value(frame)
            .map_err(|error| CodegenError::template(error.to_string()))?;
        for (index, slot) in array(&mut view["slots"])?.iter_mut().enumerate() {
            if live.drops(index) {
                slot["omitted"] = Json::Bool(true);
            }
            if body.slots()[index].storage() == solve::SolveStorageClass::Input
                && !live.loads(index)
            {
                slot["unused_input"] = Json::Bool(true);
            }
        }
        let mut constant_booleans = body.literal_boolean_call_inputs();
        for (index, (issued, operation)) in array(&mut view["operations"])?
            .iter_mut()
            .zip(body.operations())
            .enumerate()
        {
            if live.is_dead(index) || self.covered_fills.covers(body, index) {
                issued["omitted"] = Json::Bool(true);
                continue;
            }
            let op = operation.operation();
            let view = &mut issued["operation"];
            if let Some(width) = intervals.integer_binary_width(index, deployment) {
                view["integer_width"] = serde_json::to_value(width)
                    .map_err(|error| CodegenError::template(error.to_string()))?;
            }
            let axes = intervals.proven_subscript_axes(index);
            if !axes.is_empty() {
                view["proven_subscript_axes"] = Json::from(axes);
            }
            if view.get("packed_accumulation").is_some() {
                continue;
            }
            self.attach_fold_output(body, index, view)?;
            let Op::Call {
                owner,
                destinations,
                ..
            } = op
            else {
                self.operation(
                    op,
                    view,
                    &live,
                    live.unused_captures(index),
                    prune_regions,
                    (intervals, index),
                )?;
                continue;
            };
            let literals = constant_booleans
                .remove(&index)
                .ok_or_else(|| CodegenError::template("missing typed Boolean call facts"))?;
            let packed = self.packed_call(body, index, view, *owner)?;
            if packed.is_none() && self.attach_grouped_prefix(intervals.program(), index, view) {
                continue;
            }
            let prefix = self.entered_prefix_context(intervals.program(), index);
            let private = self.private_destinations(body, index, view);
            self.call(
                *owner,
                destinations,
                view,
                &live,
                literals,
                CallContexts {
                    prefix,
                    packed,
                    private,
                },
            )?;
        }
        Ok(())
    }

    fn attach_bound_updates(
        &self,
        body: &solve::TypedProgram,
        view: &mut Json,
    ) -> Result<(), CodegenError> {
        if let Some(plan) = self
            .private_outputs
            .and_then(|plans| plans.bound_updates(body))
        {
            view["bound_updates"] = serde_json::to_value(plan)
                .map_err(|error| CodegenError::template(error.to_string()))?;
        }
        Ok(())
    }

    fn attach_direct_fold_edits(
        &self,
        body: &solve::TypedProgram,
        view: &mut Json,
    ) -> Result<(), CodegenError> {
        if let Some(plans) = self
            .private_outputs
            .and_then(|plans| plans.direct_fold_edits(body))
        {
            for (operation, edits) in plans {
                view["print"]["fold_edits"][operation.to_string()] = serde_json::to_value(edits)
                    .map_err(|error| CodegenError::template(error.to_string()))?;
            }
        }
        Ok(())
    }

    fn attach_read_only_fills(
        &self,
        body: &solve::TypedProgram,
        view: &mut Json,
    ) -> Result<(), CodegenError> {
        if let Some(fills) = self.read_only_fills.get(body) {
            view["read_only_fills"] = serde_json::to_value(fills)
                .map_err(|error| CodegenError::template(error.to_string()))?;
        }
        Ok(())
    }

    fn attach_fold_output(
        &self,
        parent: &solve::TypedProgram,
        index: usize,
        view: &mut Json,
    ) -> Result<(), CodegenError> {
        let Some(plans) = self.private_outputs else {
            return Ok(());
        };
        if let Some(plan) = plans.early_outputs(parent, index) {
            let retained = self
                .deferred
                .and_then(|plans| plans.private_staged_host(parent))
                .and_then(|plan| plan.retained().get(&index))
                .map_or(&[][..], |plan| plan.carries());
            if let Some(publication) = plan.publishing(retained) {
                view["transition"]["body"]["early_fold_outputs"] =
                    serde_json::to_value(publication)
                        .map_err(|error| CodegenError::template(error.to_string()))?;
            }
        }
        if let Some(plan) = plans.fold_output(parent, index) {
            let transition = &mut view["transition"]["body"];
            transition["private_staged_call_output"] = serde_json::to_value(plan)
                .map_err(|error| CodegenError::template(error.to_string()))?;
            if let Some(carry) = plans.in_place_carry(parent, index) {
                transition["private_in_place_carry"] = serde_json::to_value(carry)
                    .map_err(|error| CodegenError::template(error.to_string()))?;
            }
        }
        Ok(())
    }

    fn packed_call(
        &self,
        body: &solve::TypedProgram,
        operation: usize,
        view: &mut Json,
        owner: solve::SolvePureCallOwnerId,
    ) -> Result<Option<(usize, u32)>, CodegenError> {
        let context = if let Some(index) = view["packed_context"].as_u64() {
            let index = index as usize;
            let context = self
                .linker
                .packed
                .context(index)
                .ok_or_else(|| CodegenError::template("missing packed callee context"))?;
            if context.owner != owner.index() {
                return Err(CodegenError::template(
                    "packed call owner does not match its proof",
                ));
            }
            Some((index, context))
        } else {
            None
        };
        let leaf = self
            .linker
            .packed
            .owner_leaf(owner.index() as usize)
            .or_else(|| context.and_then(|(_, context)| context.leaf.as_ref()));
        if leaf.is_some_and(|plan| plan.accepts_private_result())
            && let Some(plan) = self
                .private_outputs
                .and_then(|plans| plans.local_call_result(body, operation))
        {
            view["private_packed_result"] = serde_json::to_value(plan)
                .map_err(|error| CodegenError::template(error.to_string()))?;
        }
        Ok(context.map(|(index, context)| (index, context.owner)))
    }

    /// Whether this call passes fresh private cells for every result. Bodies
    /// inside a fold transition are excluded: fold edits, direct and in-place
    /// carries, retained branches and carry publications may print their
    /// registers into the fold's carry or the caller's output. So are the
    /// entry call whose result the template forwards to the caller's output,
    /// calls with a borrowed identity result, and packed calls with their own
    /// result ABI. Other region bodies are functions of their own whose
    /// `Own` registers stay in their frames.
    fn private_destinations(&self, body: &solve::TypedProgram, index: usize, view: &Json) -> bool {
        !self.directional
            && self.transitions == 0
            && !(self.depth == 1 && self.forwarded_call == Some(index))
            && view.get("private_packed_result").is_none()
            && view
                .get("identity_outputs")
                .and_then(Json::as_array)
                .is_none_or(Vec::is_empty)
            && self
                .private_outputs
                .is_some_and(|plans| plans.private_call_destinations(body, index))
    }

    fn attach_grouped_prefix(
        &self,
        body: &solve::TypedProgram,
        index: usize,
        view: &mut Json,
    ) -> bool {
        if self.directional {
            return false;
        }
        let Some(plan) = self.linker.grouped_prefix else {
            return false;
        };
        let call = plan
            .get(body, index)
            .or_else(|| plan.in_context(self.prefix_context?, body, index));
        let Some(call) = call else { return false };
        view["grouped_prefix"] = serde_json::json!({
            "arguments": call.arguments(),
            "destinations": call.destinations(),
            "lanes": call.lanes(),
        });
        true
    }

    /// Issue fold `index` of `body` as a parallel loop when it admits one. Its
    /// guard, if any, is invariant (`invariant_guard`), so it is tested once.
    fn attach_parallel_fold(
        &self,
        body: &solve::TypedProgram,
        index: usize,
        op: &Op,
        view: &mut Json,
    ) {
        let Some(work) = self.parallel_fold(body, index, op) else {
            return;
        };
        // Where the passes leave their carries, for a target whose registers
        // are values; a target that forks through frames reads only `work`.
        view["parallel"] = match body.fork_carries(index) {
            Ok(carries) => serde_json::json!({ "work": work, "carries": carries }),
            Err(serial) => serde_json::json!({ "work": work, "serial": serial.to_string() }),
        };
        if matches!(
            op,
            Op::Fold {
                continuation: Some(_),
                ..
            }
        ) {
            view["invariant_continuation"] = Json::Bool(true);
        }
    }

    /// The work estimate of fold `index` of `body` when Solve forks it for this
    /// target (`host_forks`) and this unit prints it with nothing kept between
    /// passes: a primal form, and no deferred or retained carry. `None` prints
    /// the sequential loop.
    fn parallel_fold(&self, body: &solve::TypedProgram, index: usize, op: &Op) -> Option<u64> {
        if !matches!(op, Op::Fold { .. }) || self.directional {
            return None;
        }
        let work = *self
            .linker
            .parallel_folds
            .get(&(std::ptr::from_ref(body).addr(), index))?;
        let carries = self
            .deferred
            .and_then(|plan| plan.private_staged_host(body));
        carries
            .is_none_or(|plan| {
                !plan.folds().contains_key(&index) && !plan.retained().contains_key(&index)
            })
            .then_some(work)
    }

    fn entered_prefix_context(
        &self,
        body: &solve::TypedProgram,
        index: usize,
    ) -> Option<(usize, u32)> {
        if self.directional {
            return None;
        }
        self.linker.grouped_prefix?.entered_context(body, index)
    }

    fn operation(
        &mut self,
        op: &Op,
        view: &mut Json,
        live: &SolveLiveness,
        unused_captures: &[bool],
        prune_regions: bool,
        (intervals, index): (solve::SolveIntegerIntervals<'_>, usize),
    ) -> Result<(), CodegenError> {
        let all = Outputs::all();
        let entered = |region| {
            intervals
                .region(index, region)
                .ok_or_else(|| CodegenError::template("missing typed region interval facts"))
        };
        match op {
            Op::Conditional {
                destinations,
                if_true,
                else_ifs,
                otherwise,
                ..
            } => {
                let demand = if prune_regions {
                    conditional_demand(destinations, live, view)
                } else {
                    all
                };
                if !demand.is_all() {
                    let unread = (0..destinations.len()).map(|i| !demand.wants(i));
                    view["unread_outputs"] = mask(unread);
                    view["unused_captures"] = mask(unused_captures.iter().copied());
                }
                self.link_conditional(
                    (if_true, else_ifs, otherwise),
                    view,
                    &demand,
                    prune_regions,
                    entered,
                )
            }
            Op::AssignedConditional { program } => {
                self.entered_body(
                    program.if_true().body(),
                    &mut view["program"]["if_true"]["body"],
                    &all,
                    prune_regions,
                    entered(0)?,
                )?;
                self.entered_body(
                    program.if_false().body(),
                    &mut view["program"]["if_false"]["body"],
                    &all,
                    prune_regions,
                    entered(1)?,
                )
            }
            Op::Map { body, .. } => self.entered_body(
                body.body(),
                &mut view["body"]["body"],
                &all,
                prune_regions,
                entered(0)?,
            ),
            Op::Fold {
                transition,
                continuation,
                ..
            } => {
                // Fold edits may publish a conditional directly into the carry's buffer.
                // Its region ABI stays intact.
                self.transitions += 1;
                let linked = self.entered_body(
                    transition.body(),
                    &mut view["transition"]["body"],
                    &all,
                    false,
                    entered(0)?,
                );
                self.transitions -= 1;
                linked?;
                // A checked unroll count for a tested fold proves its continuation invariant.
                if continuation.is_some()
                    && intervals.program().unrolled_passes(index, false).is_some()
                {
                    view["invariant_continuation"] = Json::Bool(true);
                }
                self.attach_parallel_fold(intervals.program(), index, op, view);
                if let Some(predicate) = continuation {
                    self.entered_body(
                        predicate.body(),
                        &mut view["continuation"]["body"],
                        &all,
                        prune_regions,
                        entered(1)?,
                    )?;
                }
                Ok(())
            }
            Op::CheckAssertion {
                message: solve::SolveAssertionMessage::Captures { program },
                ..
            } => self.entered_body(
                program.body(),
                &mut view["message"]["program"]["body"],
                &all,
                prune_regions,
                entered(0)?,
            ),
            _ => Ok(()),
        }
    }

    fn link_conditional<'body>(
        &mut self,
        (if_true, else_ifs, otherwise): (
            &solve::SolveProgramRegion,
            &[solve::SolveConditionalArm],
            &solve::SolveProgramRegion,
        ),
        view: &mut Json,
        demand: &Outputs,
        prune_regions: bool,
        entered: impl Fn(usize) -> Result<solve::SolveIntegerIntervals<'body>, CodegenError>,
    ) -> Result<(), CodegenError> {
        self.entered_body(
            if_true.body(),
            &mut view["if_true"]["body"],
            demand,
            prune_regions,
            entered(0)?,
        )?;
        // A guard's Boolean and the values it rebinds are read by the
        // regions after it, whatever the conditional's own demand.
        for (arm, branch) in else_ifs.iter().enumerate() {
            self.entered_body(
                branch.guard().body(),
                &mut view["else_ifs"][arm]["guard"]["body"],
                &Outputs::all(),
                prune_regions,
                entered(1 + 2 * arm)?,
            )?;
            self.entered_body(
                branch.body().body(),
                &mut view["else_ifs"][arm]["body"]["body"],
                demand,
                prune_regions,
                entered(2 + 2 * arm)?,
            )?;
        }
        self.entered_body(
            otherwise.body(),
            &mut view["otherwise"]["body"],
            demand,
            prune_regions,
            entered(1 + 2 * else_ifs.len())?,
        )?;
        self.attach_branch_outputs((if_true, else_ifs, otherwise), view, demand)
    }

    /// Let each arm build its forwarded result in the conditional's fresh
    /// destination. Only a destination the demand reads is a cell the caller
    /// passes; an identity result's destination is an input's cells instead.
    fn attach_branch_outputs(
        &self,
        (if_true, else_ifs, otherwise): (
            &solve::SolveProgramRegion,
            &[solve::SolveConditionalArm],
            &solve::SolveProgramRegion,
        ),
        view: &mut Json,
        demand: &Outputs,
    ) -> Result<(), CodegenError> {
        let Some(plans) = self.private_outputs else {
            return Ok(());
        };
        if self.directional
            || self.transitions != 0
            || view
                .get("identity_outputs")
                .and_then(Json::as_array)
                .is_some_and(|outputs| !outputs.is_empty())
        {
            return Ok(());
        }
        let forward = |arm: &solve::TypedProgram, body: &mut Json| {
            let Some(plan) = plans.branch_output(arm) else {
                return Ok(());
            };
            if !demand.wants(plan.caller_output()) || body["identity_aliases"].is_object() {
                return Ok(());
            }
            body["private_staged_call_output"] = serde_json::to_value(plan)
                .map_err(|error| CodegenError::template(error.to_string()))?;
            Ok::<_, CodegenError>(())
        };
        forward(if_true.body(), &mut view["if_true"]["body"])?;
        for (index, arm) in else_ifs.iter().enumerate() {
            forward(
                arm.body().body(),
                &mut view["else_ifs"][index]["body"]["body"],
            )?;
        }
        forward(otherwise.body(), &mut view["otherwise"]["body"])
    }

    fn call(
        &mut self,
        owner: solve::SolvePureCallOwnerId,
        destinations: &[solve::SolveRegisterId],
        view: &mut Json,
        live: &SolveLiveness,
        mut constant_booleans: Vec<solve::SolveBooleanInput>,
        CallContexts {
            prefix,
            packed,
            private,
        }: CallContexts,
    ) -> Result<(), CodegenError> {
        let family = self.linker.family(owner.index() as usize)?;
        let source_owner = packed
            .or(prefix)
            .map_or(family, |(_, owner)| owner as usize);
        let (body, outputs) = self.interface(source_owner)?;
        if destinations.len() != outputs.len() {
            return Err(CodegenError::template(
                "typed call has the wrong result arity",
            ));
        }
        let reads_value =
            |index: usize| live.needs(destinations[index]) && !borrowed_output(view, index);
        let status_owner =
            (!self.directional).then(|| &self.linker.table.owners()[owner.index() as usize]);
        let result_demand = status_call_demands::typed_value_demand(
            outputs,
            reads_value,
            status_owner,
            self.linker.packed,
            source_owner,
            packed.map(|(context, _)| context),
        );
        if let Some(count) = result_demand.pointer_count {
            view["call_outputs"] = serde_json::to_value(&destinations[..count])
                .map_err(|error| CodegenError::template(error.to_string()))?;
        }
        constant_booleans.retain(|argument| body.boolean_input_slot(argument.input).is_some());
        // A private interface binds each result its caller reads to that
        // destination. An unread output, a result included, routes the call to
        // a definition specialized for this demand (`callee_symbol` below),
        // where the output's slot is dropped and its store is dead, so the
        // interface binds no address to it and the caller may pass none. The
        // slot is always dropped: the table refuses a call body that loads one
        // of its own outputs, the only thing that would keep its store.
        if private {
            view["private_call"] = Json::Bool(true);
        }
        let demand = Demand {
            family,
            directional: self.directional,
            reads: result_demand.reads,
            constant_booleans,
            prefix_context: prefix,
            packed_context: packed,
        };
        if demand.reads.contains(&false)
            || !demand.constant_booleans.is_empty()
            || demand.prefix_context.is_some()
            || demand.packed_context.is_some()
        {
            view["callee_symbol"] = Json::String(demand.symbol());
            view["unread_outputs"] = mask(demand.reads.iter().map(|read| !read));
            self.pending.insert(demand);
        }
        Ok(())
    }
}

/// SOLVE-C145: mark each typed-only definition whose every call site passes private
/// destinations (`private_call`). Host code reaches typed definitions only
/// through scalar entries, which are never typed-only, so these call sites
/// are all of the definition's callers.
pub(super) fn mark_private_definitions(views: &mut [Json], directional: &[Json]) {
    let mut callers = BTreeMap::<String, bool>::new();
    for view in views.iter().chain(directional) {
        collect_private_calls(view, &mut callers);
    }
    for view in views {
        let symbol = definition_symbol(view);
        if view["typed_only"].as_bool() == Some(true)
            && symbol.is_some_and(|symbol| callers.get(&symbol) == Some(&true))
        {
            view["private_destinations"] = Json::Bool(true);
        }
    }
}

fn definition_symbol(view: &Json) -> Option<String> {
    match (&view["symbol"], &view["id"]) {
        (Json::String(symbol), _) => Some(symbol.clone()),
        (_, Json::Number(id)) => Some(id.to_string()),
        _ => None,
    }
}

fn collect_private_calls(view: &Json, callers: &mut BTreeMap<String, bool>) {
    match view {
        Json::Object(fields) => {
            if fields.get("operation").and_then(Json::as_str) == Some("call") {
                let callee = match (fields.get("callee_symbol"), fields.get("owner")) {
                    (Some(Json::String(symbol)), _) => Some(symbol.clone()),
                    (_, Some(Json::Number(owner))) => Some(owner.to_string()),
                    _ => None,
                };
                if let Some(callee) = callee {
                    let private = fields.get("private_call").and_then(Json::as_bool) == Some(true);
                    *callers.entry(callee).or_insert(true) &= private;
                }
            }
            fields
                .values()
                .for_each(|field| collect_private_calls(field, callers));
        }
        Json::Array(items) => items
            .iter()
            .for_each(|item| collect_private_calls(item, callers)),
        _ => {}
    }
}

/// The operation whose result the entry's template forwards to its output.
fn forwarded_call(view: &Json) -> Option<usize> {
    view["staged_call_output"]["operation"]
        .as_u64()
        .and_then(|operation| usize::try_from(operation).ok())
}

fn conditional_demand(
    destinations: &[solve::SolveRegisterId],
    live: &SolveLiveness,
    view: &Json,
) -> Outputs {
    Outputs::of(
        destinations
            .iter()
            .enumerate()
            .map(|(index, &register)| live.needs(register) && !borrowed_output(view, index)),
    )
}

fn borrowed_output(view: &Json, index: usize) -> bool {
    view["identity_outputs"].as_array().is_some_and(|outputs| {
        outputs
            .iter()
            .any(|output| output.as_u64() == Some(index as u64))
    })
}

fn attach_identity_results(view: &mut Json, plan: &IdentityResults) -> Result<(), CodegenError> {
    let mut aliases = std::collections::BTreeMap::new();
    for (&operation, results) in plan.borrows() {
        let target = &mut view["operations"][operation]["operation"];
        target["identity_outputs"] = Json::from(
            results
                .iter()
                .map(|result| result.output)
                .collect::<Vec<_>>(),
        );
        aliases.extend(
            results
                .iter()
                .map(|result| (result.destination, result.source)),
        );
    }
    if !aliases.is_empty() {
        view["identity_aliases"] = serde_json::to_value(aliases)
            .map_err(|error| CodegenError::template(error.to_string()))?;
    }
    for (&operation, arms) in plan.branches() {
        let target = &mut view["operations"][operation]["operation"];
        for (branch, arm) in ["if_true", "otherwise"].into_iter().zip(arms) {
            if let Some(arm) = arm {
                attach_identity_results(&mut target[branch]["body"], arm)?;
            }
        }
    }
    Ok(())
}

fn mark_packed_calls(view: &mut Json, context: &PackedCallContext) -> Result<(), CodegenError> {
    for (&ordinal, schedule) in &context.pass_schedules {
        if let Some(plan) = lane_fold(view, ordinal, schedule) {
            view["operations"][ordinal]["operation"]["lane_fold"] = plan;
        }
    }
    for (&ordinal, plan) in &context.accumulations {
        let operation = &mut view["operations"][ordinal]["operation"];
        if operation["operation"] != "fold" {
            return Err(CodegenError::template(
                "packed accumulation does not match the typed fold",
            ));
        }
        operation["packed_accumulation"] = serde_json::to_value(plan)
            .map_err(|error| CodegenError::template(error.to_string()))?;
    }
    for edge in &context.edges {
        let mut body = &mut *view;
        for &(ordinal, region) in &edge.regions {
            let operation = &mut body["operations"][ordinal]["operation"];
            let assigned = operation["operation"] == "assigned_conditional";
            let child = match region {
                Region::Map => &mut operation["body"],
                Region::FoldTransition => &mut operation["transition"],
                Region::FoldContinuation => &mut operation["continuation"],
                Region::IfTrue if assigned => &mut operation["program"]["if_true"],
                Region::Otherwise if assigned => &mut operation["program"]["if_false"],
                Region::IfTrue => &mut operation["if_true"],
                Region::Otherwise => &mut operation["otherwise"],
                Region::ElseIf(arm) => &mut operation["else_ifs"][arm]["body"],
            };
            body = &mut child["body"];
        }
        let operation = &mut body["operations"][edge.operation]["operation"];
        if operation["operation"] != "call" {
            return Err(CodegenError::template(
                "packed call path does not match the typed view",
            ));
        }
        operation["packed_context"] = Json::from(edge.callee);
    }
    Ok(())
}

/// The rendered form of a pass-scheduled fold (SPEC_0040 SOLVE-C140) for a
/// target that runs a level's passes on separate lanes: each pass returns
/// sparse edits or edits its carry in place, so a lane writes exactly the
/// elements the schedule's write sets name. A fold whose carry is written
/// whole, deferred, retained or count-limited keeps its serial loop. Lanes
/// run without the observer, so a failure in an `observed` fold reruns the
/// serial loop, which reports it.
fn lane_fold(
    view: &Json,
    ordinal: usize,
    schedule: &rumoca_phase_solve::packed_substitution::PassSchedule,
) -> Option<Json> {
    let operation = &view["operations"][ordinal]["operation"];
    let key = ordinal.to_string();
    let destinations = operation["destinations"].as_array()?.len();
    let edits = view["print"]["fold_edits"][&key].as_array()?;
    let covered: BTreeSet<u64> = edits
        .iter()
        .filter_map(|edit| edit["output"].as_u64())
        .collect();
    let complete = covered.len() == destinations
        && (0..destinations as u64).all(|output| covered.contains(&output));
    let held = view["fold_carry_abis"].as_object().is_some_and(|abis| {
        abis.values()
            .any(|plan| !plan["folds"][&key].is_null() || !plan["retained"][&key].is_null())
    });
    if operation["operation"] != "fold"
        || !complete
        || held
        || !view["print"]["fold_limits"][&key].is_null()
        || !operation["continuation"].is_null()
        || operation["domain"]["binders"].as_array()?.len() != 1
        || !operation["state_captures"]
            .as_array()
            .is_none_or(Vec::is_empty)
    {
        return None;
    }
    let mut passes = Vec::with_capacity(schedule.passes());
    let mut ranks = Vec::with_capacity(schedule.passes());
    let mut ends = Vec::with_capacity(schedule.levels.len());
    for level in &schedule.levels {
        for &rank in level {
            passes.push(*schedule.binders.get(rank)?);
            ranks.push(rank);
        }
        ends.push(passes.len());
    }
    Some(serde_json::json!({
        "passes": passes,
        "ranks": ranks,
        "ends": ends,
        "count": schedule.passes(),
        "items": destinations + operation["captures"].as_array()?.len(),
        "observed": schedule.observed,
    }))
}

fn array(view: &mut Json) -> Result<&mut Vec<Json>, CodegenError> {
    view.as_array_mut()
        .ok_or_else(|| CodegenError::template("missing typed program array"))
}

fn mask(values: impl IntoIterator<Item = bool>) -> Json {
    Json::Array(values.into_iter().map(Json::Bool).collect())
}
