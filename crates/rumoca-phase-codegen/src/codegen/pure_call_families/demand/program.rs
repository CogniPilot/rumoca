//! Attach the Solve liveness facts to the C view without changing a typed body.
use super::{CodegenError, Demand, Json, owner_entry_json, route_calls};
use crate::codegen::packed_substitution;
use rumoca_ir_solve::{
    self as solve, SolveLiveness, SolveOperation as Op, SolveOutputDemand as Outputs,
};
use rumoca_phase_solve::deferred_carries::PreparedDeferredCarries;
use rumoca_phase_solve::grouped_prefix::GroupedPrefixCalls;
use rumoca_phase_solve::identity_results::{IdentityResults, PreparedIdentityResults};
use rumoca_phase_solve::literal_call_inputs::LiteralInputRegion as Region;
use rumoca_phase_solve::packed_substitution::{PackedCallContext, PackedCallPaths};
use rumoca_phase_solve::read_only_fills::PreparedReadOnlyFills;
use rumoca_phase_solve::staged_outputs::{PreparedStagedOutputs, PrivateStagedOutputs};
use rumoca_phase_solve::status_call_demands;
use std::collections::BTreeSet;
use std::sync::Arc;

pub(super) struct Linker<'a, 'table> {
    pub(super) table: &'table solve::SolvePureCallTable,
    pub(super) symbols: &'a [u32],
    pub(super) integer_deployment: solve::SolveIntegerDeployment,
    pub(super) deferred: Option<&'a PreparedDeferredCarries<'table>>,
    pub(super) grouped_prefix: Option<&'a GroupedPrefixCalls<'table>>,
    pub(super) identities: Option<PreparedIdentityResults<'table>>,
    pub(super) packed: &'a PackedCallPaths,
    pub(super) staged_outputs: Option<PreparedStagedOutputs<'table>>,
    pub(super) private_outputs: Option<PrivateStagedOutputs<'table>>,
    pub(super) read_only_fills: PreparedReadOnlyFills<'table>,
    /// The work estimate of every outermost fold whose passes may run on
    /// independent workers (`prove_fold_workers`) and whose work pays for a
    /// fork, by enclosing program address and operation index.
    pub(super) parallel_folds: std::collections::BTreeMap<(usize, usize), u64>,
}

impl<'table> Linker<'_, 'table> {
    pub(super) fn family(&self, owner: usize) -> Result<usize, CodegenError> {
        self.symbols
            .get(owner)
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
            prefix_context: None,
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
            entry.body(family, body, &mut view["body"], &Outputs::all())?;
        }
        Ok(())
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
            prefix_context: demand.prefix_context.map(|(context, _)| context),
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
                    super::super::prepare_typed_body(&bound)?;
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
        if let Some((index, _)) = demand.packed_context {
            let context = self
                .packed
                .context(index)
                .ok_or_else(|| CodegenError::template("missing packed arithmetic context"))?;
            view["literal_inputs"] =
                serde_json::to_value(context.literal_inputs().collect::<Vec<_>>())
                    .map_err(|error| CodegenError::template(error.to_string()))?;
            if let Some(plan) = &context.leaf {
                view["packed_leaf"] = packed_substitution::leaf_view(plan)?;
                return Ok((view, specialized_bytes));
            }
            mark_packed_calls(&mut view["body"], context)?;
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
}

struct Entry<'a, 'table> {
    linker: &'a Linker<'a, 'table>,
    directional: bool,
    pending: &'a mut BTreeSet<Demand>,
    deferred: Option<&'a PreparedDeferredCarries<'a>>,
    private_outputs: Option<&'a PrivateStagedOutputs<'a>>,
    read_only_fills: &'a PreparedReadOnlyFills<'a>,
    prefix_context: Option<usize>,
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
            if live.is_dead(index) {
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
            self.call(
                *owner,
                destinations,
                view,
                &live,
                literals,
                CallContexts { prefix, packed },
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
        view["parallel"] = serde_json::json!({ "work": work });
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

    /// The work estimate of fold `index` of `body` when its passes may run on
    /// independent workers and its printed loop keeps nothing between passes:
    /// one binder, no counted limit, no continuation or one that no pass can
    /// change (`invariant_guard`, tested once before the passes), and no
    /// deferred or retained carry. `None` prints the sequential loop.
    fn parallel_fold(&self, body: &solve::TypedProgram, index: usize, op: &Op) -> Option<u64> {
        let Op::Fold {
            domain,
            continuation,
            ..
        } = op
        else {
            return None;
        };
        if self.directional {
            return None;
        }
        let work = *self
            .linker
            .parallel_folds
            .get(&(std::ptr::from_ref(body).addr(), index))?;
        let carries = self
            .deferred
            .and_then(|plan| plan.private_staged_host(body));
        (domain.binders.len() == 1
            && !body.print_plan().has_fold_limit(index)
            && (continuation.is_none() || solve::invariant_guard(op).is_some())
            && carries.is_none_or(|plan| {
                !plan.folds().contains_key(&index) && !plan.retained().contains_key(&index)
            }))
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
                self.entered_body(
                    transition.body(),
                    &mut view["transition"]["body"],
                    &all,
                    false,
                    entered(0)?,
                )?;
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
        )
    }

    fn call(
        &mut self,
        owner: solve::SolvePureCallOwnerId,
        destinations: &[solve::SolveRegisterId],
        view: &mut Json,
        live: &SolveLiveness,
        mut constant_booleans: Vec<solve::SolveBooleanInput>,
        CallContexts { prefix, packed }: CallContexts,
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

fn array(view: &mut Json) -> Result<&mut Vec<Json>, CodegenError> {
    view.as_array_mut()
        .ok_or_else(|| CodegenError::template("missing typed program array"))
}

fn mask(values: impl IntoIterator<Item = bool>) -> Json {
    Json::Array(values.into_iter().map(Json::Bool).collect())
}
