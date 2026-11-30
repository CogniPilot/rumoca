//! Attach the Solve liveness facts to the C view without changing a typed body.
use super::{CodegenError, ConstantBoolean, Demand, Json, owner_json, route_calls};
use rumoca_ir_solve::{
    self as solve, SolveLiveness, SolveOperation as Op, SolveOutputDemand as Outputs,
};
use std::collections::{BTreeMap, BTreeSet};

pub(super) struct Linker<'a> {
    pub(super) table: &'a solve::SolvePureCallTable,
    pub(super) symbols: &'a [u32],
}

impl Linker<'_> {
    pub(super) fn family(&self, owner: usize) -> Result<usize, CodegenError> {
        self.symbols
            .get(owner)
            .map(|&id| id as usize)
            .ok_or_else(|| CodegenError::template("typed call has no family"))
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
        };
        for view in views {
            let family = view["id"]
                .as_u64()
                .ok_or_else(|| CodegenError::template("missing typed family id"))?
                as usize;
            let (body, _) = entry.interface(family)?;
            entry.body(body, &mut view["body"], &Outputs::all(), true)?;
        }
        Ok(())
    }

    pub(super) fn specialized(
        &self,
        demand: &Demand,
        scalar_entry: bool,
        pending: &mut BTreeSet<Demand>,
    ) -> Result<Json, CodegenError> {
        let owner = &self.table.owners()[demand.family];
        let view = owner_json(demand.family, owner)?;
        let mut entry = Entry {
            linker: self,
            directional: demand.directional,
            pending,
        };
        let (body, outputs) = entry.interface(demand.family)?;
        if demand.reads.len() != outputs.len() {
            return Err(CodegenError::template(
                "typed output demand has the wrong arity",
            ));
        }
        let reads = output_reads(outputs, |index| demand.reads[index]);
        let view = if demand.directional {
            view.directional
                .ok_or_else(|| CodegenError::template("missing directional C view"))?
        } else {
            view.primal
        };
        let mut view = route_calls(view, self.symbols)?;
        view["symbol"] = Json::String(demand.symbol());
        view["typed_only"] = Json::Bool(!scalar_entry);
        if !demand.constant_booleans.is_empty() {
            view["constant_booleans"] = boolean_view(&demand.constant_booleans)?;
        }
        for (output, &read) in array(&mut view["outputs"])?.iter_mut().zip(&reads) {
            if !read {
                output["omitted"] = Json::Bool(true);
            }
        }
        entry.body(body, &mut view["body"], &Outputs::of(reads), true)?;
        Ok(view)
    }
}

struct Entry<'a, 'table> {
    linker: &'a Linker<'table>,
    directional: bool,
    pending: &'a mut BTreeSet<Demand>,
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
        body: &solve::TypedProgram,
        view: &mut Json,
        demand: &Outputs,
        prune_regions: bool,
    ) -> Result<(), CodegenError> {
        let live = SolveLiveness::of(body, demand);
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
        let mut constant_booleans = BTreeMap::new();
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
            if let Op::Constant { destination, value } = op
                && let solve::SolveValueKind::Boolean(value) = value.kind()
            {
                constant_booleans.insert(destination.index(), value);
            }
            let view = &mut issued["operation"];
            if let Op::Call {
                owner,
                arguments,
                destinations,
                ..
            } = op
            {
                let literals = arguments
                    .iter()
                    .enumerate()
                    .filter_map(|(input, register)| {
                        Some(ConstantBoolean {
                            input,
                            value: *constant_booleans.get(&register.index())?,
                        })
                    });
                self.call(*owner, destinations, view, &live, literals.collect())?;
            } else {
                self.operation(op, view, &live, live.unused_captures(index), prune_regions)?;
            }
        }
        Ok(())
    }

    fn operation(
        &mut self,
        op: &Op,
        view: &mut Json,
        live: &SolveLiveness,
        unused_captures: &[bool],
        prune_regions: bool,
    ) -> Result<(), CodegenError> {
        let all = Outputs::all();
        match op {
            Op::Conditional {
                destinations,
                if_true,
                if_false,
                ..
            } => {
                let demand = if prune_regions {
                    Outputs::of_destinations(destinations, live.needed())
                } else {
                    all
                };
                if !demand.is_all() {
                    let unread = (0..destinations.len()).map(|i| !demand.wants(i));
                    view["unread_outputs"] = mask(unread);
                    view["unused_captures"] = mask(unused_captures.iter().copied());
                }
                self.body(
                    if_true.body(),
                    &mut view["if_true"]["body"],
                    &demand,
                    prune_regions,
                )?;
                self.body(
                    if_false.body(),
                    &mut view["if_false"]["body"],
                    &demand,
                    prune_regions,
                )
            }
            Op::AssignedConditional { program } => {
                self.body(
                    program.if_true().body(),
                    &mut view["program"]["if_true"]["body"],
                    &all,
                    prune_regions,
                )?;
                self.body(
                    program.if_false().body(),
                    &mut view["program"]["if_false"]["body"],
                    &all,
                    prune_regions,
                )
            }
            Op::Map { body, .. } => {
                self.body(body.body(), &mut view["body"]["body"], &all, prune_regions)
            }
            Op::Fold {
                transition,
                continuation,
                ..
            } => {
                // Fold edits may publish a conditional directly into the carry's buffer.
                // Its region ABI stays intact.
                self.body(
                    transition.body(),
                    &mut view["transition"]["body"],
                    &all,
                    false,
                )?;
                if let Some(predicate) = continuation {
                    self.body(
                        predicate.body(),
                        &mut view["continuation"]["body"],
                        &all,
                        prune_regions,
                    )?;
                }
                Ok(())
            }
            Op::CheckAssertion {
                message: solve::SolveAssertionMessage::Captures { program },
                ..
            } => self.body(
                program.body(),
                &mut view["message"]["program"]["body"],
                &all,
                prune_regions,
            ),
            _ => Ok(()),
        }
    }

    fn call(
        &mut self,
        owner: solve::SolvePureCallOwnerId,
        destinations: &[solve::SolveRegisterId],
        view: &mut Json,
        live: &SolveLiveness,
        mut constant_booleans: Vec<ConstantBoolean>,
    ) -> Result<(), CodegenError> {
        let family = self.linker.family(owner.index() as usize)?;
        let (body, outputs) = self.interface(family)?;
        if destinations.len() != outputs.len() {
            return Err(CodegenError::template(
                "typed call has the wrong result arity",
            ));
        }
        let reads = output_reads(outputs, |index| live.needs(destinations[index]));
        let mut demand = Demand {
            family,
            directional: self.directional,
            reads,
            constant_booleans: Vec::new(),
        };
        if demand.reads.contains(&false) {
            view["callee_symbol"] = Json::String(demand.symbol());
            view["unread_outputs"] = mask(demand.reads.iter().map(|read| !read));
            self.pending.insert(demand.clone());
        }
        constant_booleans.retain(|argument| readonly_boolean_input(body, argument.input));
        if !constant_booleans.is_empty() {
            view["constant_callee_symbol"] = Json::String(demand.symbol());
            view["constant_booleans"] = boolean_view(&constant_booleans)?;
            demand.constant_booleans = constant_booleans;
            self.pending.insert(demand);
        }
        Ok(())
    }
}

/// The caller's literal can replace a read of this input without hiding any
/// writes to the input slot. Tensor Booleans still use their ordinary ABI.
fn readonly_boolean_input(body: &solve::TypedProgram, input: usize) -> bool {
    body.slots()
        .iter()
        .filter(|slot| slot.storage() == solve::SolveStorageClass::Input)
        .nth(input)
        .is_some_and(|slot| {
            slot.access() == solve::SolveSlotAccess::ReadOnly
                && slot.value_type().dimensions().is_empty()
                && slot.value_type().element_type() == solve::SolveScalarType::Boolean
        })
}

fn boolean_view(values: &[ConstantBoolean]) -> Result<Json, CodegenError> {
    serde_json::to_value(values).map_err(|error| CodegenError::template(error.to_string()))
}

fn array(view: &mut Json) -> Result<&mut Vec<Json>, CodegenError> {
    view.as_array_mut()
        .ok_or_else(|| CodegenError::template("missing typed program array"))
}

fn mask(values: impl IntoIterator<Item = bool>) -> Json {
    Json::Array(values.into_iter().map(Json::Bool).collect())
}

fn output_reads(outputs: &[solve::SolvePureCallOutput], read: impl Fn(usize) -> bool) -> Vec<bool> {
    outputs
        .iter()
        .enumerate()
        .map(|(i, output)| output.kind() != solve::SolvePureCallOutputKind::Result || read(i))
        .collect()
}
