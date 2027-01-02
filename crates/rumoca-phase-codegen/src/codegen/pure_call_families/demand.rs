//! Link the FMI typed entries for the output sets read by scalar and typed callers.
use super::{
    CodegenError, Json, PureCallFamilies, ReachableCallOwners, owner_entry_json, route_calls,
};
use rumoca_ir_solve::{self as solve, SolveVisitor};
use rumoca_phase_solve::deferred_carries::PreparedDeferredCarries;
use rumoca_phase_solve::grouped_prefix::GroupedPrefixCalls;
use rumoca_phase_solve::literal_call_inputs::ScalarLiteralInputs;
use rumoca_phase_solve::packed_substitution::{
    PackedCallPaths, prepare_cuda_packed_calls, prepare_packed_call_paths,
};
use rumoca_phase_solve::scalar_boolean_calls::ScalarBooleanCall;
use rumoca_phase_solve::status_call_demands;
use std::collections::{BTreeMap, BTreeSet};
use std::convert::Infallible;
use std::fmt::Write;
use std::sync::Arc;

mod program;

#[derive(Default)]
struct PreparedCalls<'a, 'table> {
    extra: &'a [Arc<solve::ScalarProgramBlock>],
    /// The folds the selected host target forks onto threads, if any.
    host_forks: Option<&'a solve::SolveHostForks>,
    deferred: Option<&'a PreparedDeferredCarries<'table>>,
    grouped_prefix: Option<&'a GroupedPrefixCalls<'table>>,
    portable: bool,
    packed: Arc<PackedCallPaths>,
    packed_expansion: usize,
}

/// The work estimate of every fold of `table` that Solve forks onto host
/// threads (`host_forks`), keyed by the address of its enclosing program and
/// its operation index. None for a target that declares no host forks.
fn parallel_folds(
    table: &solve::SolvePureCallTable,
    forks: Option<&solve::SolveHostForks>,
) -> BTreeMap<(usize, usize), u64> {
    let Some(forks) = forks else {
        return BTreeMap::new();
    };
    rumoca_phase_solve::map_workers::host_forks(table, forks)
        .into_iter()
        .map(|proof| {
            let (_, program, index) = proof.site();
            ((std::ptr::from_ref(program).addr(), index), proof.work())
        })
        .collect()
}

pub(crate) fn demand_suffix(reads: &[bool]) -> String {
    let mut name = String::from("_reads");
    for (index, &read) in reads.iter().enumerate() {
        if read {
            name.push('_');
            name.push_str(&index.to_string());
        }
    }
    name
}

#[derive(Clone, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct Demand {
    family: usize,
    directional: bool,
    reads: Vec<bool>,
    constant_booleans: Vec<solve::SolveBooleanInput>,
    prefix_context: Option<(usize, u32)>,
    packed_context: Option<(usize, u32)>,
}

fn lane_value_symbol(
    family: u32,
    demand: Option<String>,
    bindings: minijinja::Value,
    variants: &BTreeSet<String>,
) -> Option<String> {
    let base = format!("rumoca_scalar_pure_{family}");
    let boolean = bindings.get_attr("boolean").ok()?;
    let bound = boolean
        .downcast_object_ref::<ScalarBooleanCallView>()
        .and_then(|call| Demand::bound_scalar(&call.0, family as usize, &BTreeMap::new()))
        .map(|bound| bound.scalar_symbol(false));
    let packed = bindings.get_attr("packed").ok()?;
    Some(
        packed
            .as_str()
            .map(str::to_owned)
            .into_iter()
            .chain(bound)
            .chain(demand.map(|demand| format!("{base}{demand}")))
            .find(|symbol| variants.contains(symbol))
            .unwrap_or(base),
    )
}

fn initial_demands(
    linker: &program::Linker<'_, '_>,
    scalar: impl IntoIterator<Item = (usize, bool, bool, Vec<bool>)>,
    bound: BTreeSet<(Demand, bool)>,
) -> Result<(BTreeSet<Demand>, BTreeSet<Demand>), CodegenError> {
    let mut entries = bound;
    for (owner, directional, observation, reads) in scalar {
        let demand = Demand {
            family: linker.family(owner)?,
            directional,
            reads,
            constant_booleans: Vec::new(),
            prefix_context: None,
            packed_context: None,
        };
        entries.insert((demand, observation));
    }
    let mut scalar = BTreeSet::new();
    let mut observations = BTreeSet::new();
    for (demand, observation) in entries {
        if !linker.admits_bound_inputs(&demand) {
            continue;
        }
        if observation {
            observations.insert(demand);
        } else {
            scalar.insert(demand);
        }
    }
    Ok((scalar, observations))
}

impl Demand {
    fn scalar_ranges(
        &self,
        table: &solve::SolvePureCallTable,
    ) -> Result<Vec<[usize; 2]>, CodegenError> {
        let owner = &table.owners()[self.source_owner()];
        let outputs = if self.directional {
            owner
                .directional()
                .ok_or_else(|| CodegenError::template("missing linked directional body"))?
                .outputs()
        } else {
            owner.outputs()
        };
        status_call_demands::value_result_ranges(outputs, &self.reads)
            .ok_or_else(|| CodegenError::template("invalid checked scalar call result interface"))
    }

    fn source_owner(&self) -> usize {
        self.packed_context
            .or(self.prefix_context)
            .map_or(self.family, |(_, owner)| owner as usize)
    }

    fn symbol(&self) -> String {
        self.symbol_with_demand(&demand_suffix(&self.reads))
    }

    fn symbol_with_demand(&self, suffix: &str) -> String {
        let mut symbol = format!("{}{suffix}", self.family);
        append_boolean_bindings(&mut symbol, &self.constant_booleans);
        if let Some((context, _)) = self.prefix_context {
            let _ = write!(symbol, "_prefix{context}");
        }
        if let Some((context, _)) = self.packed_context {
            let _ = write!(symbol, "_packed{context}");
        }
        symbol
    }

    fn scalar_symbol(&self, observation: bool) -> String {
        self.scalar_symbol_with_demand(observation, &demand_suffix(&self.reads))
    }

    fn scalar_symbol_with_demand(&self, observation: bool, suffix: &str) -> String {
        let symbol = self.symbol_with_demand(suffix);
        if observation {
            return format!("rumoca_scalar_observe_{symbol}");
        }
        let kind = if self.directional { "directional_" } else { "" };
        format!("rumoca_scalar_pure_{kind}{symbol}")
    }

    fn bound_scalar(
        call: &ScalarBooleanCall,
        family: usize,
        fixed: &BTreeMap<usize, bool>,
    ) -> Option<Self> {
        let constant_booleans = call.bindings(|coordinate| fixed.get(&coordinate).copied());
        (!constant_booleans.is_empty()).then(|| Self {
            family,
            directional: call.directional(),
            reads: call.output_reads(),
            constant_booleans,
            prefix_context: None,
            packed_context: None,
        })
    }
}

struct ScalarDemands<'a> {
    values: BTreeSet<(usize, bool, bool, Vec<bool>)>,
    bound: BTreeSet<(Demand, bool)>,
    symbols: &'a [u32],
    fixed: &'a BTreeMap<usize, bool>,
    packed: &'a PackedCallPaths,
    emit_directional: bool,
}

impl SolveVisitor for ScalarDemands<'_> {
    type Error = Infallible;

    fn enter_linear_op_slice(
        &mut self,
        _: solve::LinearOpSliceKind,
        ops: &[solve::LinearOp],
    ) -> Result<(), Infallible> {
        let demands = status_call_demands::scalar_demands(ops);
        let booleans = ScalarBooleanCall::with_demands(ops, &demands);
        let admitted = demands
            .values()
            .filter(|call| self.emit_directional || !call.directional);
        self.values.extend(admitted.map(|call| {
            (
                call.owner.index() as usize,
                call.directional,
                call.observation,
                call.reads.clone(),
            )
        }));
        for call in booleans.values() {
            if call.directional() && !self.emit_directional {
                continue;
            }
            let Some(&family) = self.symbols.get(call.owner().index() as usize) else {
                continue;
            };
            let Some(demand) = Demand::bound_scalar(call, family as usize, self.fixed) else {
                continue;
            };
            self.bound.insert((demand, call.observation()));
        }
        self.add_packed_calls(ops, &demands, &booleans);
        Ok(())
    }
}

impl ScalarDemands<'_> {
    fn add_packed_calls(
        &mut self,
        ops: &[solve::LinearOp],
        demands: &BTreeMap<usize, solve::ScalarCallDemand>,
        booleans: &BTreeMap<usize, ScalarBooleanCall>,
    ) {
        for (operation, key) in ScalarLiteralInputs::in_program(ops) {
            let Some(context) = self.packed.root(&key) else {
                continue;
            };
            let Some(path) = self.packed.context(context) else {
                continue;
            };
            let Some(&family) = self.symbols.get(path.owner as usize) else {
                continue;
            };
            let reads = demands.get(&operation).map_or_else(
                || vec![true; key.output_count()],
                |demand| demand.reads.clone(),
            );
            let constant_booleans = booleans.get(&operation).map_or_else(Vec::new, |call| {
                call.bindings(|coordinate| self.fixed.get(&coordinate).copied())
            });
            let demand = Demand {
                family: family as usize,
                directional: false,
                reads,
                constant_booleans,
                prefix_context: None,
                packed_context: Some((context, path.owner)),
            };
            self.bound.insert((demand, false));
        }
    }
}

impl PureCallFamilies {
    pub(in crate::codegen) fn for_model(
        table: &solve::SolvePureCallTable,
        problem: &solve::SolveProblem,
        artifacts: &solve::SolveArtifacts,
        emit_directional: bool,
        host_forks: Option<&solve::SolveHostForks>,
        calls: crate::CudaLaneCalls<'_>,
    ) -> Result<Self, CodegenError> {
        let packed_target = calls.packed;
        let map_target = calls.maps;
        let target = packed_target.or(map_target.map(|(profile, _)| profile));
        let (families, packed) = rayon::join(
            || {
                let reachable =
                    ReachableCallOwners::for_model(table, problem, artifacts, emit_directional)
                        .ok_or_else(|| {
                            CodegenError::template("Solve call closure contains a foreign owner")
                        })?;
                Self::new_for_forms(
                    table,
                    emit_directional,
                    calls.local_budget(),
                    Some(&reachable),
                )
            },
            || prepare_cuda_packed_calls(table, problem, artifacts, packed_target),
        );
        let (mut families, frames) = families?.link_model_calls(
            table,
            problem,
            artifacts,
            &BTreeMap::new(),
            // Without a target profile the calls are host code: 64-bit Integers.
            target.map_or(solve::SolveIntegerDeployment::Wide, |profile| {
                profile.select().integer_deployment()
            }),
            PreparedCalls {
                host_forks,
                packed: Arc::new(packed),
                packed_expansion: packed_target
                    .map_or(0, solve::SolveTargetProfile::max_unrolled_operations),
                ..PreparedCalls::default()
            },
        )?;
        if packed_target.is_some() {
            families.mark_typed_literal_entries(problem, artifacts);
            let (literals, callees) =
                super::super::typed_literal_calls::LaneIntegerLiterals::prepare(
                    table, problem, artifacts,
                );
            super::super::typed_literal_calls::mark_integer_entries(
                Arc::make_mut(&mut families.owners).as_mut_slice(),
                &callees,
                &families.symbols,
            );
            families.lane_integer_literals = Arc::new(literals);
        }
        if let Some((profile, launch)) = map_target {
            families.prepare_cuda_maps(table, profile, &frames, launch)?;
        }
        Ok(families)
    }

    pub(in crate::codegen) fn for_fmi_model<'table>(
        component: &'table solve::fmi::FmiCCodegenView,
        fixed: &BTreeMap<usize, bool>,
        emit_directional: bool,
        extra: &[Arc<solve::ScalarProgramBlock>],
    ) -> Result<(Self, solve::SpecializedFrames<'table>), CodegenError> {
        let table = component.pure_calls();
        let portable = component.device_arithmetic() == solve::SolveDeviceArithmetic::Portable;
        // The family views and target proofs read the same immutable owner
        // table. Link their results only after both are prepared.
        let (families, (grouped_prefix, packed, deferred)) = rayon::join(
            || {
                let reachable = ReachableCallOwners::including_programs(
                    table,
                    component.problem(),
                    component.artifacts(),
                    emit_directional,
                    extra.iter().map(Arc::as_ref),
                )
                .ok_or_else(|| {
                    CodegenError::template("FMI call closure contains a foreign owner")
                })?;
                Self::new_for_forms(
                    table,
                    emit_directional,
                    u64::from(component.local_tensor_bytes()),
                    Some(&reachable),
                )
            },
            || {
                let grouped_prefix = portable.then(|| {
                    rumoca_phase_solve::grouped_prefix::prepare_grouped_prefix_calls(table)
                });
                let target = component.target_profile();
                let packed = prepare_packed_call_paths(
                    table,
                    component.problem(),
                    component.artifacts(),
                    target,
                );
                let deferred = rumoca_phase_solve::deferred_carries::prepare_deferred_carries(
                    table,
                    target.map(|_| &packed),
                );
                (grouped_prefix, packed, deferred)
            },
        );
        let (mut families, frames) = families?.link_model_calls(
            table,
            component.problem(),
            component.artifacts(),
            fixed,
            component.integer_deployment(),
            PreparedCalls {
                extra,
                host_forks: component.host_forks(),
                deferred: Some(&deferred),
                grouped_prefix: grouped_prefix.as_ref(),
                portable,
                packed: Arc::new(packed),
                packed_expansion: 0,
            },
        )?;
        if !portable {
            families.mark_typed_literal_entries(component.problem(), component.artifacts());
        }
        Ok((families, frames))
    }

    fn link_model_calls<'table>(
        mut self,
        table: &'table solve::SolvePureCallTable,
        problem: &solve::SolveProblem,
        artifacts: &solve::SolveArtifacts,
        fixed: &BTreeMap<usize, bool>,
        integer_deployment: solve::SolveIntegerDeployment,
        prepared: PreparedCalls<'_, 'table>,
    ) -> Result<(Self, solve::SpecializedFrames<'table>), CodegenError> {
        self.integer_deployment = integer_deployment;
        self.packed = Arc::clone(&prepared.packed);
        let mut demands = ScalarDemands {
            values: BTreeSet::new(),
            bound: BTreeSet::new(),
            symbols: &self.symbols,
            fixed,
            packed: &self.packed,
            emit_directional: self.emit_directional,
        };
        let Ok(()) = demands.visit_solve_problem(problem);
        let Ok(()) = demands.visit_solve_artifacts(artifacts);
        for block in prepared.extra {
            let Ok(()) = demands.visit_scalar_program_block(block);
        }
        let ScalarDemands { values, bound, .. } = demands;
        let specialized = self.link_prepared_demands(table, values, bound, &prepared)?;
        Ok((self, specialized))
    }

    #[cfg(all(test, target_os = "linux"))]
    pub(super) fn link_demands<'table>(
        &mut self,
        table: &'table solve::SolvePureCallTable,
        scalar: impl IntoIterator<Item = (usize, bool, bool, Vec<bool>)>,
        bound: BTreeSet<(Demand, bool)>,
    ) -> Result<solve::SpecializedFrames<'table>, CodegenError> {
        let deferred = rumoca_phase_solve::deferred_carries::prepare_deferred_carries(table, None);
        let grouped_prefix =
            rumoca_phase_solve::grouped_prefix::prepare_grouped_prefix_calls(table);
        self.link_prepared_demands(
            table,
            scalar,
            bound,
            &PreparedCalls {
                deferred: Some(&deferred),
                grouped_prefix: Some(&grouped_prefix),
                portable: true,
                ..PreparedCalls::default()
            },
        )
    }

    fn link_prepared_demands<'table>(
        &mut self,
        table: &'table solve::SolvePureCallTable,
        scalar: impl IntoIterator<Item = (usize, bool, bool, Vec<bool>)>,
        bound: BTreeSet<(Demand, bool)>,
        prepared: &PreparedCalls<'_, 'table>,
    ) -> Result<solve::SpecializedFrames<'table>, CodegenError> {
        let linker = program::Linker {
            table,
            symbols: &self.symbols,
            integer_deployment: self.integer_deployment,
            deferred: prepared.deferred,
            grouped_prefix: prepared.grouped_prefix,
            identities: prepared
                .portable
                .then(|| rumoca_phase_solve::identity_results::PreparedIdentityResults::new(table)),
            packed: &self.packed,
            local_budget: self.local_budget,
            packed_expansion: prepared.packed_expansion,
            read_only_fills: rumoca_phase_solve::read_only_fills::PreparedReadOnlyFills::for_table(
                table,
            ),
            covered_fills: rumoca_phase_solve::covered_fills::PreparedCoveredFills::for_table(
                table,
            ),
            parallel_folds: parallel_folds(table, prepared.host_forks),
            loop_callees: table.loop_callees(),
            private_outputs: Some(
                rumoca_phase_solve::staged_outputs::PrivateStagedOutputs::for_table(table),
            ),
            staged_outputs: prepared
                .deferred
                .is_some()
                .then(|| rumoca_phase_solve::staged_outputs::PreparedStagedOutputs::new(table)),
        };
        let (scalar, observations) = initial_demands(&linker, scalar, bound)?;
        let mut pending: BTreeSet<_> = scalar.iter().chain(&observations).cloned().collect();
        linker.link_complete(
            Arc::make_mut(&mut self.owners).as_mut_slice(),
            false,
            &mut pending,
        )?;
        linker.link_complete(
            Arc::make_mut(&mut self.directional).as_mut_slice(),
            true,
            &mut pending,
        )?;
        let mut emitted = BTreeSet::new();
        let mut family_frames = vec![0; self.symbols.len()];
        while let Some(demand) = pending.pop_first() {
            if !emitted.insert(demand.clone()) {
                continue;
            }
            let scalar_entry = scalar.contains(&demand);
            let observation = observations.contains(&demand);
            let (json, specialized_bytes) =
                linker.specialized(&demand, scalar_entry, observation, &mut pending)?;
            let frame = &mut family_frames[demand.family];
            *frame = (*frame).max(specialized_bytes);
            let target = if demand.directional {
                &mut self.directional
            } else {
                &mut self.owners
            };
            Arc::make_mut(target).push(json);
            if scalar_entry {
                let symbol = demand.scalar_symbol(false);
                let ranges = demand.scalar_ranges(table)?;
                self.value_entry_ranges.insert(symbol.clone(), ranges);
                self.variants.insert(symbol);
            }
            if observation {
                self.variants.insert(demand.scalar_symbol(true));
            }
        }
        program::mark_private_definitions(
            Arc::make_mut(&mut self.owners).as_mut_slice(),
            &self.directional,
        );
        // Reservations follow original owner edges, while C calls route by family.
        let owner_frames = self
            .symbols
            .iter()
            .map(|&family| family_frames.get(family as usize).copied().unwrap_or(0))
            .collect();
        let forms = if self.directional.is_empty() {
            solve::SolvePureCallForms::Primal
        } else {
            solve::SolvePureCallForms::PrimalAndDirectional
        };
        solve::SpecializedFrames::from_linked_owners(table, owner_frames, forms).ok_or_else(|| {
            CodegenError::template("specialized frames do not cover the pure-call table")
        })
    }

    pub(in crate::codegen) fn packed_scalar_callees(
        &self,
        fixed: BTreeMap<usize, bool>,
    ) -> minijinja::Value {
        let paths = Arc::clone(&self.packed);
        let symbols = self.symbols.clone();
        let variants = self.variants.clone();
        minijinja::Value::from_function(
            move |view: minijinja::Value, suffix: Option<String>, boolean: minijinja::Value| {
                let key = &view.downcast_object_ref::<ScalarPackedCallView>()?.0;
                let context = paths.root(key)?;
                let path = paths.context(context)?;
                let family = symbols.get(path.owner as usize)?;
                let suffix =
                    suffix.unwrap_or_else(|| demand_suffix(&vec![true; key.output_count()]));
                let mut name = format!("rumoca_scalar_pure_{family}{suffix}");
                if let Some(view) = boolean.downcast_object_ref::<ScalarBooleanCallView>() {
                    let bindings = view
                        .0
                        .bindings(|coordinate| fixed.get(&coordinate).copied());
                    append_boolean_bindings(&mut name, &bindings);
                }
                let _ = write!(name, "_packed{context}");
                variants.contains(&name).then_some(name)
            },
        )
    }

    /// Select one ABI entry and its exact scalar stores for a lane caller.
    pub(in crate::codegen) fn lane_call_entries(&self) -> minijinja::Value {
        let symbols = self.symbols.clone();
        let variants = self.variants.clone();
        let ranges = self.value_entry_ranges.clone();
        let integer_literals = Arc::clone(&self.lane_integer_literals);
        minijinja::Value::from_function(
            move |owner: usize,
                  observation: bool,
                  count: usize,
                  demand: Option<String>,
                  bindings: minijinja::Value| {
                let &family = symbols.get(owner).filter(|&&family| family != u32::MAX)?;
                let symbol = if observation {
                    format!("rumoca_scalar_observe_{family}")
                } else {
                    lane_value_symbol(family, demand, bindings.clone(), &variants)?
                };
                let full = [[0, count]];
                let published = ranges.get(&symbol).map_or(full.as_slice(), Vec::as_slice);
                let integer_inputs = (!observation)
                    .then(|| bindings.get_attr("literals").ok())
                    .flatten()
                    .and_then(|value| {
                        let call = value.downcast_object_ref::<ScalarPackedCallView>()?;
                        integer_literals.input_symbols(&call.0)
                    });
                Some(minijinja::context! {
                    symbol => symbol, published => published, integer_inputs => integer_inputs,
                })
            },
        )
    }

    pub(in crate::codegen) fn bound_scalar_callees(
        &self,
        fixed: BTreeMap<usize, bool>,
    ) -> minijinja::Value {
        let symbols = self.symbols.clone();
        let variants = self.variants.clone();
        minijinja::Value::from_function(move |view: minijinja::Value| {
            let call = &view.downcast_object_ref::<ScalarBooleanCallView>()?.0;
            let family = *symbols.get(call.owner().index() as usize)? as usize;
            let bound = Demand::bound_scalar(call, family, &fixed)?;
            let symbol = bound.scalar_symbol(call.observation());
            variants.contains(&symbol).then_some(symbol)
        })
    }
}

fn append_boolean_bindings(symbol: &mut String, bindings: &[solve::SolveBooleanInput]) {
    for binding in bindings {
        let _ = write!(symbol, "_b{}_{}", binding.input, u8::from(binding.value));
    }
}

#[derive(Debug)]
struct ScalarBooleanCallView(ScalarBooleanCall);

impl minijinja::value::Object for ScalarBooleanCallView {}

pub(in crate::codegen) fn scalar_boolean_call_value(call: &ScalarBooleanCall) -> minijinja::Value {
    minijinja::Value::from_object(ScalarBooleanCallView(call.clone()))
}

#[derive(Debug)]
struct ScalarPackedCallView(ScalarLiteralInputs);

impl minijinja::value::Object for ScalarPackedCallView {}

pub(in crate::codegen) fn scalar_packed_call_value(call: &ScalarLiteralInputs) -> minijinja::Value {
    minijinja::Value::from_object(ScalarPackedCallView(call.clone()))
}
