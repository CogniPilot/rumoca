//! Link the FMI typed entries for the output sets read by scalar and typed callers.
use super::{CodegenError, Json, PureCallFamilies, owner_json, route_calls};
use rumoca_ir_solve::{self as solve, LinearOp, SolveVisitor};
use rumoca_phase_solve::deferred_carries::PreparedDeferredCarries;
use rumoca_phase_solve::grouped_prefix::GroupedPrefixCalls;
use rumoca_phase_solve::literal_call_inputs::ScalarLiteralInputs;
use rumoca_phase_solve::packed_substitution::{PackedCallPaths, prepare_packed_call_paths};
use rumoca_phase_solve::status_call_demands;
use std::collections::{BTreeMap, BTreeSet};
use std::convert::Infallible;
use std::fmt::Write;
use std::sync::Arc;

mod program;

#[derive(Default)]
struct PreparedCalls<'a, 'table> {
    deferred: Option<&'a PreparedDeferredCarries<'table>>,
    grouped_prefix: Option<&'a GroupedPrefixCalls<'table>>,
    portable: bool,
    packed: Arc<PackedCallPaths>,
    callback_owned_assertion_values: Arc<BTreeSet<u32>>,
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

impl Demand {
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
        call: &solve::ScalarBooleanCall,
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
    callback_owned_assertion_values: &'a BTreeSet<u32>,
}

impl SolveVisitor for ScalarDemands<'_> {
    type Error = Infallible;

    fn enter_linear_op_slice(
        &mut self,
        _: solve::LinearOpSliceKind,
        ops: &[solve::LinearOp],
    ) -> Result<(), Infallible> {
        let demands = self.scalar_demands(ops);
        let booleans = solve::ScalarBooleanCall::in_program(ops);
        self.values.extend(demands.values().map(|call| {
            (
                call.owner.index() as usize,
                call.directional,
                call.observation,
                call.reads.clone(),
            )
        }));
        for (&index, call) in &booleans {
            let Some(&family) = self.symbols.get(call.owner().index() as usize) else {
                continue;
            };
            let Some(mut demand) = Demand::bound_scalar(call, family as usize, self.fixed) else {
                continue;
            };
            if let Some(reads) = demands.get(&index) {
                demand.reads.clone_from(&reads.reads);
            }
            self.bound.insert((demand, call.observation()));
        }
        self.add_packed_calls(ops, &demands, &booleans);
        Ok(())
    }
}

impl ScalarDemands<'_> {
    fn scalar_demands(&self, ops: &[LinearOp]) -> BTreeMap<usize, solve::ScalarCallDemand> {
        let mut demands = solve::ScalarCallDemand::in_program(ops);
        if self.callback_owned_assertion_values.is_empty() {
            return demands;
        }
        for (ordinal, reads) in status_call_demands::value_reads(ops) {
            let LinearOp::PureCall { site, .. } = &ops[ordinal] else {
                continue;
            };
            let owner = site.owner();
            if self
                .callback_owned_assertion_values
                .contains(&owner.index())
            {
                demands.insert(
                    ordinal,
                    solve::ScalarCallDemand {
                        owner,
                        directional: false,
                        observation: false,
                        reads,
                    },
                );
            }
        }
        demands
    }

    fn add_packed_calls(
        &mut self,
        ops: &[solve::LinearOp],
        demands: &BTreeMap<usize, solve::ScalarCallDemand>,
        booleans: &BTreeMap<usize, solve::ScalarBooleanCall>,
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
    ) -> Result<Self, CodegenError> {
        Self::for_model_with_booleans(
            table,
            problem,
            artifacts,
            &BTreeMap::new(),
            Default::default(),
            PreparedCalls::default(),
        )
        .map(|(families, _)| families)
    }

    pub(in crate::codegen) fn for_fmi_model<'table>(
        component: &'table solve::fmi::FmiCCodegenView,
        fixed: &BTreeMap<usize, bool>,
    ) -> Result<(Self, solve::SpecializedFrames<'table>), CodegenError> {
        let table = component.pure_calls();
        let deferred = rumoca_phase_solve::deferred_carries::prepare_deferred_carries(table);
        let portable = component.device_arithmetic() == solve::SolveDeviceArithmetic::Portable;
        let grouped_prefix = portable
            .then(|| rumoca_phase_solve::grouped_prefix::prepare_grouped_prefix_calls(table));
        let packed = component.target_profile().map(|target| {
            prepare_packed_call_paths(table, component.problem(), component.artifacts(), target)
        });
        Self::for_model_with_booleans(
            table,
            component.problem(),
            component.artifacts(),
            fixed,
            component.integer_deployment(),
            PreparedCalls {
                deferred: Some(&deferred),
                grouped_prefix: grouped_prefix.as_ref(),
                portable,
                packed: Arc::new(packed.unwrap_or_default()),
                callback_owned_assertion_values: Arc::new(if portable {
                    status_call_demands::callback_owned_assertion_values(table)
                } else {
                    BTreeSet::new()
                }),
            },
        )
    }

    fn for_model_with_booleans<'table>(
        table: &'table solve::SolvePureCallTable,
        problem: &solve::SolveProblem,
        artifacts: &solve::SolveArtifacts,
        fixed: &BTreeMap<usize, bool>,
        integer_deployment: solve::SolveIntegerDeployment,
        prepared: PreparedCalls<'_, 'table>,
    ) -> Result<(Self, solve::SpecializedFrames<'table>), CodegenError> {
        let mut families = Self::new(table)?;
        families.integer_deployment = integer_deployment;
        families.packed = prepared.packed;
        families.callback_owned_assertion_values = prepared.callback_owned_assertion_values;
        let mut demands = ScalarDemands {
            values: BTreeSet::new(),
            bound: BTreeSet::new(),
            symbols: &families.symbols,
            fixed,
            packed: &families.packed,
            callback_owned_assertion_values: &families.callback_owned_assertion_values,
        };
        let Ok(()) = demands.visit_solve_problem(problem);
        let Ok(()) = demands.visit_solve_artifacts(artifacts);
        let ScalarDemands { values, bound, .. } = demands;
        let specialized = families.link_prepared_demands(
            table,
            values,
            bound,
            prepared.deferred,
            prepared.grouped_prefix,
            prepared.portable,
        )?;
        Ok((families, specialized))
    }

    #[cfg(all(test, target_os = "linux"))]
    pub(super) fn link_demands<'table>(
        &mut self,
        table: &'table solve::SolvePureCallTable,
        scalar: impl IntoIterator<Item = (usize, bool, bool, Vec<bool>)>,
        bound: BTreeSet<(Demand, bool)>,
    ) -> Result<solve::SpecializedFrames<'table>, CodegenError> {
        let deferred = rumoca_phase_solve::deferred_carries::prepare_deferred_carries(table);
        let grouped_prefix =
            rumoca_phase_solve::grouped_prefix::prepare_grouped_prefix_calls(table);
        self.link_prepared_demands(
            table,
            scalar,
            bound,
            Some(&deferred),
            Some(&grouped_prefix),
            true,
        )
    }

    fn link_prepared_demands<'table>(
        &mut self,
        table: &'table solve::SolvePureCallTable,
        scalar: impl IntoIterator<Item = (usize, bool, bool, Vec<bool>)>,
        bound: BTreeSet<(Demand, bool)>,
        deferred: Option<&PreparedDeferredCarries<'table>>,
        grouped_prefix: Option<&GroupedPrefixCalls<'table>>,
        portable: bool,
    ) -> Result<solve::SpecializedFrames<'table>, CodegenError> {
        let linker = program::Linker {
            table,
            symbols: &self.symbols,
            integer_deployment: self.integer_deployment,
            deferred,
            grouped_prefix,
            identities: portable
                .then(|| rumoca_phase_solve::identity_results::PreparedIdentityResults::new(table)),
            packed: &self.packed,
            private_outputs: portable.then(|| {
                rumoca_phase_solve::staged_outputs::PrivateStagedOutputs::for_table(table)
            }),
            staged_outputs: deferred
                .is_some()
                .then(|| rumoca_phase_solve::staged_outputs::PreparedStagedOutputs::new(table)),
        };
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
        let mut pending = scalar.clone();
        pending.extend(observations.iter().cloned());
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
                self.variants.insert(demand.scalar_symbol(false));
            }
            if observation {
                self.variants.insert(demand.scalar_symbol(true));
            }
        }
        // Reservations follow original owner edges, while C calls route by family.
        let owner_frames = self
            .symbols
            .iter()
            .map(|&family| family_frames[family as usize])
            .collect();
        solve::SpecializedFrames::from_linked_owners(table, owner_frames).ok_or_else(|| {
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

    pub(in crate::codegen) fn bound_scalar_callees(
        &self,
        fixed: BTreeMap<usize, bool>,
    ) -> minijinja::Value {
        let symbols = self.symbols.clone();
        let variants = self.variants.clone();
        minijinja::Value::from_function(move |view: minijinja::Value, suffix: Option<String>| {
            let call = &view.downcast_object_ref::<ScalarBooleanCallView>()?.0;
            let family = *symbols.get(call.owner().index() as usize)? as usize;
            let bound = Demand::bound_scalar(call, family, &fixed)?;
            let symbol = suffix.map_or_else(
                || bound.scalar_symbol(call.observation()),
                |suffix| bound.scalar_symbol_with_demand(call.observation(), &suffix),
            );
            variants.contains(&symbol).then_some(symbol)
        })
    }

    pub(in crate::codegen) fn scalar_value_demand(&self) -> minijinja::Value {
        let checked = Arc::clone(&self.callback_owned_assertion_values);
        minijinja::Value::from_function(move |owner: u32, value: String| {
            checked.contains(&owner).then_some(value)
        })
    }
}

fn append_boolean_bindings(symbol: &mut String, bindings: &[solve::SolveBooleanInput]) {
    for binding in bindings {
        let _ = write!(symbol, "_b{}_{}", binding.input, u8::from(binding.value));
    }
}

#[derive(Debug)]
struct ScalarBooleanCallView(solve::ScalarBooleanCall);

impl minijinja::value::Object for ScalarBooleanCallView {}

pub(in crate::codegen) fn scalar_boolean_call_value(
    call: &solve::ScalarBooleanCall,
) -> minijinja::Value {
    minijinja::Value::from_object(ScalarBooleanCallView(call.clone()))
}

#[derive(Debug)]
struct ScalarPackedCallView(ScalarLiteralInputs);

impl minijinja::value::Object for ScalarPackedCallView {}

pub(in crate::codegen) fn scalar_packed_call_value(call: &ScalarLiteralInputs) -> minijinja::Value {
    minijinja::Value::from_object(ScalarPackedCallView(call.clone()))
}
