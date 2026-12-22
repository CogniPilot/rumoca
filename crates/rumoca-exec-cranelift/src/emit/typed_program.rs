//! Native final-boundary lowering for the checked typed pure-call table.
//!
//! One compiler-issued owner becomes one machine-code helper. Aggregate
//! registers remain compact typed ranges in IR and are materialized as one
//! contiguous 64-bit-cell range only inside this execution adapter.

mod assertions;
mod assigned_state;
#[cfg(test)]
mod assigned_state_tests;
mod control;
mod elementwise;
mod expansion;
mod f64_call;
pub use f64_call::{CompiledCheckedF64Call, CompiledF64Call};
mod flat_map;
#[cfg(test)]
mod fold_comparison_tests;
mod inline_call;
mod input_results;
#[cfg(test)]
mod input_reuse_tests;
mod integer;
mod layout;
#[cfg(test)]
mod layout_tests;
mod linear_solve;
mod native;
mod observation;
mod operators;
mod placement;
mod runtime_tensor;
pub(super) use native::rumoca_host_native;
#[cfg(test)]
mod local_store_tests;
#[cfg(test)]
mod pointwise_abs_tests;
#[cfg(test)]
mod pointwise_power_tests;
#[cfg(test)]
mod reduction_maximum_tests;
mod scalar_forwarding;
#[cfg(test)]
mod scalar_lifetime_tests;
mod shared_forms;
#[cfg(test)]
mod shared_forms_tests;
mod support;
mod symbols;
mod tensor;
#[cfg(test)]
mod tensor_product_tests;

use super::host_runtime::{host_jit_builder, register_math_symbols};
use super::owned_jit_module::{OwnedJitModule, declare_far_call_in_func};
use super::{
    CompileError, MathImports, emit_binary_op, emit_unary_op, finalize_jit_module, to_backend_err,
};
use super::{scratch, status};
use cranelift_codegen::ir::condcodes::{FloatCC, IntCC};
use cranelift_codegen::ir::{AbiParam, InstBuilder, MemFlags, Type, Value, types};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext};
use cranelift_jit::{JITBuilder, JITModule};
use cranelift_module::{FuncId, Linkage, Module};
use input_results::InputResults;
use layout::{IssuedHomes, ProgramLayout};
use observation::{
    ObservationLowering, declare_observation, observation_cells, publishes_predicates,
};
use operators::{map_binary, map_float_compare, map_int_compare, map_unary};
use rumoca_ir_solve as solve;
use std::collections::BTreeMap;
use std::sync::Arc;
use std::sync::atomic::{AtomicUsize, Ordering};
pub use support::{NativeFormDecline, NativeFormSupport, NativeOwnerSupport};
use symbols::{
    directional_owner_symbol, observation_owner_symbol, owner_symbol, recursive_owner_symbol,
};

const CELL_BYTES: usize = std::mem::size_of::<u64>();

static NEXT_TABLE_ID: AtomicUsize = AtomicUsize::new(0);

type BoundBodies = BTreeMap<(u32, Vec<solve::SolveBooleanInput>), Arc<solve::TypedProgram>>;

/// One typed pure-call body and the native function it is compiled into.
///
/// `input_count` and `outputs` are the body's declared arities, which fix
/// the tape layout. The tangent-carrying form has
/// its own body, its own native function, and its own input coordinate,
/// so it is compiled as a separate unit from the primal form of the same
/// owner.
#[derive(Clone, Copy)]
struct TypedProgramCompilation<'a> {
    function: FuncId,
    program: &'a solve::TypedProgram,
    input_count: usize,
    outputs: &'a [solve::SolvePureCallOutput],
    coordinate: solve::SolvePureCallInputCoordinate,
    /// The SOLVE-C62 group whose depth-carrying member form this unit is.
    recursion: Option<solve::SolveRecursiveGroup>,
    /// The owner whose assertion-observation form this unit is, if any.
    observation: Option<&'a solve::SolvePureCallOwner>,
    /// The table a call may inline its callee from (primal forms only).
    table: Option<&'a solve::SolvePureCallTable>,
    /// The trial-fault code of each predicate output whose failed check this
    /// value form records (`SolvePureCallTable::trial_fault_codes`); empty for other forms.
    trial_faults: &'a [Option<u64>],
    /// Which owners' observation forms can record an assertion
    /// (`SolvePureCallTable::observation_may_record`); empty for other forms.
    observation_records: &'a [bool],
}

/// Member-to-member calls inside one SOLVE-C62 group body: each passes the
/// caller's active depth plus one to the callee's depth-carrying form.
#[derive(Clone, Copy)]
struct RecursiveCalls<'a> {
    group: solve::SolveRecursiveGroup,
    functions: &'a [Option<FuncId>],
    depth: Value,
}

#[derive(Clone)]
pub(super) struct PureCallImport {
    pub(super) function: FuncId,
    /// The helper an assertion observation runs, when the owner has one: its
    /// observation form, or its primal form for an owner that publishes no
    /// predicate.
    pub(super) observation: Option<FuncId>,
    pub(super) inputs: Box<[solve::SolveValueType]>,
    pub(super) outputs: Box<[solve::SolvePureCallOutput]>,
    pub(super) directional: Option<Box<PureCallDirectionalImport>>,
}

#[derive(Clone)]
pub(super) struct PureCallDirectionalImport {
    pub(super) function: FuncId,
    pub(super) inputs: Box<[solve::SolveValueType]>,
    pub(super) outputs: Box<[solve::SolvePureCallOutput]>,
}

struct PureCallSymbol {
    owner: solve::SolvePureCallOwnerId,
    name: String,
    address: *const u8,
    inputs: Box<[solve::SolveValueType]>,
    outputs: Box<[solve::SolvePureCallOutput]>,
}

/// Owns the code memory for one completely compiled checked call table.
pub(crate) struct CompiledPureCallTable {
    scratch: scratch::ScratchOwner,
    /// The source table's largest frame reservation, which sized `scratch`
    /// and which every entry compiled against this table adds to its own
    /// frame bound.
    frame_reservation: u64,
    symbols: Box<[Option<PureCallSymbol>]>,
    directional_symbols: Box<[Option<PureCallSymbol>]>,
    observation_symbols: Box<[Option<PureCallSymbol>]>,
    symbol_addresses: Arc<BTreeMap<String, usize>>,
    support: Box<[NativeOwnerSupport]>,
    _source: solve::SolvePureCallTable,
    _input_results: Vec<InputResults>,
    // The JIT embeds pointers to operations for runtime fault provenance.
    _bound_bodies: BoundBodies,
    _module: OwnedJitModule,
}

#[cfg(test)]
thread_local! {
    static IMPORT_DECLARATIONS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// Number of pure-call import declarations made on this thread since the
/// last call.
#[cfg(test)]
pub(super) fn take_import_declarations() -> usize {
    IMPORT_DECLARATIONS.with(|count| count.replace(0))
}

#[cfg(test)]
thread_local! {
    static FOLD_LOWERINGS: std::cell::Cell<FoldLowerings> =
        const { std::cell::Cell::new(FoldLowerings { in_place: 0, copying: 0 }) };
}

/// How the folds lowered on this thread since the last call were emitted.
#[cfg(test)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct FoldLowerings {
    pub(crate) in_place: usize,
    pub(crate) copying: usize,
}

/// The folds lowered on this thread since the last call.
#[cfg(test)]
pub(crate) fn take_fold_lowerings() -> FoldLowerings {
    FOLD_LOWERINGS.with(|count| {
        count.replace(FoldLowerings {
            in_place: 0,
            copying: 0,
        })
    })
}

/// Count one lowered fold.
#[cfg(test)]
fn count_fold_lowering(in_place: bool) {
    FOLD_LOWERINGS.with(|count| {
        let mut lowerings = count.get();
        if in_place {
            lowerings.in_place += 1;
        } else {
            lowerings.copying += 1;
        }
        count.set(lowerings);
    });
}

impl CompiledPureCallTable {
    pub(super) fn expansion_source(&self) -> &solve::SolvePureCallTable {
        &self._source
    }

    /// The largest frame reservation of any owner of the source table
    /// (`SolvePureCallTable::largest_frame_reservation`), read once when the
    /// table was compiled.
    pub(super) fn frame_reservation(&self) -> u64 {
        self.frame_reservation
    }

    pub(crate) fn compile(table: &solve::SolvePureCallTable) -> Result<Self, CompileError> {
        let _source_scope = crate::expansion::call_table_scope(Some(table));
        let table_id = NEXT_TABLE_ID.fetch_add(1, Ordering::Relaxed);
        let support = support::decide(table_id, table)?;
        let mut compiler = TableCompiler::new(table_id, table, Emission::Define, &support)?;
        compiler.compile_all(table, &support)?;
        compiler.finish(table, support)
    }

    pub(crate) fn source_matches(&self, table: &solve::SolvePureCallTable) -> bool {
        self._source.shares_table_owner(table)
    }

    pub(crate) fn owner_support(
        &self,
        owner: solve::SolvePureCallOwnerId,
    ) -> Option<&NativeOwnerSupport> {
        self.support.get(owner.index() as usize)
    }

    /// Whether the native adapter owns the form `site` invokes, as admitted
    /// when the table was built.
    pub(crate) fn executes(&self, site: rumoca_eval_solve::PureCallInvocation<'_>) -> bool {
        self.scalar_result_supported(site.owner())
            && self
                .owner_support(site.owner())
                .is_some_and(|support| match site {
                    rumoca_eval_solve::PureCallInvocation::Primal(_) => support.primal_is_native(),
                    rumoca_eval_solve::PureCallInvocation::Directional(_) => {
                        support.directional_is_native()
                    }
                })
    }

    fn scalar_result_supported(&self, owner: solve::SolvePureCallOwnerId) -> bool {
        self._source.owner(owner).is_some_and(|owner| {
            owner.body().runtime_tensor_inputs().is_empty()
                && owner.body().runtime_tensor_results().is_empty()
        })
    }

    pub(super) fn register_symbols(&self, builder: &mut JITBuilder) {
        let symbols = Arc::clone(&self.symbol_addresses);
        // Each child module retains this table's code owner. Resolve only its
        // imports instead of copying every helper into every JIT symbol table.
        builder.symbol_lookup_fn(Box::new(move |name| {
            symbols.get(name).map(|&address| address as *const u8)
        }));
    }

    /// Whether the table issued any native helper. A module that may call
    /// one may read the caller's external tables.
    pub(super) fn has_symbols(&self) -> bool {
        self.symbols.iter().any(Option::is_some)
    }

    /// Declares the native helpers of `owner` in `module`. Emitters declare
    /// only the owners their bodies call: declaring the whole table in every
    /// module dominated model preparation.
    pub(super) fn declare_import(
        &self,
        module: &mut JITModule,
        owner: solve::SolvePureCallOwnerId,
    ) -> Result<Option<PureCallImport>, CompileError> {
        if !self.scalar_result_supported(owner) {
            return Ok(None);
        }
        let Some(symbol) = self
            .symbols
            .get(owner.index() as usize)
            .and_then(Option::as_ref)
            .filter(|symbol| symbol.owner == owner)
        else {
            return Ok(None);
        };
        #[cfg(test)]
        IMPORT_DECLARATIONS.with(|count| count.set(count.get() + 1));
        let pointer_type = module.target_config().pointer_type();
        let mut signature = module.make_signature();
        signature.returns.push(AbiParam::new(types::I8));
        signature.params.push(AbiParam::new(pointer_type));
        signature.params.push(AbiParam::new(pointer_type));
        signature.params.push(AbiParam::new(pointer_type)); // caller-owned scratch
        let function = module
            .declare_function(&symbol.name, Linkage::Import, &signature)
            .map_err(to_backend_err)?;
        let directional = declare_directional_import(
            module,
            &signature,
            self.directional_symbols
                .get(owner.index() as usize)
                .and_then(Option::as_ref),
        )?;
        Ok(Some(PureCallImport {
            function,
            observation: self.declare_observation_import(module, &signature, symbol)?,
            inputs: symbol.inputs.clone(),
            outputs: symbol.outputs.clone(),
            directional,
        }))
    }

    pub(crate) fn call_cells(
        &self,
        site: rumoca_eval_solve::PureCallInvocation<'_>,
        input: &[u64],
        output: &mut [u64],
    ) -> Result<(), CompileError> {
        if !self.scalar_result_supported(site.owner()) {
            return Err(CompileError::Input(
                "runtime tensor results require a typed caller".into(),
            ));
        }
        let symbol = match site {
            rumoca_eval_solve::PureCallInvocation::Primal(_) => self
                .symbols
                .get(site.owner().index() as usize)
                .and_then(Option::as_ref),
            rumoca_eval_solve::PureCallInvocation::Directional(_) => self
                .directional_symbols
                .get(site.owner().index() as usize)
                .and_then(Option::as_ref),
        }
        .filter(|symbol| {
            symbol.owner == site.owner()
                && symbol.inputs.as_ref() == site.inputs()
                && symbol.outputs.as_ref() == site.outputs()
        })
        .ok_or_else(|| {
            CompileError::Input(format!(
                "typed call site {} does not match its compiled owner",
                site.owner().index()
            ))
        })?;
        let input_count = scalar_type_count(&symbol.inputs, "typed call input")?;
        let output_count = symbol.outputs.iter().try_fold(0usize, |count, value| {
            count
                .checked_add(value.value_type().scalar_count() as usize)
                .ok_or_else(|| CompileError::Input("typed call output count overflows".into()))
        })?;
        if input.len() != input_count || output.len() != output_count {
            return Err(CompileError::Input(format!(
                "typed call payload has {}/{} cells; expected {input_count}/{output_count}",
                input.len(),
                output.len()
            )));
        }
        type TypedCall =
            unsafe extern "C" fn(*const u64, *mut u64, *mut scratch::NativeScratch) -> u8;
        // SAFETY: `symbol.address` is the finalized address of a Cranelift
        // function constructed with exactly the input/output/scratch-pointer/status `TypedCall` ABI.
        // The checked site/interface and cell extents are proved above, and
        // the owning JIT module remains alive in `self` for this call.
        let call: TypedCall = unsafe { std::mem::transmute(symbol.address) };
        // SAFETY: both slices have the exact checked cell extents required by
        // the compiled owner and remain valid for the duration of the call.
        let status = self
            .scratch
            .invoke(|arena| unsafe { call(input.as_ptr(), output.as_mut_ptr(), arena) });
        status::check(status)
    }
}

fn declare_directional_import(
    module: &mut JITModule,
    signature: &cranelift_codegen::ir::Signature,
    symbol: Option<&PureCallSymbol>,
) -> Result<Option<Box<PureCallDirectionalImport>>, CompileError> {
    let Some(symbol) = symbol else {
        return Ok(None);
    };
    let function = module
        .declare_function(&symbol.name, Linkage::Import, signature)
        .map_err(to_backend_err)?;
    Ok(Some(Box::new(PureCallDirectionalImport {
        function,
        inputs: symbol.inputs.clone(),
        outputs: symbol.outputs.clone(),
    })))
}

fn scalar_type_count(
    types: &[solve::SolveValueType],
    context: &str,
) -> Result<usize, CompileError> {
    types.iter().try_fold(0usize, |count, value_type| {
        count
            .checked_add(value_type.scalar_count() as usize)
            .ok_or_else(|| CompileError::Input(format!("{context} count overflows")))
    })
}

/// Whether lowered bodies are defined in the module or only lowered to find
/// which forms the adapter owns.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Emission {
    Define,
    Probe,
}

struct TableCompiler {
    table_id: usize,
    emission: Emission,
    module: OwnedJitModule,
    math: MathImports,
    functions: Vec<Option<FuncId>>,
    directional_functions: Vec<Option<FuncId>>,
    /// Assertion-observation form of each owner that publishes predicates.
    observation_functions: Vec<Option<FuncId>>,
    /// Which owners' observation forms can record an assertion, from Solve IR.
    observation_records: Vec<bool>,
    /// Depth-carrying form of each SOLVE-C62 group member.
    recursive_functions: Vec<Option<FuncId>>,
    input_results: Vec<InputResults>,
    bound_bodies: BoundBodies,
    /// The earlier owner whose forms each owner reuses (`shared_forms`).
    reused_forms: Vec<shared_forms::ReusedForms>,
}

impl TableCompiler {
    fn new(
        table_id: usize,
        table: &solve::SolvePureCallTable,
        emission: Emission,
        support: &[NativeOwnerSupport],
    ) -> Result<Self, CompileError> {
        let mut builder = host_jit_builder()?;
        register_math_symbols(&mut builder);
        let mut module = OwnedJitModule::new(JITModule::new(builder));
        let pointer_type = module.target_config().pointer_type();
        let mut signature = module.make_signature();
        signature.returns.push(AbiParam::new(types::I8));
        signature.params.push(AbiParam::new(pointer_type));
        signature.params.push(AbiParam::new(pointer_type));
        signature.params.push(AbiParam::new(pointer_type)); // caller-owned scratch
        let mut recursive_signature = signature.clone();
        recursive_signature
            .params
            .insert(2, AbiParam::new(types::I64));
        let mut functions = Vec::with_capacity(table.owners().len());
        let mut directional_functions = Vec::with_capacity(table.owners().len());
        let mut recursive_functions = Vec::with_capacity(table.owners().len());
        let mut observation_functions = Vec::with_capacity(table.owners().len());
        let reused_forms = shared_forms::reused_forms(table);
        for ((owner, admitted), reused) in table.owners().iter().zip(support).zip(&reused_forms) {
            if !admitted.primal_is_native() {
                functions.push(None);
                observation_functions.push(None);
                recursive_functions.push(None);
                directional_functions.push(None);
                continue;
            }
            recursive_functions.push(match table.recursive_group(owner.id()) {
                Some(_) => Some(
                    module
                        .declare_function(
                            &recursive_owner_symbol(table_id, owner.id()),
                            Linkage::Local,
                            &recursive_signature,
                        )
                        .map_err(to_backend_err)?,
                ),
                None => None,
            });
            observation_functions.push(match reused.program {
                Some(source) => observation_functions[source],
                None => declare_observation(&mut module, (table_id, owner), admitted, &signature)?,
            });
            let name = owner_symbol(table_id, owner.id());
            functions.push(match reused.primal {
                Some(source) => functions[source],
                None => Some(
                    module
                        .declare_function(&name, Linkage::Export, &signature)
                        .map_err(to_backend_err)?,
                ),
            });
            let directional_function = if let Some(source) = reused.program {
                directional_functions[source]
            } else if admitted.directional_is_native() {
                Some(
                    module
                        .declare_function(
                            &directional_owner_symbol(table_id, owner.id()),
                            Linkage::Export,
                            &signature,
                        )
                        .map_err(to_backend_err)?,
                )
            } else {
                None
            };
            directional_functions.push(directional_function);
        }
        Ok(Self {
            table_id,
            emission,
            module,
            math: MathImports::default(),
            functions,
            directional_functions,
            observation_functions,
            observation_records: table.observation_may_record(),
            recursive_functions,
            input_results: Vec::new(),
            bound_bodies: BoundBodies::new(),
            reused_forms,
        })
    }

    fn compile_all(
        &mut self,
        table: &solve::SolvePureCallTable,
        support: &[NativeOwnerSupport],
    ) -> Result<(), CompileError> {
        for (owner, admitted) in table.owners().iter().zip(support) {
            let reused = self.reused_forms[owner.id().index() as usize];
            if admitted.primal_is_native() && reused.primal.is_none() {
                self.lower_primal(table, owner)?;
            }
            if admitted.primal_is_native()
                && publishes_predicates(owner)
                && admitted.observation_is_native()
                && reused.program.is_none()
            {
                self.lower_observation(owner)?;
            }
            if admitted.directional_is_native() && reused.program.is_none() {
                self.lower_directional(table, owner)?;
            }
        }
        finalize_jit_module(&mut self.module)
    }

    fn lower_primal(
        &mut self,
        table: &solve::SolvePureCallTable,
        owner: &solve::SolvePureCallOwner,
    ) -> Result<(), CompileError> {
        match table.recursive_group(owner.id()) {
            Some(group) => self.compile_recursive_owner(owner, *group),
            None => self.compile_owner(table, owner),
        }
    }

    fn lower_directional(
        &mut self,
        table: &solve::SolvePureCallTable,
        owner: &solve::SolvePureCallOwner,
    ) -> Result<(), CompileError> {
        if table.recursive_group(owner.id()).is_some() {
            return Err(CompileError::Backend(
                "a recursive group has no native directional form".into(),
            ));
        }
        self.compile_directional_owner(owner)
    }

    /// The owner's assertion-observation form: its primal body, stopping at the
    /// first failed Error-level assertion, calling the observation form of every
    /// callee that publishes predicates.
    fn lower_observation(&mut self, owner: &solve::SolvePureCallOwner) -> Result<(), CompileError> {
        let function = self
            .observation_functions
            .get(owner.id().index() as usize)
            .copied()
            .flatten()
            .ok_or_else(|| CompileError::Backend("typed observation function is missing".into()))?;
        let functions: Vec<_> = self
            .observation_functions
            .iter()
            .zip(&self.functions)
            .map(|(observation, primal)| observation.or(*primal))
            .collect();
        let records = self.observation_records.clone();
        self.compile_program(
            TypedProgramCompilation {
                function,
                program: owner.body(),
                input_count: owner.inputs().len(),
                outputs: owner.outputs(),
                coordinate: owner.input_coordinate(),
                recursion: None,
                observation: Some(owner),
                table: None,
                trial_faults: &[],
                observation_records: &records,
            },
            &functions,
        )
    }

    fn compile_owner(
        &mut self,
        table: &solve::SolvePureCallTable,
        owner: &solve::SolvePureCallOwner,
    ) -> Result<(), CompileError> {
        let function = self
            .functions
            .get(owner.id().index() as usize)
            .copied()
            .flatten()
            .ok_or_else(|| CompileError::Backend("typed owner function is missing".into()))?;
        let functions = self.functions.clone();
        self.compile_program(
            TypedProgramCompilation {
                function,
                program: owner.body(),
                input_count: owner.inputs().len(),
                outputs: owner.outputs(),
                coordinate: owner.input_coordinate(),
                recursion: None,
                observation: None,
                table: Some(table),
                trial_faults: &table.trial_fault_codes(owner),
                observation_records: &[],
            },
            &functions,
        )
    }

    /// A group member compiles to its depth-carrying form and to the public
    /// owner function, which enters the group at depth 1.
    fn compile_recursive_owner(
        &mut self,
        owner: &solve::SolvePureCallOwner,
        group: solve::SolveRecursiveGroup,
    ) -> Result<(), CompileError> {
        let recursive = self
            .recursive_functions
            .get(owner.id().index() as usize)
            .copied()
            .flatten()
            .ok_or_else(|| CompileError::Backend("typed recursive owner is missing".into()))?;
        let functions = self.functions.clone();
        self.compile_program(
            TypedProgramCompilation {
                function: recursive,
                program: owner.body(),
                input_count: owner.inputs().len(),
                outputs: owner.outputs(),
                coordinate: owner.input_coordinate(),
                recursion: Some(group),
                observation: None,
                table: None,
                trial_faults: &[],
                observation_records: &[],
            },
            &functions,
        )?;
        if self.emission == Emission::Probe {
            return Ok(());
        }
        let public = self
            .functions
            .get(owner.id().index() as usize)
            .copied()
            .flatten()
            .ok_or_else(|| CompileError::Backend("typed owner function is missing".into()))?;
        self.compile_group_entry(public, recursive)
    }

    fn compile_group_entry(
        &mut self,
        public: FuncId,
        recursive: FuncId,
    ) -> Result<(), CompileError> {
        let pointer_type = self.module.target_config().pointer_type();
        let mut context = self.module.make_context();
        context
            .func
            .signature
            .returns
            .push(AbiParam::new(types::I8));
        context
            .func
            .signature
            .params
            .push(AbiParam::new(pointer_type));
        context
            .func
            .signature
            .params
            .push(AbiParam::new(pointer_type));
        context
            .func
            .signature
            .params
            .push(AbiParam::new(pointer_type)); // caller-owned scratch
        let mut builder_context = FunctionBuilderContext::new();
        {
            let mut builder = FunctionBuilder::new(&mut context.func, &mut builder_context);
            let entry = builder.create_block();
            builder.append_block_params_for_function_params(entry);
            builder.switch_to_block(entry);
            builder.seal_block(entry);
            let parameters = builder.block_params(entry).to_vec();
            let _frame = scratch::enter(&mut builder);
            let depth = builder.ins().iconst(types::I64, 1);
            let local = declare_far_call_in_func(&mut self.module, recursive, builder.func);
            let call = builder
                .ins()
                .call(local, &[parameters[0], parameters[1], depth, parameters[2]]);
            let status = builder.inst_results(call)[0];
            scratch::leave(&mut builder);
            builder.ins().return_(&[status]);
            scratch::finalize(builder);
        }
        self.module.queue_function(public, &mut context)?;
        self.module.clear_context(&mut context);
        Ok(())
    }

    fn compile_directional_owner(
        &mut self,
        owner: &solve::SolvePureCallOwner,
    ) -> Result<(), CompileError> {
        let directional = owner
            .directional()
            .ok_or_else(|| CompileError::Backend("typed directional owner is missing".into()))?;
        let function = self
            .directional_functions
            .get(owner.id().index() as usize)
            .copied()
            .flatten()
            .ok_or_else(|| CompileError::Backend("typed directional function is missing".into()))?;
        let functions = self.directional_functions.clone();
        self.compile_program(
            TypedProgramCompilation {
                function,
                program: directional.body(),
                input_count: directional.inputs().len(),
                outputs: directional.outputs(),
                coordinate: directional.input_coordinate(),
                recursion: None,
                observation: None,
                table: None,
                trial_faults: &[],
                observation_records: &[],
            },
            &functions,
        )
    }

    fn compile_program(
        &mut self,
        unit: TypedProgramCompilation<'_>,
        functions: &[Option<FuncId>],
    ) -> Result<(), CompileError> {
        let TypedProgramCompilation {
            function,
            program,
            input_count,
            outputs,
            coordinate,
            recursion,
            observation,
            table,
            trial_faults,
            observation_records,
        } = unit;
        let config = self.module.target_config();
        let pointer_type = config.pointer_type();
        let input_results = InputResults::for_program(coordinate, program, observation.is_some())?;
        let mut context = self.module.make_context();
        program_signature(
            &mut context.func.signature,
            pointer_type,
            recursion.is_some(),
        );
        let mut builder_context = FunctionBuilderContext::new();
        {
            let mut builder = FunctionBuilder::new(&mut context.func, &mut builder_context);
            let entry = builder.create_block();
            builder.append_block_params_for_function_params(entry);
            builder.switch_to_block(entry);
            builder.seal_block(entry);
            let parameters = builder.block_params(entry).to_vec();
            let _frame = scratch::enter(&mut builder);
            let recursive_calls = recursion.map(|group| {
                enter_group(
                    &mut builder,
                    group,
                    &self.recursive_functions,
                    parameters[2],
                )
            });
            let cache = input_results
                .as_ref()
                .map(|results| results.enter(&mut builder, config, parameters[0], parameters[1]))
                .transpose()?;
            let cells = observation_cells(observation.is_some(), outputs)?;
            let layout =
                ProgramLayout::for_call(program, (input_count, outputs.len()), observation)?;
            let tape = create_tape(&mut builder, pointer_type, layout.tape_cells)?;
            let mut lowerer = ProgramLowerer {
                scalar_values: vec![None; layout.registers.len()],
                scalar_forwarding: None,
                emission: self.emission,
                builder: &mut builder,
                module: &mut self.module,
                math: &mut self.math,
                pointer_type,
                input: parameters[0],
                output: parameters[1],
                tape,
                layout: &layout,
                outputs,
                functions,
                recursive_calls,
                flags: MemFlags::new(),
                operation: std::ptr::null(),
                observation: observation.is_some().then(|| ObservationLowering {
                    owner_output: parameters[1],
                    input_slots: input_count,
                    cells,
                    root: true,
                }),
                input_placement: None,
                output_placement: None,
                issued_fold_carry: Vec::new(),
                // Admission probes compile each owner without inlining, so a
                // declined callee declines its callers by name; the defined
                // forms of admitted owners then only inline admitted callees.
                table: table.filter(|_| observation.is_none() && self.emission == Emission::Define),
                trial_faults: if observation.is_none() {
                    trial_faults
                } else {
                    &[]
                },
                observation_records,
                inline_depth: 0,
                bound_bodies: &mut self.bound_bodies,
            };
            lowerer.initialize_observation()?;
            lowerer.bind_runtime_tensor_arguments()?;
            lowerer.lower(program)?;
            if let Some((results, cache)) = input_results.as_ref().zip(cache) {
                results.publish(&mut builder, config, cache, parameters[0], parameters[1])?;
            }
            status::succeed(&mut builder);
            scratch::finalize(builder);
        }
        if self.emission == Emission::Define {
            self.module.queue_function(function, &mut context)?;
            self.input_results.extend(input_results);
        }
        self.module.clear_context(&mut context);
        Ok(())
    }

    fn finish(
        self,
        table: &solve::SolvePureCallTable,
        support: Vec<NativeOwnerSupport>,
    ) -> Result<CompiledPureCallTable, CompileError> {
        let mut symbols = Vec::with_capacity(table.owners().len());
        let mut directional_symbols = Vec::with_capacity(table.owners().len());
        let mut observation_symbols = Vec::with_capacity(table.owners().len());
        for owner in table.owners() {
            let index = owner.id().index() as usize;
            let symbol = self.functions[index]
                .map(|function| {
                    let address = self.module.get_finalized_function(function);
                    validate_finalized_address(address, "primal", owner.id().index())?;
                    Ok(PureCallSymbol {
                        owner: owner.id(),
                        name: owner_symbol(self.table_id, owner.id()),
                        address,
                        inputs: owner.inputs().into(),
                        outputs: owner.outputs().into(),
                    })
                })
                .transpose()?;
            symbols.push(symbol);
            let directional_symbol = match (owner.directional(), self.directional_functions[index])
            {
                (Some(directional), Some(function)) => {
                    let address = self.module.get_finalized_function(function);
                    validate_finalized_address(address, "directional", owner.id().index())?;
                    Some(PureCallSymbol {
                        owner: owner.id(),
                        name: directional_owner_symbol(self.table_id, owner.id()),
                        address,
                        inputs: directional.inputs().into(),
                        outputs: directional.outputs().into(),
                    })
                }
                _ => None,
            };
            directional_symbols.push(directional_symbol);
            observation_symbols.push(
                self.observation_functions[index]
                    .map(|function| {
                        let address = self.module.get_finalized_function(function);
                        validate_finalized_address(address, "observation", owner.id().index())?;
                        Ok(PureCallSymbol {
                            owner: owner.id(),
                            name: observation_owner_symbol(self.table_id, owner.id()),
                            address,
                            inputs: owner.inputs().into(),
                            outputs: owner.outputs().into(),
                        })
                    })
                    .transpose()?,
            );
        }
        let symbol_addresses = symbols
            .iter()
            .chain(&directional_symbols)
            .chain(&observation_symbols)
            .flatten()
            .map(|symbol| (symbol.name.clone(), symbol.address as usize))
            .collect();
        let frame_reservation = table.largest_frame_reservation();
        Ok(CompiledPureCallTable {
            scratch: scratch::ScratchOwner::with_first_chunk(frame_reservation),
            frame_reservation,
            symbols: symbols.into_boxed_slice(),
            directional_symbols: directional_symbols.into_boxed_slice(),
            observation_symbols: observation_symbols.into_boxed_slice(),
            symbol_addresses: Arc::new(symbol_addresses),
            support: support.into_boxed_slice(),
            _source: table.clone(),
            _input_results: self.input_results,
            _bound_bodies: self.bound_bodies,
            _module: self.module,
        })
    }
}

fn validate_finalized_address(
    address: *const u8,
    kind: &str,
    owner: u32,
) -> Result<(), CompileError> {
    if address.is_null() {
        return Err(CompileError::Backend(format!(
            "Cranelift returned a null typed {kind} owner {owner} function"
        )));
    }
    Ok(())
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum StorageBase {
    Input,
    Output,
    Tape,
    Scalar,
}

#[derive(Clone)]
struct ValueLocation {
    base: StorageBase,
    cell: u32,
    value_type: solve::SolveValueType,
}

fn reads_fused(fused: &[Option<solve::SolveOperation>], operation: &solve::SolveOperation) -> bool {
    let mut reads = false;
    operation.visit_input_registers(|register| {
        reads |= fused.get(register.index()).is_some_and(Option::is_some);
    });
    reads
}

fn checked_cells(start: u32, count: u32, context: &str) -> Result<u32, CompileError> {
    start
        .checked_add(count)
        .ok_or_else(|| CompileError::Backend(format!("{context} overflows")))
}

fn create_tape(
    builder: &mut FunctionBuilder<'_>,
    pointer_type: Type,
    cells: u32,
) -> Result<Value, CompileError> {
    let bytes = cells
        .max(1)
        .checked_mul(CELL_BYTES as u32)
        .ok_or_else(|| CompileError::Backend("typed native tape size overflows".into()))?;
    let slot = scratch::create_slot(builder, bytes)?;
    Ok(scratch::stack_addr(builder, pointer_type, slot, 0))
}

fn cell_offset(cell: u32, context: &str) -> Result<i32, CompileError> {
    i32::try_from(
        (cell as usize)
            .checked_mul(CELL_BYTES)
            .ok_or_else(|| CompileError::Backend(format!("{context} offset overflows")))?,
    )
    .map_err(|_| CompileError::Backend(format!("{context} offset exceeds i32")))
}

fn cell_pointer(
    builder: &mut FunctionBuilder<'_>,
    base: Value,
    cell: u32,
    context: &str,
) -> Result<Value, CompileError> {
    let bytes = i64::from(cell)
        .checked_mul(CELL_BYTES as i64)
        .ok_or_else(|| CompileError::Backend(format!("{context} pointer overflows")))?;
    Ok(builder.ins().iadd_imm(base, bytes))
}

struct ProgramLowerer<'a, 'b> {
    scalar_values: Vec<Option<Value>>,
    scalar_forwarding: Option<scalar_forwarding::ScalarForwarding>,
    emission: Emission,
    builder: &'a mut FunctionBuilder<'b>,
    module: &'a mut JITModule,
    math: &'a mut MathImports,
    pointer_type: Type,
    input: Value,
    output: Value,
    tape: Value,
    layout: &'a ProgramLayout,
    /// The owner form's declared outputs, which fix each assertion's level.
    outputs: &'a [solve::SolvePureCallOutput],
    functions: &'a [Option<FuncId>],
    recursive_calls: Option<RecursiveCalls<'a>>,
    flags: MemFlags,
    /// Present when lowering the assertion-observation form of an owner.
    observation: Option<ObservationLowering>,
    operation: *const solve::SolveSpannedOperation,
    /// The table whose owners a call may be lowered inline from.
    table: Option<&'a solve::SolvePureCallTable>,
    /// The trial-fault code of each predicate output of the owner being
    /// lowered, when this is a value form; empty otherwise.
    trial_faults: &'a [Option<u64>],
    /// Which owners' observation forms can record; see [`TypedProgramCompilation`].
    observation_records: &'a [bool],
    /// Calls lowered inline around this program.
    inline_depth: u32,
    bound_bodies: &'a mut BoundBodies,
    /// Input slots placed on enclosing cells instead of `input` (see
    /// [`placement`]).
    input_placement: Option<Vec<placement::PlacedSlot>>,
    /// Output slots placed on enclosing cells instead of `output`.
    output_placement: Option<Vec<placement::PlacedSlot>>,
    /// For the fold being lowered: the carried outputs the issued print plan
    /// edits in place, with the transition registers that keep each carry's
    /// storage ([`solve::SolvePrintPlan::fold_carry_registers`]).
    issued_fold_carry: Vec<(usize, Vec<usize>)>,
}

impl ProgramLowerer<'_, '_> {
    fn lower(&mut self, program: &solve::TypedProgram) -> Result<(), CompileError> {
        let source = crate::expansion::program(program, self.table);
        let boolean_calls = if self.table.is_some() && self.inline_depth < 3 {
            program.literal_boolean_call_inputs()
        } else {
            std::collections::BTreeMap::new()
        };
        for (ordinal, operation) in program.operations().iter().enumerate() {
            self.operation = operation as *const _;
            let bindings = boolean_calls.get(&ordinal).map_or(&[][..], Vec::as_slice);
            self.lower_recorded(operation, (source, ordinal), program, bindings)?;
        }
        Ok(())
    }

    // SPEC_0021: exhaustive dispatch over the closed typed operation vocabulary.
    // SPEC_0021: Exception - cohesive exhaustive flow stays contiguous so ordering remains auditable.
    #[allow(clippy::too_many_lines)]
    fn lower_operation(
        &mut self,
        operation: &solve::SolveOperation,
        bindings: &[solve::SolveBooleanInput],
    ) -> Result<(), CompileError> {
        let mut destination = None;
        operation.visit_output_registers(|register| destination = Some(register));
        if let Some(destination) = destination
            && self
                .layout
                .fused
                .get(destination.index())
                .is_some_and(Option::is_some)
        {
            // Evaluated per element by the operation that reads it.
            crate::expansion::path("deferred-fusion");
            return Ok(());
        }
        if let Some(destination) = destination
            && !matches!(
                operation,
                solve::SolveOperation::Reduce { .. } | solve::SolveOperation::MatrixMultiply { .. }
            )
            && (reads_fused(&self.layout.fused, operation)
                || (self.register(destination)?.value_type.scalar_count() >= 4
                    && self.vectorizes(operation)?))
        {
            crate::expansion::path("fused-consumer");
            return self.lower_fused(operation, destination);
        }
        match operation {
            solve::SolveOperation::CheckFinite { operand, .. } => self.lower_finite(*operand),
            solve::SolveOperation::AssignedState { operation } => {
                self.lower_assigned_state(operation)
            }
            solve::SolveOperation::AssignedConditional { program } => {
                self.lower_assigned_conditional(program)
            }
            solve::SolveOperation::CheckAssertion {
                predicate_output,
                condition,
                captures,
                destinations,
                message,
                ..
            } => self.lower_assertion(
                (*predicate_output, *condition),
                (captures, destinations),
                message,
            ),
            solve::SolveOperation::Constant { destination, value } => {
                self.lower_constant(*destination, value)
            }
            solve::SolveOperation::Load { destination, slot } => {
                let source = self.slot(*slot)?.clone();
                let destination = self.register(*destination)?.clone();
                self.copy(&source, &destination)
            }
            solve::SolveOperation::Store { slot, .. }
                if self
                    .observation
                    .as_ref()
                    .is_some_and(|observation| observation.publishes_slot(*slot)) =>
            {
                Ok(())
            }
            solve::SolveOperation::Store { slot, source } => {
                let source = self.register(*source)?.clone();
                let destination = self.slot(*slot)?.clone();
                self.copy(&source, &destination)
            }
            solve::SolveOperation::Unary {
                destination,
                operator,
                operand,
            } => self.lower_unary(*destination, *operator, *operand),
            solve::SolveOperation::Binary {
                destination,
                operator,
                lhs,
                rhs,
            } => self.lower_binary(*destination, *operator, *lhs, *rhs),
            solve::SolveOperation::Compare {
                destination,
                operator,
                lhs,
                rhs,
            } => self.lower_compare(*destination, *operator, *lhs, *rhs),
            solve::SolveOperation::Convert {
                destination,
                operator,
                operand,
            } => self.lower_convert(*destination, *operator, *operand),
            solve::SolveOperation::Select {
                destination,
                condition,
                if_true,
                if_false,
            } => self.lower_select(*destination, *condition, *if_true, *if_false),
            solve::SolveOperation::Conditional {
                condition,
                captures,
                destinations,
                if_true,
                else_ifs,
                otherwise,
            } => self.lower_conditional(
                *condition,
                captures,
                destinations,
                (if_true, else_ifs, otherwise),
            ),
            solve::SolveOperation::Map {
                domain,
                captures,
                destination,
                body,
            } => self.lower_map(domain, captures, *destination, body),
            solve::SolveOperation::Fold {
                domain,
                initial,
                captures,
                state_captures,
                destinations,
                transition,
                continuation,
            } => self.lower_fold(
                domain,
                initial,
                captures,
                state_captures,
                destinations,
                (transition, continuation.as_deref()),
            ),
            solve::SolveOperation::MatrixMultiply {
                destination,
                lhs,
                rhs,
            } => self.lower_matrix_multiply(*destination, *lhs, *rhs),
            solve::SolveOperation::LinearSolve {
                destination,
                matrix,
                rhs,
            } => self.lower_linear_solve(*destination, *matrix, *rhs),
            solve::SolveOperation::Native {
                body,
                operands,
                destinations,
            } => self.lower_native(*body, operands, destinations),
            solve::SolveOperation::RuntimeTensor { tensor } => self.lower_runtime_tensor(tensor),
            solve::SolveOperation::Scale {
                destination,
                aggregate,
                scalar,
            } => self.lower_scale(*destination, *aggregate, *scalar),
            solve::SolveOperation::BroadcastBinary {
                destination,
                operator,
                aggregate,
                scalar,
                scalar_on_lhs,
            } => self.lower_broadcast_binary(
                *destination,
                *operator,
                *aggregate,
                *scalar,
                *scalar_on_lhs,
            ),
            solve::SolveOperation::Transpose {
                destination,
                operand,
            } => self.lower_transpose(*destination, *operand),
            solve::SolveOperation::Cross {
                destination,
                lhs,
                rhs,
            } => self.lower_cross(*destination, *lhs, *rhs),
            solve::SolveOperation::Reduce {
                destination,
                operator,
                operand,
            } => self.lower_reduce(*destination, *operator, *operand),
            solve::SolveOperation::Identity { destination } => self.lower_identity(*destination),
            solve::SolveOperation::Diagonal {
                destination,
                operand,
            } => self.lower_diagonal(*destination, *operand),
            solve::SolveOperation::Concatenate {
                destination,
                axis,
                operands,
            } => self.lower_concatenate(*destination, *axis, operands),
            solve::SolveOperation::Fill { destination, value } => {
                self.lower_fill(*destination, *value)
            }
            solve::SolveOperation::ConstructAggregate {
                destination,
                elements,
            } => self.lower_construct_aggregate(*destination, elements),
            solve::SolveOperation::ProjectElement {
                destination,
                aggregate,
                indices,
            } => self.lower_project_element(*destination, *aggregate, indices),
            solve::SolveOperation::ProjectElementDynamic {
                destination,
                aggregate,
                indices,
            } => self.lower_project_element_dynamic(*destination, *aggregate, indices),
            solve::SolveOperation::ProjectSlice {
                destination,
                aggregate,
                origin,
            } => self.lower_project_slice(*destination, *aggregate, origin),
            solve::SolveOperation::ProjectView {
                destination,
                aggregate,
                axes,
            } => self.lower_project_view(*destination, *aggregate, axes),
            solve::SolveOperation::SelectElement {
                destination,
                aggregate,
                indices,
                out_of_range,
            } => self.lower_select_element(*destination, *aggregate, indices, *out_of_range),
            solve::SolveOperation::UpdateElement {
                destination,
                aggregate,
                value,
                indices,
            } => self.lower_update_element(*destination, *aggregate, *value, indices),
            solve::SolveOperation::UpdateSlice {
                destination,
                aggregate,
                value,
                origin,
            } => self.lower_update_slice(*destination, *aggregate, *value, origin),
            solve::SolveOperation::UpdateView {
                destination,
                aggregate,
                value,
                axes,
            } => self.lower_update_view(*destination, *aggregate, *value, axes),
            solve::SolveOperation::Call {
                owner,
                arguments,
                destinations,
                assertion_forwarding,
                state_arguments,
                state_destinations,
                runtime_arguments,
                runtime_destinations,
            } => {
                if !runtime_arguments.is_empty() || !runtime_destinations.is_empty() {
                    return self.lower_runtime_tensor_call(
                        *owner,
                        (arguments, runtime_arguments),
                        (destinations, runtime_destinations),
                        assertion_forwarding,
                    );
                }
                // A call carrying assigned states (#686) packs them beside its
                // values; it is never inlined, so no state is dropped.
                if state_arguments.is_empty() && state_destinations.is_empty() {
                    self.lower_call(
                        *owner,
                        arguments,
                        destinations,
                        assertion_forwarding,
                        bindings,
                    )
                } else {
                    self.lower_call_with_states(
                        *owner,
                        (arguments, state_arguments),
                        (destinations, state_destinations),
                        assertion_forwarding,
                    )
                }
            }
        }
    }

    fn slot(&self, slot: solve::SolveSlotId) -> Result<&ValueLocation, CompileError> {
        self.layout
            .slots
            .get(slot.index())
            .ok_or_else(|| CompileError::Backend("typed slot layout is missing".into()))
    }

    fn register(&self, register: solve::SolveRegisterId) -> Result<&ValueLocation, CompileError> {
        self.layout
            .registers
            .get(register.index())
            .ok_or_else(|| CompileError::Backend("typed register layout is missing".into()))
    }

    fn base(&self, location: &ValueLocation) -> Result<Value, CompileError> {
        let (placed, base) = match location.base {
            StorageBase::Input => (self.input_placement.as_deref(), self.input),
            StorageBase::Output => (self.output_placement.as_deref(), self.output),
            StorageBase::Tape => return Ok(self.tape),
            StorageBase::Scalar => {
                return Err(CompileError::Backend(
                    "issued scalar home has no memory base".into(),
                ));
            }
        };
        Ok(placed
            .and_then(|slots| placement::placed_slot(slots, location.cell))
            .map_or(base, |slot| slot.adjusted))
    }

    fn lower_constant(
        &mut self,
        destination: solve::SolveRegisterId,
        value: &solve::SolveValue,
    ) -> Result<(), CompileError> {
        let destination = self.register(destination)?.clone();
        let scalar = self.scalar_constant(value);
        let zero = self.builder.ins().iconst(types::I64, 0);
        self.store_scalar(&destination, zero, scalar)
    }

    pub(super) fn scalar_constant(&mut self, value: &solve::SolveValue) -> Value {
        match value.kind() {
            solve::SolveValueKind::Real32(bits) => {
                self.builder.ins().f32const(f32::from_bits(bits))
            }
            solve::SolveValueKind::Real64(bits) => {
                self.builder.ins().f64const(f64::from_bits(bits))
            }
            solve::SolveValueKind::Integer(value) => self.builder.ins().iconst(types::I64, value),
            solve::SolveValueKind::Boolean(value) => {
                self.builder.ins().iconst(types::I64, i64::from(value))
            }
        }
    }

    fn lower_finite(&mut self, operand: solve::SolveRegisterId) -> Result<(), CompileError> {
        let operand = self.register(operand)?.clone();
        self.for_each_element(operand.value_type.scalar_count(), |this, index| {
            let value = this.load_scalar(&operand, index)?;
            // Finite exactly when value-value compares equal to zero; NaN and
            // either infinity fail. No fast-math assumptions are introduced.
            let difference = this.builder.ins().fsub(value, value);
            let zero = match operand.value_type.element_type() {
                solve::SolveScalarType::Real {
                    format: solve::SolveRealFormat::Binary32,
                    ..
                } => this.builder.ins().f32const(0.0),
                _ => this.builder.ins().f64const(0.0),
            };
            let finite = this.builder.ins().fcmp(FloatCC::Equal, difference, zero);
            super::native_fault::checked_finite(
                this.module,
                this.builder,
                finite,
                index,
                this.operation,
            )
        })
    }

    fn lower_unary(
        &mut self,
        destination: solve::SolveRegisterId,
        operator: solve::SolveUnaryOperator,
        operand: solve::SolveRegisterId,
    ) -> Result<(), CompileError> {
        let destination = self.register(destination)?.clone();
        let operand = self.register(operand)?.clone();
        self.for_each_element(destination.value_type.scalar_count(), |this, index| {
            let value = this.load_scalar(&operand, index)?;
            let result = this.unary_element(operator, operand.value_type.element_type(), value)?;
            this.store_scalar(&destination, index, result)
        })
    }

    fn lower_binary(
        &mut self,
        destination: solve::SolveRegisterId,
        operator: solve::SolveBinaryOperator,
        lhs: solve::SolveRegisterId,
        rhs: solve::SolveRegisterId,
    ) -> Result<(), CompileError> {
        let destination = self.register(destination)?.clone();
        let lhs = self.register(lhs)?.clone();
        let rhs = self.register(rhs)?.clone();
        self.for_each_element(destination.value_type.scalar_count(), |this, index| {
            let lhs_value = this.load_scalar(&lhs, index)?;
            let rhs_value = this.load_scalar(&rhs, index)?;
            let result = this.binary_element(
                operator,
                destination.value_type.element_type(),
                lhs_value,
                rhs_value,
            )?;
            this.store_scalar(&destination, index, result)
        })
    }

    fn lower_compare(
        &mut self,
        destination: solve::SolveRegisterId,
        operator: solve::SolveCompareOperator,
        lhs: solve::SolveRegisterId,
        rhs: solve::SolveRegisterId,
    ) -> Result<(), CompileError> {
        let destination = self.register(destination)?.clone();
        let lhs = self.register(lhs)?.clone();
        let rhs = self.register(rhs)?.clone();
        self.for_each_element(destination.value_type.scalar_count(), |this, index| {
            let lhs_value = this.load_scalar(&lhs, index)?;
            let rhs_value = this.load_scalar(&rhs, index)?;
            let condition = this.compare_element(
                operator,
                lhs.value_type.element_type(),
                lhs_value,
                rhs_value,
            );
            let result = this.builder.ins().uextend(types::I64, condition);
            this.store_scalar(&destination, index, result)
        })
    }

    fn lower_convert(
        &mut self,
        destination: solve::SolveRegisterId,
        operator: solve::SolveConversionOperator,
        operand: solve::SolveRegisterId,
    ) -> Result<(), CompileError> {
        let destination = self.register(destination)?.clone();
        let operand = self.register(operand)?.clone();
        self.for_each_element(destination.value_type.scalar_count(), |this, index| {
            let value = this.load_scalar(&operand, index)?;
            let result = this.convert_element(
                operator,
                operand.value_type.element_type(),
                &destination.value_type,
                value,
            )?;
            this.store_scalar(&destination, index, result)
        })
    }

    fn lower_select(
        &mut self,
        destination: solve::SolveRegisterId,
        condition: solve::SolveRegisterId,
        if_true: solve::SolveRegisterId,
        if_false: solve::SolveRegisterId,
    ) -> Result<(), CompileError> {
        let destination = self.register(destination)?.clone();
        let condition = self.register(condition)?.clone();
        let if_true = self.register(if_true)?.clone();
        let if_false = self.register(if_false)?.clone();
        let zero = self.builder.ins().iconst(types::I64, 0);
        let condition = self.load_scalar(&condition, zero)?;
        let condition = self.builder.ins().icmp_imm(IntCC::NotEqual, condition, 0);
        self.for_each_element(destination.value_type.scalar_count(), |this, index| {
            let when_true = this.load_scalar(&if_true, index)?;
            let when_false = this.load_scalar(&if_false, index)?;
            let selected = this.builder.ins().select(condition, when_true, when_false);
            this.store_scalar(&destination, index, selected)
        })
    }

    fn lower_call(
        &mut self,
        owner: solve::SolvePureCallOwnerId,
        arguments: &[solve::SolveRegisterId],
        destinations: &[solve::SolveRegisterId],
        forwarding: &[solve::SolveAssertionForwarding],
        bindings: &[solve::SolveBooleanInput],
    ) -> Result<(), CompileError> {
        if let Some(table) = self.table
            && self.observation.is_none()
            && forwarding.is_empty()
            && self.inline_depth < 3
            && self.recursive_calls.is_none()
            && let Some(callee) = inline_call::inline_callee(table, owner, arguments, destinations)
        {
            return self.lower_inline_call(callee, arguments, destinations, bindings);
        }
        let output_cells = self.register_cell_count(destinations, "nested typed output")?;
        let output = create_tape(self.builder, self.pointer_type, output_cells)?;
        if self.observation.is_some() {
            self.observe_call(owner, arguments, destinations, forwarding, output)?;
        } else {
            self.call_owner_into(owner, arguments, output)?;
        }
        self.unpack_registers(output, destinations)
    }

    fn call_owner_into(
        &mut self,
        owner: solve::SolvePureCallOwnerId,
        arguments: &[solve::SolveRegisterId],
        output: Value,
    ) -> Result<(), CompileError> {
        let status = self.emit_owner_call(owner, arguments, output)?;
        status::propagate(self.builder, status);
        Ok(())
    }

    /// Call `owner` and return its status, unexamined.
    pub(super) fn emit_owner_call(
        &mut self,
        owner: solve::SolvePureCallOwnerId,
        arguments: &[solve::SolveRegisterId],
        output: Value,
    ) -> Result<Value, CompileError> {
        let input = self.packed_tape(arguments, "nested typed input")?;
        let width = self.register_cell_count(arguments, "native child invocation")?;
        self.emit_owner_call_on(owner, input, width, output)
    }

    /// Call `owner` on an already packed input tape of which the first
    /// `width` cells are its value arguments, and return its status.
    pub(super) fn emit_owner_call_on(
        &mut self,
        owner: solve::SolvePureCallOwnerId,
        input: Value,
        width: u32,
        output: Value,
    ) -> Result<Value, CompileError> {
        let observed = self.observes_call(owner);
        if observed {
            self.carrier_event(
                super::observation_carrier::CALL_ENTER,
                input,
                width as usize,
                None,
            )?;
        }
        let call = match self
            .recursive_calls
            .filter(|calls| calls.group.contains(owner))
        {
            Some(calls) => {
                let function = calls
                    .functions
                    .get(owner.index() as usize)
                    .copied()
                    .flatten()
                    .ok_or_else(|| {
                        CompileError::Backend("recursive typed call owner is missing".into())
                    })?;
                let local = declare_far_call_in_func(self.module, function, self.builder.func);
                let depth = self.builder.ins().iadd_imm(calls.depth, 1);
                {
                    let arena = scratch::parameter(self.builder);
                    self.builder
                        .ins()
                        .call(local, &[input, output, depth, arena])
                }
            }
            None => {
                let function = self
                    .functions
                    .get(owner.index() as usize)
                    .copied()
                    .flatten()
                    .ok_or_else(|| {
                        CompileError::Backend("nested typed call owner is missing".into())
                    })?;
                let local = declare_far_call_in_func(self.module, function, self.builder.func);
                {
                    let arena = scratch::parameter(self.builder);
                    self.builder.ins().call(local, &[input, output, arena])
                }
            }
        };
        let status = self.builder.inst_results(call)[0];
        if observed {
            self.carrier_event(super::observation_carrier::CALL_EXIT, input, 0, None)?;
        }
        Ok(status)
    }

    fn copy(
        &mut self,
        source: &ValueLocation,
        destination: &ValueLocation,
    ) -> Result<(), CompileError> {
        if source.base == StorageBase::Scalar || destination.base == StorageBase::Scalar {
            if source.value_type != destination.value_type || source.value_type.scalar_count() != 1
            {
                return Err(CompileError::Backend(
                    "issued scalar copy type mismatch".into(),
                ));
            }
            let zero = self.builder.ins().iconst(types::I64, 0);
            let value = self.load_scalar(source, zero)?;
            return self.store_scalar(destination, zero, value);
        }
        // A placed region can hold a source and its destination on the same
        // cells under different bases; copying them onto themselves is a no-op.
        if source.value_type == destination.value_type
            && self.physical(source)? == self.physical(destination)?
        {
            crate::expansion::moved(
                0,
                "physical-alias",
                std::ptr::from_ref(&*self.builder.func) as usize,
            );
            return Ok(());
        }
        self.copy_between_bases(
            source,
            destination,
            self.base(source)?,
            self.base(destination)?,
        )
    }

    fn copy_between_bases(
        &mut self,
        source: &ValueLocation,
        destination: &ValueLocation,
        source_base: Value,
        destination_base: Value,
    ) -> Result<(), CompileError> {
        if source.value_type != destination.value_type {
            return Err(CompileError::Backend(
                "typed native copy type mismatch".into(),
            ));
        }
        if source.base == destination.base
            && source.cell == destination.cell
            && source_base == destination_base
        {
            return Ok(());
        }
        let count = source.value_type.scalar_count();
        crate::expansion::moved(
            u64::from(count),
            if count > 16 { "memmove" } else { "static-copy" },
            std::ptr::from_ref(&*self.builder.func) as usize,
        );
        if count > 16 {
            // Cells are 64-bit whatever the element type, so a value is one
            // contiguous byte range; a block move beats the scalar loop.
            let source_address = cell_pointer(self.builder, source_base, source.cell, "copy")?;
            let destination_address =
                cell_pointer(self.builder, destination_base, destination.cell, "copy")?;
            let bytes = self
                .builder
                .ins()
                .iconst(self.pointer_type, i64::from(count) * CELL_BYTES as i64);
            let config = self.module.target_config();
            self.builder
                .call_memmove(config, destination_address, source_address, bytes);
            return Ok(());
        }
        self.for_each_element(source.value_type.scalar_count(), |this, index| {
            let value = this.load_scalar_from(source, source_base, index)?;
            this.store_scalar_to(destination, destination_base, index, value)
        })
    }

    fn for_each_element(
        &mut self,
        count: u32,
        mut body: impl FnMut(&mut Self, Value) -> Result<(), CompileError>,
    ) -> Result<(), CompileError> {
        if count <= 16 {
            for index in 0..count {
                let index = self.builder.ins().iconst(types::I64, i64::from(index));
                body(self, index)?;
            }
            return Ok(());
        }
        let header = self.builder.create_block();
        let loop_body = self.builder.create_block();
        let exit = self.builder.create_block();
        self.builder.append_block_param(header, types::I64);
        let zero = self.builder.ins().iconst(types::I64, 0);
        self.builder.ins().jump(header, &[zero.into()]);
        self.builder.switch_to_block(header);
        let index = self.builder.block_params(header)[0];
        let in_range =
            self.builder
                .ins()
                .icmp_imm(IntCC::UnsignedLessThan, index, i64::from(count));
        self.builder.ins().brif(in_range, loop_body, &[], exit, &[]);
        self.builder.switch_to_block(loop_body);
        let loop_scope = crate::expansion::loop_scope(
            u64::from(count),
            std::ptr::from_ref(&*self.builder.func) as usize,
        );
        body(self, index)?;
        drop(loop_scope);
        let next = self.builder.ins().iadd_imm(index, 1);
        self.builder.ins().jump(header, &[next.into()]);
        self.builder.seal_block(loop_body);
        self.builder.seal_block(header);
        self.builder.switch_to_block(exit);
        self.builder.seal_block(exit);
        Ok(())
    }

    fn load_scalar(
        &mut self,
        location: &ValueLocation,
        index: Value,
    ) -> Result<Value, CompileError> {
        if location.base == StorageBase::Scalar {
            return self
                .scalar_values
                .get(location.cell as usize)
                .copied()
                .flatten()
                .ok_or_else(|| {
                    CompileError::Backend("issued scalar read has no dominating definition".into())
                });
        }
        self.load_scalar_from(location, self.base(location)?, index)
    }

    fn load_scalar_from(
        &mut self,
        location: &ValueLocation,
        base: Value,
        index: Value,
    ) -> Result<Value, CompileError> {
        if location.base == StorageBase::Scalar {
            return Err(CompileError::Backend(
                "issued scalar home cannot be loaded through a memory base".into(),
            ));
        }
        if location.base == StorageBase::Tape
            && base == self.tape
            && let Some(value) = self
                .scalar_forwarding
                .as_ref()
                .and_then(|cache| cache.get(location.cell))
        {
            return Ok(value);
        }
        let address = self.cell_address(base, location.cell, index);
        Ok(self.builder.ins().load(
            scalar_cranelift_type(location.value_type.element_type()),
            self.flags,
            address,
            0,
        ))
    }

    fn store_scalar(
        &mut self,
        location: &ValueLocation,
        index: Value,
        value: Value,
    ) -> Result<(), CompileError> {
        if location.base == StorageBase::Scalar {
            let slot = self
                .scalar_values
                .get_mut(location.cell as usize)
                .ok_or_else(|| CompileError::Backend("issued scalar ordinal is missing".into()))?;
            *slot = Some(value);
            return Ok(());
        }
        self.store_scalar_to(location, self.base(location)?, index, value)
    }

    fn store_scalar_to(
        &mut self,
        location: &ValueLocation,
        base: Value,
        index: Value,
        value: Value,
    ) -> Result<(), CompileError> {
        if location.base == StorageBase::Scalar {
            return Err(CompileError::Backend(
                "issued scalar home cannot be stored through a memory base".into(),
            ));
        }
        let address = self.cell_address(base, location.cell, index);
        self.builder.ins().store(self.flags, value, address, 0);
        if location.base == StorageBase::Tape
            && base == self.tape
            && let Some(cache) = self.scalar_forwarding.as_mut()
        {
            cache.put(location.cell, value);
        }
        Ok(())
    }

    fn cell_address(&mut self, base: Value, start: u32, index: Value) -> Value {
        let index = self.builder.ins().iadd_imm(index, i64::from(start));
        let bytes = self.builder.ins().imul_imm(index, CELL_BYTES as i64);
        self.builder.ins().iadd(base, bytes)
    }
}

fn is_binary64(scalar: solve::SolveScalarType) -> bool {
    matches!(
        scalar,
        solve::SolveScalarType::Real {
            format: solve::SolveRealFormat::Binary64,
            ..
        }
    )
}

fn scalar_cranelift_type(scalar: solve::SolveScalarType) -> Type {
    match scalar {
        solve::SolveScalarType::Real {
            format: solve::SolveRealFormat::Binary32,
            ..
        } => types::F32,
        solve::SolveScalarType::Real {
            format: solve::SolveRealFormat::Binary64,
            ..
        } => types::F64,
        solve::SolveScalarType::Integer(_) | solve::SolveScalarType::Boolean => types::I64,
    }
}

fn promote_real(
    builder: &mut FunctionBuilder<'_>,
    format: solve::SolveRealFormat,
    value: Value,
) -> Value {
    match format {
        solve::SolveRealFormat::Binary32 => builder.ins().fpromote(types::F64, value),
        solve::SolveRealFormat::Binary64 => value,
    }
}

fn demote_real(
    builder: &mut FunctionBuilder<'_>,
    format: solve::SolveRealFormat,
    value: Value,
) -> Value {
    match format {
        solve::SolveRealFormat::Binary32 => builder.ins().fdemote(types::F32, value),
        solve::SolveRealFormat::Binary64 => value,
    }
}

fn promote_conversion_source(
    builder: &mut FunctionBuilder<'_>,
    source: solve::SolveScalarType,
    value: Value,
) -> Result<Value, CompileError> {
    match source {
        solve::SolveScalarType::Real { format, .. } => Ok(promote_real(builder, format, value)),
        _ => Err(CompileError::Backend(
            "invalid Real-to-Integer source".into(),
        )),
    }
}

/// Bound the depth of a SOLVE-C62 group member form on entry, and name the
/// calls it makes to its own group.
fn enter_group<'a>(
    builder: &mut FunctionBuilder<'_>,
    group: solve::SolveRecursiveGroup,
    functions: &'a [Option<FuncId>],
    depth: Value,
) -> RecursiveCalls<'a> {
    let within = builder.ins().icmp_imm(
        IntCC::SignedLessThanOrEqual,
        depth,
        i64::from(group.depth_limit()),
    );
    status::require_recursion_depth(builder, within);
    RecursiveCalls {
        group,
        functions,
        depth,
    }
}

fn program_signature(
    signature: &mut cranelift_codegen::ir::Signature,
    pointer_type: cranelift_codegen::ir::Type,
    recursive: bool,
) {
    signature.returns.push(AbiParam::new(types::I8));
    signature.params.push(AbiParam::new(pointer_type));
    signature.params.push(AbiParam::new(pointer_type));
    if recursive {
        signature.params.push(AbiParam::new(types::I64));
    }
    signature.params.push(AbiParam::new(pointer_type)); // caller-owned scratch
}
