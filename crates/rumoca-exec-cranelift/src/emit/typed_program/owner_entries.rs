//! Owner functions that enter a body compiled separately: a recursive group's
//! member at depth 1, and a value body that several owners record trial
//! faults from. [`super::shared_forms`] says which owners those are and why
//! each keeps an entry of its own.

use super::symbols::recording_body_symbol;
use super::*;

impl TableCompiler {
    /// The value body `source` and its invocations enter, compiled on first
    /// use. It takes the owner's part of a trial-fault code before the scratch.
    fn recording_body(
        &mut self,
        table: &solve::SolvePureCallTable,
        source: usize,
    ) -> Result<FuncId, CompileError> {
        if let Some(function) = self.recording_bodies[source] {
            return Ok(function);
        }
        let owner = &table.owners()[source];
        let mut signature = self.module.make_signature();
        program_signature(
            &mut signature,
            self.module.target_config().pointer_type(),
            true,
        );
        let function = self
            .module
            .declare_function(
                &recording_body_symbol(self.table_id, owner.id()),
                Linkage::Local,
                &signature,
            )
            .map_err(to_backend_err)?;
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
                trial_faults: &table.trial_fault_check_parts(owner),
                shared_recording_body: true,
                observation_records: &[],
            },
            &functions,
        )?;
        self.recording_bodies[source] = Some(function);
        Ok(function)
    }

    /// `owner`'s value form where several owners record faults from one body:
    /// it keeps the owner's last result and enters the body for `owner`.
    pub(super) fn compile_recording_entry(
        &mut self,
        table: &solve::SolvePureCallTable,
        owner: &solve::SolvePureCallOwner,
        source: usize,
    ) -> Result<(), CompileError> {
        let body = self.recording_body(table, source)?;
        let function = self
            .functions
            .get(owner.id().index() as usize)
            .copied()
            .flatten()
            .ok_or_else(|| CompileError::Backend("typed owner function is missing".into()))?;
        let config = self.module.target_config();
        let results = InputResults::for_program(owner.input_coordinate(), owner.body(), false)?;
        let mut context = self.module.make_context();
        program_signature(&mut context.func.signature, config.pointer_type(), false);
        let mut builder_context = FunctionBuilderContext::new();
        {
            let mut builder = FunctionBuilder::new(&mut context.func, &mut builder_context);
            let entry = builder.create_block();
            builder.append_block_params_for_function_params(entry);
            builder.switch_to_block(entry);
            builder.seal_block(entry);
            let parameters = builder.block_params(entry).to_vec();
            let _frame = scratch::enter(&mut builder);
            let cache = results
                .as_ref()
                .map(|results| results.enter(&mut builder, config, parameters[0], parameters[1]))
                .transpose()?;
            let owner_part = solve::SolveTrialFaultCode::owner_part(owner.id());
            let owner_part = builder.ins().iconst(types::I64, owner_part as i64);
            let local = declare_far_call_in_func(&mut self.module, body, builder.func);
            let call = builder.ins().call(
                local,
                &[parameters[0], parameters[1], owner_part, parameters[2]],
            );
            let returned = builder.inst_results(call)[0];
            status::propagate(&mut builder, returned);
            if let Some((results, cache)) = results.as_ref().zip(cache) {
                results.publish(&mut builder, config, cache, parameters[0], parameters[1])?;
            }
            status::succeed(&mut builder);
            scratch::finalize(builder);
        }
        self.module.queue_function(function, &mut context)?;
        self.input_results.extend(results);
        self.module.clear_context(&mut context);
        Ok(())
    }

    /// The public function of a group member: it enters the group at depth 1.
    pub(super) fn compile_group_entry(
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
}
