//! Initialize a private checked tensor from immutable module data.

use cranelift_codegen::ir::{GlobalValueData, InstBuilder};
use cranelift_module::{DataDescription, Module};
use rumoca_ir_solve as solve;

use super::{CELL_BYTES, CompileError, ProgramLowerer, cell_pointer, runtime_tensor};

impl ProgramLowerer<'_, '_> {
    pub(super) fn lower_literal_table(
        &mut self,
        destination: solve::SolveRegisterId,
        initialization: solve::SolveLiteralInitialization<'_>,
    ) -> Result<(), CompileError> {
        let solve::SolveLiteralInitialization::Copy(cells) = initialization else {
            crate::expansion::path("literal-table-operand");
            return Ok(());
        };
        let target = self.register(destination)?;
        let count = target.value_type.scalar_count();
        if cells.len() != count as usize {
            return Err(CompileError::Backend(
                "typed literal table width differs".into(),
            ));
        }
        let base = self.base(target)?;
        let offset = target.cell;
        let destination = cell_pointer(self.builder, base, offset, "literal table")?;
        let source = self.literal_data(cells)?;
        let bytes = self
            .builder
            .ins()
            .iconst(self.pointer_type, i64::from(count) * CELL_BYTES as i64);
        self.builder
            .call_memcpy(self.module.target_config(), destination, source, bytes);
        crate::expansion::path("literal-table");
        crate::expansion::moved(
            u64::from(count),
            "literal-table",
            std::ptr::from_ref(&*self.builder.func) as usize,
        );
        Ok(())
    }

    /// The module owns both code and bytes. Keep the data relocation independent
    /// of the distance between the two arenas, as for native function imports.
    fn literal_data(
        &mut self,
        cells: &[solve::SolveValueKind],
    ) -> Result<cranelift_codegen::ir::Value, CompileError> {
        let backend =
            |error: cranelift_module::ModuleError| CompileError::Backend(error.to_string());
        let id = self
            .module
            .declare_anonymous_data(false, false)
            .map_err(backend)?;
        let mut data = DataDescription::new();
        data.set_align(CELL_BYTES as u64);
        data.define(
            cells
                .iter()
                .flat_map(|&cell| runtime_tensor::element_to_cell(cell).to_ne_bytes())
                .collect(),
        );
        self.module.define_data(id, &data).map_err(backend)?;
        let global = self.module.declare_data_in_func(id, self.builder.func);
        if let GlobalValueData::Symbol { colocated, .. } =
            &mut self.builder.func.global_values[global]
        {
            *colocated = false;
        }
        Ok(self.builder.ins().global_value(self.pointer_type, global))
    }
}
