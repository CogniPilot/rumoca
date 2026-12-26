//! Typed copies between issued cells, including aggregate segments and region frames.

use super::{
    CELL_BYTES, CompileError, ProgramLowerer, StorageBase, ValueLocation, cell_pointer,
    scalar_cranelift_type,
};
use cranelift_codegen::ir::{InstBuilder, Value, types};
use cranelift_module::Module;

impl ProgramLowerer<'_, '_> {
    pub(super) fn copy(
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

    pub(super) fn copy_between_bases(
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
        if count == 1
            && self
                .scalar_forwarding
                .as_ref()
                .is_some_and(|cache| cache.enabled())
        {
            let zero = self.builder.ins().iconst(types::I64, 0);
            let value = self.load_scalar_from(source, source_base, zero)?;
            return self.store_scalar_to(destination, destination_base, zero, value);
        }
        let ty = scalar_cranelift_type(source.value_type.element_type());
        let (src, from) = self.short_copy_base(source_base, source.cell, count)?;
        let (dst, to) = self.short_copy_base(destination_base, destination.cell, count)?;
        for index in 0..count {
            let offset = (index as usize * CELL_BYTES) as i32;
            let value = self.builder.ins().load(ty, self.flags, src, from + offset);
            self.builder
                .ins()
                .store(self.flags, value, dst, to + offset);
        }
        Ok(())
    }

    /// A static copy's byte offsets can be embedded in the loads and stores.
    /// If even the last cell would not fit, rebase on the first cell once.
    fn short_copy_base(
        &mut self,
        base: Value,
        cell: u32,
        count: u32,
    ) -> Result<(Value, i32), CompileError> {
        let start = i64::from(cell) * CELL_BYTES as i64;
        let last = start + i64::from(count.saturating_sub(1)) * CELL_BYTES as i64;
        if i32::try_from(last).is_ok() {
            return Ok((base, start as i32));
        }
        Ok((cell_pointer(self.builder, base, cell, "short copy")?, 0))
    }
}
