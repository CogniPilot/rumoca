//! Preserve output ranges over the native register tape.

use super::*;
use rumoca_ir_solve::SolveScalarType;

pub(super) enum TypedRangeDirection {
    Input,
    Output,
}

enum CellTransfer {
    Copy,
    Encode(SolveScalarType),
    Decode(SolveScalarType),
}

impl CellTransfer {
    fn load(
        self,
        fb: &mut FunctionBuilder<'_>,
        flags: MemFlags,
        address: cranelift_codegen::ir::Value,
    ) -> cranelift_codegen::ir::Value {
        let ty = match self {
            Self::Decode(scalar) => typed_cell_type(scalar),
            _ => types::F64,
        };
        let value = fb.ins().load(ty, flags, address, 0);
        match self {
            Self::Copy => value,
            Self::Encode(scalar) => encode_typed_cell(fb, scalar, value),
            Self::Decode(scalar) => decode_typed_cell(fb, scalar, value),
        }
    }
}

impl RowLowerCtx<'_, '_> {
    pub(super) fn pack_typed_call_inputs(
        &mut self,
        input_starts: &[u32],
        inputs: &[rumoca_ir_solve::SolveValueType],
        input_slot: StackSlot,
    ) -> Result<(), CompileError> {
        let mut input_cell = 0usize;
        for (start, value_type) in input_starts.iter().zip(inputs) {
            if self.copy_taped_call_cells(
                *start,
                value_type,
                (input_slot, input_cell),
                TypedRangeDirection::Input,
            )? {
                input_cell += value_type.scalar_count() as usize;
                continue;
            }
            for offset in 0..value_type.scalar_count() as usize {
                let register = checked_reg_offset(*start, offset, "typed pure-call input")?;
                let value = self.lookup(register)?;
                let value = encode_typed_cell(self.fb, value_type.element_type(), value);
                scratch::stack_store(
                    self.fb,
                    value,
                    input_slot,
                    stack_element_byte_offset(input_cell, "typed pure-call input")?,
                );
                input_cell += 1;
            }
        }
        Ok(())
    }

    pub(super) fn copy_taped_call_cells(
        &mut self,
        register: u32,
        value_type: &rumoca_ir_solve::SolveValueType,
        (slot, first_cell): (StackSlot, usize),
        direction: TypedRangeDirection,
    ) -> Result<bool, CompileError> {
        let Some(tape) = self.backing_regs_ptr else {
            return Ok(false);
        };
        let count = value_type.scalar_count() as usize;
        if count <= 1 {
            return Ok(false);
        }
        let last = checked_reg_offset(register, count - 1, "typed range transfer")?;
        register_byte_offset(last)?;
        let register_offset = register_byte_offset(register)?;
        let registers = self.fb.ins().iadd_imm(tape, i64::from(register_offset));
        let cells = scratch::stack_addr(
            self.fb,
            types::I64,
            slot,
            stack_element_byte_offset(first_cell, "typed range transfer")?,
        );
        let scalar = value_type.element_type();
        let (source, destination, transfer) = match direction {
            TypedRangeDirection::Input => (registers, cells, CellTransfer::Encode(scalar)),
            TypedRangeDirection::Output => (cells, registers, CellTransfer::Decode(scalar)),
        };
        self.transfer_pointer_range(source, destination, count, 1, transfer)?;
        Ok(true)
    }

    pub(super) fn copy_taped_output_range(
        &mut self,
        start: u32,
        count: usize,
        stride: usize,
        output: cranelift_codegen::ir::Value,
        output_index: i32,
    ) -> Result<Option<i32>, CompileError> {
        let Some(tape) = self.backing_regs_ptr else {
            return Ok(None);
        };
        if count == 0 {
            return Ok(Some(output_index));
        }
        let count_i32 = i32::try_from(count)
            .map_err(|_| CompileError::Backend("output range count exceeds i32".into()))?;
        let next = output_index
            .checked_add(count_i32)
            .filter(|next| (next - 1).checked_mul(8).is_some())
            .ok_or_else(|| CompileError::Backend("output range byte offset exceeds i32".into()))?;
        let destination_offset = output_index
            .checked_mul(8)
            .ok_or_else(|| CompileError::Backend("output range byte offset exceeds i32".into()))?;
        let destination = self
            .fb
            .ins()
            .iadd_imm(output, i64::from(destination_offset));
        self.copy_register_range(tape, start, count, stride, destination)?;
        Ok(Some(next))
    }

    /// The endpoints bound every address of a nonnegative-stride range.
    /// The destination is dense even when only one tangent lane is selected.
    pub(super) fn copy_register_range(
        &mut self,
        tape: cranelift_codegen::ir::Value,
        start: u32,
        count: usize,
        stride: usize,
        destination: cranelift_codegen::ir::Value,
    ) -> Result<(), CompileError> {
        if count == 0 {
            return Ok(());
        }
        let source_offset = register_byte_offset(start)?;
        let last = checked_strided_register(start, count - 1, stride, "output range")?;
        register_byte_offset(last)?;
        let source = self.fb.ins().iadd_imm(tape, i64::from(source_offset));
        let stride = i64::try_from(if count == 1 { 1 } else { stride })
            .map_err(|_| CompileError::Backend("output stride exceeds i64".into()))?;
        self.transfer_pointer_range(source, destination, count, stride, CellTransfer::Copy)
    }

    pub(super) fn copy_pointer_range(
        &mut self,
        source: cranelift_codegen::ir::Value,
        destination: cranelift_codegen::ir::Value,
        count: usize,
    ) -> Result<(), CompileError> {
        self.transfer_pointer_range(source, destination, count, 1, CellTransfer::Copy)
    }

    fn transfer_pointer_range(
        &mut self,
        source: cranelift_codegen::ir::Value,
        destination: cranelift_codegen::ir::Value,
        count: usize,
        stride: i64,
        transfer: CellTransfer,
    ) -> Result<(), CompileError> {
        crate::expansion::moved(
            count as u64,
            "row-pointer-loop",
            std::ptr::from_ref(&*self.fb.func) as usize,
        );
        if count == 0 {
            return Ok(());
        }
        let count = i64::try_from(count)
            .map_err(|_| CompileError::Backend("pointer range count exceeds i64".to_string()))?;
        let header = self.fb.create_block();
        let body = self.fb.create_block();
        let exit = self.fb.create_block();
        self.fb.append_block_param(header, types::I64);
        let zero = self.fb.ins().iconst(types::I64, 0);
        self.fb.ins().jump(header, &[zero.into()]);
        self.fb.switch_to_block(header);
        let ordinal = self.fb.block_params(header)[0];
        let in_range = self
            .fb
            .ins()
            .icmp_imm(IntCC::UnsignedLessThan, ordinal, count);
        self.fb.ins().brif(in_range, body, &[], exit, &[]);
        self.fb.switch_to_block(body);
        self.fb.seal_block(body);
        let byte_offset = self
            .fb
            .ins()
            .imul_imm(ordinal, std::mem::size_of::<f64>() as i64);
        let source_offset = if stride == 1 {
            byte_offset
        } else {
            self.fb.ins().imul_imm(byte_offset, stride)
        };
        let source_address = self.fb.ins().iadd(source, source_offset);
        let value = transfer.load(self.fb, self.flags, source_address);
        let destination_address = self.fb.ins().iadd(destination, byte_offset);
        self.fb
            .ins()
            .store(self.flags, value, destination_address, 0);
        let next = self.fb.ins().iadd_imm(ordinal, 1);
        self.fb.ins().jump(header, &[next.into()]);
        self.fb.seal_block(header);
        self.fb.switch_to_block(exit);
        self.fb.seal_block(exit);
        Ok(())
    }
}
