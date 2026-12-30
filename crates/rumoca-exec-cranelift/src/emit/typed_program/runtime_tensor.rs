//! Native calls to the checked runtime tensor primitives.

use super::*;
use rumoca_eval_solve::RuntimeTensorValue;
use solve::{SolveRuntimeTensorId, SolveRuntimeTensorOperation as Op, SolveValueKind};

impl ProgramLowerer<'_, '_> {
    pub(super) fn bind_runtime_tensor_arguments(&mut self) -> Result<(), CompileError> {
        for (input, local) in self
            .layout
            .runtime_inputs
            .clone()
            .zip(self.layout.runtime_tensors.clone())
        {
            let source = cell_pointer(self.builder, self.input, input, "runtime tensor input")?;
            let destination = cell_pointer(self.builder, self.tape, local, "runtime tensor local")?;
            self.copy_runtime_tensor(source, destination);
        }
        Ok(())
    }

    pub(super) fn lower_runtime_tensor(&mut self, operation: &Op) -> Result<(), CompileError> {
        let arena = scratch::parameter(self.builder);
        let source = std::ptr::from_ref(self.operation());
        let source = self.builder.ins().iconst(self.pointer_type, source as i64);
        let (host, arguments) = match operation {
            Op::Fill {
                destination,
                element,
                lengths,
                ..
            } => {
                let output = self.runtime_tensor_cell(*destination)?;
                let lengths = self.packed_tape(lengths, "runtime tensor lengths")?;
                let bits = self.runtime_element_bits(*element)?;
                (
                    fill_native as *const () as usize,
                    vec![arena, source, output, bits, lengths],
                )
            }
            Op::Constrain {
                destination,
                tensor,
                ..
            } => {
                let input = self.runtime_tensor_cell(*tensor)?;
                let output = self.runtime_tensor_cell(*destination)?;
                (
                    constrain_native as *const () as usize,
                    vec![arena, source, input, output],
                )
            }
            Op::Size {
                destination,
                tensor,
                axis,
            } => {
                let axis = self.register(*axis)?.clone();
                let zero = self.builder.ins().iconst(types::I64, 0);
                let axis = self.load_scalar(&axis, zero)?;
                let unused = self.builder.ins().iconst(self.pointer_type, 0);
                return self.read_runtime_tensor(*destination, *tensor, axis, unused);
            }
            Op::Sum {
                destination,
                tensor,
            } => {
                let axis = self.builder.ins().iconst(types::I64, 0);
                let indices = self.builder.ins().iconst(self.pointer_type, 0);
                return self.read_runtime_tensor(*destination, *tensor, axis, indices);
            }
            Op::Index {
                destination,
                tensor,
                indices,
            } => {
                let indices = self.packed_tape(indices, "runtime tensor indices")?;
                let axis = self.builder.ins().iconst(types::I64, 0);
                return self.read_runtime_tensor(*destination, *tensor, axis, indices);
            }
            Op::ProjectView {
                destination,
                tensor,
                axes,
                value_type,
            } => {
                return self.read_runtime_view(
                    *destination,
                    *tensor,
                    axes,
                    value_type.scalar_count(),
                );
            }
            Op::UpdateElement {
                destination,
                tensor,
                indices,
                element,
            } => {
                let input = self.runtime_tensor_cell(*tensor)?;
                let output = self.runtime_tensor_cell(*destination)?;
                let indices = self.packed_tape(indices, "runtime tensor update indices")?;
                let bits = self.runtime_element_bits(*element)?;
                (
                    update_native as *const () as usize,
                    vec![arena, source, input, output, indices, bits],
                )
            }
            Op::Publish { output, tensor } => {
                return self.publish_runtime_tensor(*output, *tensor);
            }
        };
        self.emit_runtime_tensor_primitive(host, &arguments);
        Ok(())
    }

    fn read_runtime_tensor(
        &mut self,
        destination: solve::SolveRegisterId,
        tensor: SolveRuntimeTensorId,
        axis: Value,
        indices: Value,
    ) -> Result<(), CompileError> {
        let input = self.runtime_tensor_cell(tensor)?;
        let result = create_tape(self.builder, self.pointer_type, 1)?;
        let arena = scratch::parameter(self.builder);
        let source = std::ptr::from_ref(self.operation());
        let source = self.builder.ins().iconst(self.pointer_type, source as i64);
        self.emit_runtime_tensor_primitive(
            read_native as *const () as usize,
            &[arena, source, input, axis, indices, result],
        );
        let destination = self.register(destination)?.clone();
        let kind = scalar_cranelift_type(destination.value_type.element_type());
        let value = self.builder.ins().load(kind, self.flags, result, 0);
        let zero = self.builder.ins().iconst(types::I64, 0);
        self.store_scalar(&destination, zero, value)
    }

    fn read_runtime_view(
        &mut self,
        destination: solve::SolveRegisterId,
        tensor: SolveRuntimeTensorId,
        axes: &[solve::SolveTensorViewAxis],
        cells: u32,
    ) -> Result<(), CompileError> {
        let input = self.runtime_tensor_cell(tensor)?;
        let indices = axes
            .iter()
            .filter_map(|axis| axis.index_register())
            .collect::<Vec<_>>();
        let coordinates = self.packed_tape(&indices, "runtime tensor view indices")?;
        let output = create_tape(self.builder, self.pointer_type, cells)?;
        let arena = scratch::parameter(self.builder);
        let source = std::ptr::from_ref(self.operation());
        let source = self.builder.ins().iconst(self.pointer_type, source as i64);
        self.emit_runtime_tensor_primitive(
            project_view_native as *const () as usize,
            &[arena, source, input, coordinates, output],
        );
        self.unpack_registers(output, &[destination])
    }

    fn publish_runtime_tensor(
        &mut self,
        output: usize,
        tensor: SolveRuntimeTensorId,
    ) -> Result<(), CompileError> {
        let cell = self
            .layout
            .runtime_results
            .clone()
            .nth(output)
            .ok_or_else(layout_error)?;
        let destination = cell_pointer(self.builder, self.output, cell, "runtime tensor output")?;
        let tensor = self.runtime_tensor_cell(tensor)?;
        self.copy_runtime_tensor(tensor, destination);
        Ok(())
    }

    pub(super) fn lower_runtime_tensor_call(
        &mut self,
        owner: solve::SolvePureCallOwnerId,
        (arguments, runtime_arguments): (&[solve::SolveRegisterId], &[SolveRuntimeTensorId]),
        (destinations, runtime_destinations): (&[solve::SolveRegisterId], &[SolveRuntimeTensorId]),
        forwarding: &[solve::SolveAssertionForwarding],
    ) -> Result<(), CompileError> {
        let fixed = self.register_cell_count(destinations, "nested typed output")?;
        let width = u32::try_from(runtime_destinations.len()).map_err(|_| layout_error())?;
        let end = checked_cells(fixed, width, "nested runtime tensor output")?;
        let output = create_tape(self.builder, self.pointer_type, end)?;
        let input_cells = self.register_cell_count(arguments, "nested typed input")?;
        let descriptors = u32::try_from(runtime_arguments.len()).map_err(|_| layout_error())?;
        let input_end = checked_cells(input_cells, descriptors, "nested runtime tensor input")?;
        let input = create_tape(self.builder, self.pointer_type, input_end)?;
        self.pack_registers(arguments, input)?;
        for (cell, &argument) in (input_cells..input_end).zip(runtime_arguments) {
            let source = self.runtime_tensor_cell(argument)?;
            let destination =
                cell_pointer(self.builder, input, cell, "nested runtime tensor input")?;
            self.copy_runtime_tensor(source, destination);
        }
        let status = self.emit_owner_call_on(owner, input, input_cells, output)?;
        if self.observation.is_some() {
            self.observe_status(status, destinations, forwarding, output)?;
        } else {
            status::propagate(self.builder, status);
        }
        self.unpack_registers(output, destinations)?;
        for (cell, &destination) in (fixed..end).zip(runtime_destinations) {
            let source = cell_pointer(self.builder, output, cell, "nested runtime tensor output")?;
            let destination = self.runtime_tensor_cell(destination)?;
            self.copy_runtime_tensor(source, destination);
        }
        Ok(())
    }

    fn runtime_tensor_cell(&mut self, tensor: SolveRuntimeTensorId) -> Result<Value, CompileError> {
        let cell = self
            .layout
            .runtime_tensors
            .clone()
            .nth(tensor.index())
            .ok_or_else(layout_error)?;
        cell_pointer(self.builder, self.tape, cell, "runtime tensor register")
    }

    fn runtime_element_bits(
        &mut self,
        register: solve::SolveRegisterId,
    ) -> Result<Value, CompileError> {
        let element = self.register(register)?.clone();
        let zero = self.builder.ins().iconst(types::I64, 0);
        let value = self.load_scalar(&element, zero)?;
        Ok(
            match scalar_cranelift_type(element.value_type.element_type()) {
                types::F32 => {
                    let bits = self.builder.ins().bitcast(types::I32, self.flags, value);
                    self.builder.ins().uextend(types::I64, bits)
                }
                types::F64 => self.builder.ins().bitcast(types::I64, self.flags, value),
                _ => value,
            },
        )
    }

    fn copy_runtime_tensor(&mut self, source: Value, output: Value) {
        let arena = scratch::parameter(self.builder);
        self.emit_runtime_tensor_primitive(
            copy_native as *const () as usize,
            &[arena, source, output],
        );
    }

    fn emit_runtime_tensor_primitive(&mut self, host: usize, arguments: &[Value]) {
        let result = scratch::host_call(self.builder, host, arguments, Some(types::I8))
            .expect("runtime tensor host functions return status");
        status::propagate(self.builder, result);
    }
}

fn layout_error() -> CompileError {
    CompileError::Backend("native runtime tensor descriptor layout is invalid".into())
}

unsafe extern "C" fn fill_native(
    scratch: *mut scratch::NativeScratch,
    operation: *const solve::SolveSpannedOperation,
    output: usize,
    bits: u64,
    extents: *const i64,
) -> u8 {
    if scratch.is_null() {
        return status::NATIVE_BODY_FAILURE;
    }
    // SAFETY: this source operation is pinned by the compiled table.
    let Some(operation) = (unsafe { operation.as_ref() }) else {
        return status::NATIVE_BODY_FAILURE;
    };
    let solve::SolveOperation::RuntimeTensor {
        tensor: Op::Fill {
            tensor_type,
            lengths,
            ..
        },
    } = operation.operation()
    else {
        return status::NATIVE_BODY_FAILURE;
    };
    // SAFETY: the emitted typed fill packs exactly these Integer registers.
    let extents = unsafe { std::slice::from_raw_parts(extents, lengths.len()) };
    let element = element_from_bits(tensor_type.element_type(), bits);
    let span = operation.provenance();
    match RuntimeTensorValue::fill(tensor_type, extents, element, span) {
        Ok(tensor) => {
            // SAFETY: the arena is exclusively leased for this call. Borrow
            // only the descriptor map, disjoint from the packed extent tape.
            unsafe { &mut (*scratch).runtime_tensors }.insert(output, tensor);
            0
        }
        Err(error) => super::super::native_fault::runtime_tensor(error, span),
    }
}

fn element_from_bits(element: solve::SolveScalarType, bits: u64) -> SolveValueKind {
    match element {
        solve::SolveScalarType::Real {
            format: solve::SolveRealFormat::Binary32,
        } => SolveValueKind::Real32(bits as u32),
        solve::SolveScalarType::Real {
            format: solve::SolveRealFormat::Binary64,
        } => SolveValueKind::Real64(bits),
        solve::SolveScalarType::Integer(_) => SolveValueKind::Integer(bits as i64),
        solve::SolveScalarType::Boolean => SolveValueKind::Boolean(bits != 0),
    }
}

pub(super) fn element_to_cell(value: SolveValueKind) -> u64 {
    match value {
        SolveValueKind::Real64(bits) => bits,
        SolveValueKind::Integer(value) => value as u64,
        SolveValueKind::Real32(bits) => {
            let mut bytes = [0; 8];
            bytes[..4].copy_from_slice(&bits.to_ne_bytes());
            u64::from_ne_bytes(bytes)
        }
        SolveValueKind::Boolean(value) => u64::from(value),
    }
}

unsafe extern "C" fn update_native(
    scratch: *mut scratch::NativeScratch,
    operation: *const solve::SolveSpannedOperation,
    input: usize,
    output: usize,
    coordinates: *const i64,
    bits: u64,
) -> u8 {
    if scratch.is_null() {
        return status::NATIVE_BODY_FAILURE;
    }
    // SAFETY: the emitted call uses the originating pinned operation.
    let Some(operation) = (unsafe { operation.as_ref() }) else {
        return status::NATIVE_BODY_FAILURE;
    };
    let solve::SolveOperation::RuntimeTensor {
        tensor: Op::UpdateElement { indices, .. },
    } = operation.operation()
    else {
        return status::NATIVE_BODY_FAILURE;
    };
    // SAFETY: the previously packed Integer coordinates are disjoint from
    // the descriptor map owned by this live scratch invocation.
    let indices = unsafe { std::slice::from_raw_parts(coordinates, indices.len()) };
    let tensors = unsafe { &mut (*scratch).runtime_tensors };
    let Some(tensor) = tensors.get(&input).cloned() else {
        return status::NATIVE_BODY_FAILURE;
    };
    let span = operation.provenance();
    let element = element_from_bits(tensor.element_type(), bits);
    match tensor.update_element(indices, element, span) {
        Ok(tensor) => {
            tensors.insert(output, tensor);
            0
        }
        Err(error) => super::super::native_fault::runtime_tensor(error, span),
    }
}

unsafe extern "C" fn constrain_native(
    scratch: *mut scratch::NativeScratch,
    operation: *const solve::SolveSpannedOperation,
    input: usize,
    output: usize,
) -> u8 {
    // SAFETY: the emitted call passes the active arena and a pinned operation.
    let (Some(scratch), Some(operation)) =
        (unsafe { scratch.as_mut() }, unsafe { operation.as_ref() })
    else {
        return status::NATIVE_BODY_FAILURE;
    };
    let solve::SolveOperation::RuntimeTensor {
        tensor: Op::Constrain { tensor_type, .. },
    } = operation.operation()
    else {
        return status::NATIVE_BODY_FAILURE;
    };
    let Some(value) = scratch.runtime_tensors.get(&input) else {
        return status::NATIVE_BODY_FAILURE;
    };
    let span = operation.provenance();
    match value.constrain(tensor_type, span) {
        Ok(value) => {
            scratch.runtime_tensors.insert(output, value);
            0
        }
        Err(error) => super::super::native_fault::runtime_tensor(error, span),
    }
}

unsafe extern "C" fn read_native(
    scratch: *mut scratch::NativeScratch,
    operation: *const solve::SolveSpannedOperation,
    input: usize,
    axis: i64,
    coordinates: *const i64,
    output: *mut u64,
) -> u8 {
    if scratch.is_null() {
        return status::NATIVE_BODY_FAILURE;
    }
    // SAFETY: the emitted call passes its pinned source operation and a live,
    // aligned result cell, disjoint from the arena's descriptor map.
    let (Some(operation), Some(output)) =
        (unsafe { operation.as_ref() }, unsafe { output.as_mut() })
    else {
        return status::NATIVE_BODY_FAILURE;
    };
    let Some(tensor) = (unsafe { &(*scratch).runtime_tensors }).get(&input) else {
        return status::NATIVE_BODY_FAILURE;
    };
    let span = operation.provenance();
    let result = match operation.operation() {
        solve::SolveOperation::RuntimeTensor {
            tensor: Op::Size { .. },
        } => tensor.size(axis, span).map(SolveValueKind::Integer),
        solve::SolveOperation::RuntimeTensor {
            tensor: Op::Sum { .. },
        } => tensor.sum(span),
        solve::SolveOperation::RuntimeTensor {
            tensor: Op::Index { indices, .. },
        } => {
            // SAFETY: the emitted index reads its exact packed Integer operands.
            let coordinates = unsafe { std::slice::from_raw_parts(coordinates, indices.len()) };
            tensor.element(coordinates, span)
        }
        _ => return status::NATIVE_BODY_FAILURE,
    };
    match result {
        Ok(value) => {
            *output = element_to_cell(value);
            0
        }
        Err(error) => super::super::native_fault::runtime_tensor(error, span),
    }
}

unsafe extern "C" fn project_view_native(
    scratch: *mut scratch::NativeScratch,
    operation: *const solve::SolveSpannedOperation,
    input: usize,
    coordinates: *const i64,
    output: *mut u64,
) -> u8 {
    if scratch.is_null() {
        return status::NATIVE_BODY_FAILURE;
    }
    // SAFETY: the emitted call passes the pinned source operation for this view.
    let Some(operation) = (unsafe { operation.as_ref() }) else {
        return status::NATIVE_BODY_FAILURE;
    };
    let solve::SolveOperation::RuntimeTensor {
        tensor: Op::ProjectView {
            axes, value_type, ..
        },
    } = operation.operation()
    else {
        return status::NATIVE_BODY_FAILURE;
    };
    let count = axes.iter().filter_map(|axis| axis.index_register()).count();
    // SAFETY: the emitted call packs the index registers in axis order and
    // allocates a separate output tape of exactly the type's scalar count.
    // The descriptor map is disjoint from both tapes.
    let operands = unsafe { std::slice::from_raw_parts(coordinates, count) };
    let Some(tensor) = (unsafe { &(*scratch).runtime_tensors }).get(&input) else {
        return status::NATIVE_BODY_FAILURE;
    };
    let span = operation.provenance();
    match tensor.project_view(axes, operands, value_type, span) {
        Ok(values) => {
            let cells = unsafe {
                std::slice::from_raw_parts_mut(output, value_type.scalar_count() as usize)
            };
            for (cell, value) in cells.iter_mut().zip(values) {
                *cell = element_to_cell(value);
            }
            0
        }
        Err(error) => super::super::native_fault::runtime_tensor(error, span),
    }
}

unsafe extern "C" fn copy_native(
    scratch: *mut scratch::NativeScratch,
    input: usize,
    output: usize,
) -> u8 {
    // SAFETY: the emitter passes the live scratch arena. Tape cell addresses
    // identify descriptors without being dereferenced by this helper.
    if scratch.is_null() {
        return status::NATIVE_BODY_FAILURE;
    }
    let tensors = unsafe { &mut (*scratch).runtime_tensors };
    let Some(value) = tensors.get(&input).cloned() else {
        return status::NATIVE_BODY_FAILURE;
    };
    tensors.insert(output, value);
    0
}
