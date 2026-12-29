//! Materialize Solve's literal tables into the call's own writable registers.

use super::{TypedCallCompileError, emit::Emitter};
use rumoca_ir_solve::{SolveLiteralInitialization, SolveOperation, SolveValueKind};
use wasm_encoder::Instruction as I;

/// Emit declarations and payload in WebAssembly section order.
pub(crate) fn add_code(
    module: &mut wasm_encoder::Module,
    code: &wasm_encoder::CodeSection,
    literals: &[u8],
) {
    if literals.is_empty() {
        module.section(code);
        return;
    }
    let mut data = wasm_encoder::DataSection::new();
    data.passive(literals.iter().copied());
    module.section(&wasm_encoder::DataCountSection { count: 1 });
    module.section(code);
    module.section(&data);
}

/// A helper's part of one module-local passive data segment. An outlined
/// retry gets the same starting offset and only the accepted body is kept.
pub(super) struct Pool {
    start: u32,
    bytes: Vec<u8>,
}

impl Pool {
    pub(super) fn new(start: u32) -> Self {
        Self {
            start,
            bytes: Vec::new(),
        }
    }

    pub(super) fn finish(self) -> Vec<u8> {
        self.bytes
    }

    fn append(
        &mut self,
        cells: &[SolveValueKind],
        bytes: u32,
    ) -> Result<u32, TypedCallCompileError> {
        let offset = u32::try_from(self.bytes.len())
            .ok()
            .and_then(|n| self.start.checked_add(n))
            .ok_or(TypedCallCompileError::SizeLimit)?;
        offset
            .checked_add(bytes)
            .ok_or(TypedCallCompileError::SizeLimit)?;
        if cells.len().checked_mul(8) != Some(bytes as usize) {
            return Err(TypedCallCompileError::SiteMismatch);
        }
        for value in cells {
            let bits = match *value {
                SolveValueKind::Real64(bits) => bits,
                SolveValueKind::Integer(n) => n as u64,
                SolveValueKind::Boolean(b) => u64::from(b),
                SolveValueKind::Real32(_) => {
                    return Err(TypedCallCompileError::UnsupportedArithmetic);
                }
            };
            self.bytes.extend_from_slice(&bits.to_le_bytes());
        }
        Ok(offset)
    }
}

impl Emitter<'_> {
    pub(super) fn initialize_literal(
        &mut self,
        operation: &SolveOperation,
    ) -> Result<bool, TypedCallCompileError> {
        if self.literals.is_none() {
            return Ok(false);
        }
        let mut output = None;
        operation.visit_output_registers(|id| output = Some(id));
        let Some(id) = output else { return Ok(false) };
        let Some(init) = self.program.literal_initialization(id) else {
            return Ok(false);
        };
        if let SolveLiteralInitialization::Copy(values) = init {
            let dst = self.reg(id);
            let pool = self
                .literals
                .as_mut()
                .ok_or(TypedCallCompileError::SiteMismatch)?;
            let start = pool.append(values, dst.bytes)?;
            self.address_span(dst);
            self.push(I::I32Const(start as i32));
            self.push(I::I32Const(dst.bytes as i32));
            self.push(I::MemoryInit {
                mem: 0,
                data_index: 0,
            });
        }
        Ok(true)
    }
}
