//! Share a scalar native row body across layouts of its static input slots.
//! Each program carries its own immutable byte offsets, in load order.

#[cfg(test)]
mod tests;

use std::collections::HashMap;
use std::rc::Rc;

use cranelift_codegen::ir::{MemFlags, Value};
use rumoca_eval_solve::PureCallInvocation;
use rumoca_ir_solve::Reg;

use super::typed_program::CompiledPureCallTable;
use super::{
    BinaryOp, CompareOp, CompileError, FuncId, InstBuilder, JITModule, LinearOp, RowLowerCtx,
    UnaryOp, load_byte_offset, types,
};

pub(super) type ResidualProgramFn = unsafe extern "C" fn(
    *const f64,
    *const f64,
    f64,
    *mut f64,
    *const usize,
    *mut super::NativeScratch,
) -> u8;
pub(super) type JacobianProgramFn = unsafe extern "C" fn(
    *const f64,
    *const f64,
    f64,
    *const f64,
    *mut f64,
    *const usize,
    *mut super::NativeScratch,
) -> u8;

#[derive(Clone)]
pub(super) struct RowEntry<F = FuncId> {
    pub(super) function: F,
    pub(super) offsets: Box<[usize]>,
}

impl RowEntry {
    pub(super) fn plain(function: FuncId) -> Self {
        Self {
            function,
            offsets: Box::default(),
        }
    }

    fn address(&self, module: &JITModule) -> Result<*const u8, CompileError> {
        let ptr = module.get_finalized_function(self.function);
        if ptr.is_null() {
            return Err(CompileError::Backend("null scalar program entry".into()));
        }
        Ok(ptr)
    }

    pub(super) fn residual(
        self,
        module: &JITModule,
    ) -> Result<RowEntry<ResidualProgramFn>, CompileError> {
        let ptr = self.address(module)?;
        // SAFETY: the residual program and its batch use program_signature
        // without a seed. The owner retains the module and offset slice.
        let function = unsafe { std::mem::transmute::<*const u8, ResidualProgramFn>(ptr) };
        Ok(RowEntry {
            function,
            offsets: self.offsets,
        })
    }

    pub(super) fn jacobian(
        self,
        module: &JITModule,
    ) -> Result<RowEntry<JacobianProgramFn>, CompileError> {
        let ptr = self.address(module)?;
        // SAFETY: the directional program and its batch use program_signature
        // with a seed. The owner retains the module and offset slice.
        let function = unsafe { std::mem::transmute::<*const u8, JacobianProgramFn>(ptr) };
        Ok(RowEntry {
            function,
            offsets: self.offsets,
        })
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Input {
    State,
    Parameter,
    Seed,
}

fn load(op: &LinearOp) -> Option<(Input, Reg, usize)> {
    match *op {
        LinearOp::LoadY { dst, index } => Some((Input::State, dst, index)),
        LinearOp::LoadP { dst, index } => Some((Input::Parameter, dst, index)),
        LinearOp::LoadSeed { dst, index } => Some((Input::Seed, dst, index)),
        _ => None,
    }
}

// Match exact instruction order, register wiring and literal bits. Only
// the positions of scalar inputs are supplied by the invoking row.
#[derive(PartialEq, Eq, Hash)]
enum Instruction {
    Constant(Reg, u64),
    Time(Reg),
    Load(Input, Reg),
    Move(Reg, Reg),
    Unary(Reg, UnaryOp, Reg),
    Binary(Reg, BinaryOp, Reg, Reg),
    Compare(Reg, CompareOp, Reg, Reg),
    Select(Reg, Reg, Reg, Reg),
    Fill(Reg, Reg, usize, usize),
    Call(Reg, FuncId, Box<[Reg]>),
    Store(Reg),
    StoreRange(Reg, usize, usize),
}

impl Instruction {
    fn key(op: &LinearOp) -> Option<Self> {
        Some(match *op {
            LinearOp::Const { dst, value } => Self::Constant(dst, value.to_bits()),
            LinearOp::LoadTime { dst } => Self::Time(dst),
            LinearOp::Move { dst, src } => Self::Move(dst, src),
            LinearOp::Unary { dst, op, arg } => Self::Unary(dst, op, arg),
            LinearOp::Binary { dst, op, lhs, rhs } => Self::Binary(dst, op, lhs, rhs),
            LinearOp::Compare { dst, op, lhs, rhs } => Self::Compare(dst, op, lhs, rhs),
            LinearOp::Select {
                dst,
                cond,
                if_true,
                if_false,
            } => Self::Select(dst, cond, if_true, if_false),
            LinearOp::TensorFill {
                dst_start,
                value_start,
                count,
                lanes,
            } => Self::Fill(dst_start, value_start, count, lanes),
            LinearOp::StoreOutput { src } => Self::Store(src),
            LinearOp::StoreOutputRange {
                start,
                count,
                stride,
            } => Self::StoreRange(start, count, stride),
            _ => {
                let (input, dst, _) = load(op)?;
                Self::Load(input, dst)
            }
        })
    }
}

/// One module and one ABI per table. Determine repeated bodies before
/// lowering so unique programs keep their direct constant-offset loads.
#[derive(Default)]
pub(super) struct RowTemplates {
    calls: Option<Rc<CompiledPureCallTable>>,
    bodies: HashMap<Vec<Instruction>, Option<FuncId>>,
}

impl RowTemplates {
    fn key(row: &[LinearOp], calls: Option<&CompiledPureCallTable>) -> Option<Vec<Instruction>> {
        // A second call could reuse an earlier result by owner identity.
        // A single non-observing call depends only on its checked entry.
        let mut available = calls;
        row.iter()
            .map(|op| {
                if let Some(instruction) = Instruction::key(op) {
                    return Some(instruction);
                }
                let (dst, inputs, site) = match op {
                    LinearOp::PureCall {
                        dst_start,
                        input_starts,
                        site,
                    } => (*dst_start, input_starts, PureCallInvocation::Primal(site)),
                    LinearOp::PureCallDirectional {
                        dst_start,
                        input_starts,
                        site,
                    } => (
                        *dst_start,
                        input_starts,
                        PureCallInvocation::Directional(site),
                    ),
                    _ => return None,
                };
                let function = available.take()?.row_entry(site)?;
                Some(Instruction::Call(dst, function, inputs.clone()))
            })
            .collect()
    }

    pub(super) fn repeated(
        rows: &[Vec<LinearOp>],
        calls: Option<Rc<CompiledPureCallTable>>,
    ) -> Self {
        let mut counts = HashMap::new();
        for row in rows {
            if let Some(key) = Self::key(row, calls.as_deref()) {
                counts
                    .entry(key)
                    .and_modify(|seen| *seen = true)
                    .or_insert(false);
            }
        }
        Self {
            calls,
            bodies: counts
                .into_iter()
                .filter_map(|(k, repeated)| repeated.then_some((k, None)))
                .collect(),
        }
    }

    fn repeated_body(&mut self, row: &[LinearOp]) -> Option<&mut Option<FuncId>> {
        if self.bodies.is_empty() {
            return None;
        }
        self.bodies.get_mut(&Self::key(row, self.calls.as_deref())?)
    }

    pub(super) fn compile(
        &mut self,
        row: &[LinearOp],
        emit: impl FnOnce(bool) -> Result<FuncId, CompileError>,
    ) -> Result<RowEntry, CompileError> {
        let Some(body) = self.repeated_body(row) else {
            return emit(false).map(RowEntry::plain);
        };
        // Offsets are issued from the same validated row as its input
        // bounds. An identical key implies the same number and kind of
        // loads. No caller-supplied index can change this layout.
        let offsets = row
            .iter()
            .filter_map(load)
            .map(|(_, _, index)| load_byte_offset(index).map(|offset| offset as usize))
            .collect::<Result<Box<[_]>, _>>()?;
        let function = match body {
            Some(function) => *function,
            None => *body.insert(emit(true)?),
        };
        Ok(RowEntry { function, offsets })
    }
}

impl RowLowerCtx<'_, '_> {
    pub(super) fn lower_template_load(
        &mut self,
        op: &LinearOp,
        offsets: Value,
        ordinal: &mut usize,
    ) -> Result<bool, CompileError> {
        let Some((input, dst, _)) = load(op) else {
            return Ok(false);
        };
        let base = match input {
            Input::State => self.y_ptr,
            Input::Parameter => self.p_ptr,
            Input::Seed => self
                .v_ptr
                .ok_or_else(|| CompileError::Backend("missing row seed".into()))?,
        };
        let position = ordinal
            .checked_mul(std::mem::size_of::<usize>())
            .and_then(|offset| i32::try_from(offset).ok())
            .ok_or_else(|| CompileError::Backend("row offset table exceeds i32".into()))?;
        *ordinal += 1;
        let pointer = self.fb.func.dfg.value_type(offsets);
        let offset = self
            .fb
            .ins()
            .load(pointer, MemFlags::new(), offsets, position);
        let address = self.fb.ins().iadd(base, offset);
        let value = self.fb.ins().load(types::F64, self.flags, address, 0);
        self.insert(dst, value)?;
        Ok(true)
    }
}
