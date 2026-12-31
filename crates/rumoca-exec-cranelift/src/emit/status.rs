//! Explicit failure propagation across private native kernel calls.

use super::{CompileError, scratch};
use crate::NativeSourceFault;
use cranelift_codegen::ir::{Function, InstBuilder, InstructionData, Opcode, Value, types};
use cranelift_frontend::FunctionBuilder;
use std::num::NonZeroU8;

const INDEX_OUT_OF_BOUNDS: i64 = 1;
const LINEAR_SOLVE_FAILURE: i64 = 2;
const INTEGER_QUOTIENT_FAILURE: i64 = 3;
/// A native body host call received a tape outside its catalog interface.
pub(super) const NATIVE_BODY_FAILURE: u8 = 4;
/// A native body reported its foreign error for these operands.
pub(super) const NATIVE_BODY_FOREIGN_ERROR: u8 = 5;
/// A SOLVE-C62 member call would exceed its group's declared depth limit.
const RECURSION_DEPTH_EXCEEDED: i64 = 6;
const SCALAR_PAYLOAD_FAILURE: i64 = 7;
const INTEGER_ARITHMETIC_FAILURE: i64 = 8;
/// A table callback retained its checked source fault in this invocation.
pub(super) const TABLE_FAILURE: u8 = 10;
/// An explicit finite-domain guard retained its source/phase/element diagnostic.
pub(super) const NON_FINITE_FAILURE: u8 = 11;
pub(super) const INTEGER_CONVERSION_FAILURE: u8 = 12;
pub(super) const RUNTIME_TENSOR_FAILURE: u8 = 13;

#[inline]
pub(super) fn check(status: u8) -> Result<(), CompileError> {
    match NonZeroU8::new(status) {
        None => Ok(()),
        Some(code) => Err(failure(code)),
    }
}

#[cold]
fn failure(code: NonZeroU8) -> CompileError {
    let status = code.get();
    if let Some(fault) = super::native_fault::take(status) {
        return fault;
    }
    match status {
        1 => CompileError::SourceOperation {
            span: None,
            kind: NativeSourceFault::TensorIndex,
            message: "native tensor index check failed (operand details unavailable)".into(),
        },
        2 => CompileError::SourceOperation {
            span: None,
            kind: NativeSourceFault::LinearSolve,
            message: "native tensor linear solve is singular or non-finite".into(),
        },
        3 => CompileError::SourceOperation {
            span: None,
            kind: NativeSourceFault::IntegerQuotient,
            message: "native Integer quotient has a zero divisor or no representable result".into(),
        },
        NATIVE_BODY_FAILURE => CompileError::Backend(
            "native body host call received operands outside its interface".into(),
        ),
        NATIVE_BODY_FOREIGN_ERROR => CompileError::SourceOperation {
            span: None,
            kind: NativeSourceFault::ForeignBody,
            message: "a native foreign body reported an error for its operands".into(),
        },
        6 => CompileError::SourceOperation {
            span: None,
            kind: NativeSourceFault::RecursionDepth,
            message: "recursive call exceeds the execution profile's depth limit".into(),
        },
        7 => CompileError::SourceOperation {
            span: None,
            kind: NativeSourceFault::ScalarPayload,
            message:
                "Integer value is outside its domain or not exactly representable in the scalar ABI"
                    .into(),
        },
        8 => CompileError::SourceOperation {
            span: None,
            kind: NativeSourceFault::IntegerArithmetic,
            message: "native Integer arithmetic left the checked target domain".into(),
        },
        NON_FINITE_FAILURE => {
            CompileError::Backend("finite-domain status has no source diagnostic".into())
        }
        INTEGER_CONVERSION_FAILURE => CompileError::SourceOperation {
            span: None,
            kind: NativeSourceFault::IntegerConversion,
            message: "Real value cannot be converted to the checked Integer domain".into(),
        },
        TABLE_FAILURE => match super::host_runtime::take_table_fault() {
            Some(error) => CompileError::SourceOperation {
                kind: NativeSourceFault::ExternalTable,
                message: error.to_string(),
                span: None,
            },
            None => CompileError::Backend("native table status has no invocation fault".into()),
        },
        scratch::FAILURE => {
            CompileError::Backend("native scratch allocation or frame contract failed".into())
        }
        _ => CompileError::Backend(format!("unknown native kernel status {status}")),
    }
}

pub(super) fn succeed(builder: &mut FunctionBuilder<'_>) {
    let success = builder.ins().iconst(types::I8, 0);
    builder.ins().return_(&[success]);
}

/// Recognize the single-block success exit after scratch finalization. Inspect
/// the emitted body so new guards or forwarded faults retain their checks.
pub(super) fn returns_only_success(body: &Function) -> bool {
    let layout = &body.layout;
    let dfg = &body.dfg;
    let Some(entry) = layout.entry_block() else {
        return false;
    };
    let Some(exit) = layout.last_inst(entry) else {
        return false;
    };
    if layout.next_block(entry).is_some() || dfg.insts[exit].opcode() != Opcode::Return {
        return false;
    }
    let &[value] = dfg.inst_args(exit) else {
        return false;
    };
    let Some(def) = dfg.value_def(value).inst() else {
        return false;
    };
    dfg.value_type(value) == types::I8
        && matches!(
            dfg.insts[def],
            InstructionData::UnaryImm { opcode: Opcode::Iconst, imm } if imm.bits() == 0
        )
}

pub(super) fn propagate(builder: &mut FunctionBuilder<'_>, status: Value) {
    let failed = builder.create_block();
    let continuation = builder.create_block();
    builder.ins().brif(status, failed, &[], continuation, &[]);
    builder.switch_to_block(failed);
    builder.seal_block(failed);
    builder.ins().return_(&[status]);
    builder.switch_to_block(continuation);
    builder.seal_block(continuation);
}

pub(super) fn require_index(builder: &mut FunctionBuilder<'_>, valid: Value) {
    require(builder, valid, INDEX_OUT_OF_BOUNDS);
}

pub(super) fn require_linear_solve(builder: &mut FunctionBuilder<'_>, valid: Value) {
    require(builder, valid, LINEAR_SOLVE_FAILURE);
}

pub(super) fn require_recursion_depth(builder: &mut FunctionBuilder<'_>, valid: Value) {
    require(builder, valid, RECURSION_DEPTH_EXCEEDED);
}

pub(super) fn require_integer_quotient(builder: &mut FunctionBuilder<'_>, valid: Value) {
    require(builder, valid, INTEGER_QUOTIENT_FAILURE);
}

pub(super) fn require_scalar_payload(builder: &mut FunctionBuilder<'_>, valid: Value) {
    require(builder, valid, SCALAR_PAYLOAD_FAILURE);
}

pub(super) fn require_integer_arithmetic(builder: &mut FunctionBuilder<'_>, valid: Value) {
    require(builder, valid, INTEGER_ARITHMETIC_FAILURE);
}

fn require(builder: &mut FunctionBuilder<'_>, valid: Value, failure: i64) {
    let failed = builder.create_block();
    let continuation = builder.create_block();
    builder.ins().brif(valid, continuation, &[], failed, &[]);
    builder.switch_to_block(failed);
    builder.seal_block(failed);
    let status = builder.ins().iconst(types::I8, failure);
    builder.ins().return_(&[status]);
    builder.switch_to_block(continuation);
    builder.seal_block(continuation);
}

/// An assertion-observation form stopped at its first failed Error-level
/// assertion. It is not a failure: the stopping form has already published
/// its predicate cells, and every enclosing observation form forwards them and
/// stops in turn. The observing row absorbs it as success.
pub(super) const ASSERTION_STOP: i64 = 9;

/// Return from an observation form at its first failed Error-level assertion.
pub(super) fn stop(builder: &mut FunctionBuilder<'_>) {
    let status = builder.ins().iconst(types::I8, ASSERTION_STOP);
    builder.ins().return_(&[status]);
}

/// Split `status` into whether it is the assertion stop and the status with
/// the stop read as success, so the caller propagates only genuine failures.
pub(super) fn separate_stop(builder: &mut FunctionBuilder<'_>, status: Value) -> (Value, Value) {
    let stopped = builder.ins().icmp_imm(
        cranelift_codegen::ir::condcodes::IntCC::Equal,
        status,
        ASSERTION_STOP,
    );
    let success = builder.ins().iconst(types::I8, 0);
    let failure = builder.ins().select(stopped, success, status);
    (stopped, failure)
}
