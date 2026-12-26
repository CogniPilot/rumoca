// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
//! Local working-set descriptors for deployment cost models.
//!
//! Values are static features, never allocation or safety bounds. Region
//! bodies have distinct namespaces and are queried separately. Counts use
//! the issued order and the original operand multiplicities. No tensor or
//! loop is expanded and no backend-specific constant enters this pass.

use rumoca_ir_solve::{
    SolveOperation as Op, SolveRealFormat, SolveScalarType, SolveValueType, TypedProgram,
};
use serde::Serialize;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct ResourceProfile {
    pub instructions: usize,
    pub edges: u64,
    /// Longest chain of register dependencies in this body, in operations.
    pub dependency_depth: u64,
    pub peak_scalar_bits: u64,
    /// Largest simultaneous set of tensor temporaries other than input loads.
    pub peak_temporary_bits: u64,
    pub peak_input_bits: u64,
    pub sum_live_scalar_bits: u64,
    /// Repeat operand reads, counting two uses in the same instruction.
    pub reuses: u64,
    pub indexed_reads: u64,
    pub indexed_writes: u64,
    pub multiplications: u64,
    pub additions: u64,
    /// True when this body is within the straight-line probe vocabulary.
    pub simple_arithmetic: bool,
}

#[derive(Clone, Copy, Debug, Default)]
struct Live {
    scalar: u64,
    temporary: u64,
    input: u64,
}

impl Live {
    fn update(&mut self, ty: &SolveValueType, load: bool) {
        let width = match ty.element_type() {
            SolveScalarType::Boolean => 1,
            SolveScalarType::Real {
                format: SolveRealFormat::Binary32,
            } => 32,
            SolveScalarType::Real {
                format: SolveRealFormat::Binary64,
            }
            | SolveScalarType::Integer(_) => 64,
        };
        let bits = width * u64::from(ty.scalar_count());
        let counter = if ty.dimensions().is_empty() {
            &mut self.scalar
        } else if load {
            &mut self.input
        } else {
            &mut self.temporary
        };
        *counter = counter.saturating_add(bits);
    }

    fn release(&mut self, expired: Self) {
        self.scalar -= expired.scalar;
        self.temporary -= expired.temporary;
        self.input -= expired.input;
    }
}

impl ResourceProfile {
    fn instruction(&mut self, op: &Op) {
        use rumoca_ir_solve::{SolveBinaryOperator as Binary, SolveConversionOperator};
        match op {
            Op::Binary {
                operator: Binary::Add | Binary::Subtract,
                ..
            } => self.additions += 1,
            Op::Binary {
                operator: Binary::Multiply,
                ..
            } => self.multiplications += 1,
            Op::ProjectElementDynamic { .. } => self.indexed_reads += 1,
            Op::Load { .. }
            | Op::Store { .. }
            | Op::Constant { .. }
            | Op::ProjectElement { .. }
            | Op::Convert {
                operator: SolveConversionOperator::IntegerToReal,
                ..
            } => {}
            other => {
                if matches!(other, Op::UpdateElement { .. } | Op::UpdateView { .. }) {
                    self.indexed_writes += 1;
                }
                self.simple_arithmetic = false;
            }
        }
    }

    fn observe(&mut self, live: Live) {
        self.peak_scalar_bits = self.peak_scalar_bits.max(live.scalar);
        self.peak_temporary_bits = self.peak_temporary_bits.max(live.temporary);
        self.peak_input_bits = self.peak_input_bits.max(live.input);
        self.sum_live_scalar_bits = self.sum_live_scalar_bits.saturating_add(live.scalar);
    }
}

/// Track values across instruction boundaries, excluding unused results.
/// Inputs last read by an operation are reusable for its outputs. The
/// longest path ignores slot and memory dependencies. In particular it
/// cannot authorize reordering, conversion, or a smaller workspace.
#[must_use]
pub fn describe(program: &TypedProgram) -> ResourceProfile {
    let operations = program.operations();
    let types = program.register_types();
    let mut depth = vec![0u64; types.len()];
    let mut seen = vec![false; types.len()];
    let mut expired = vec![Live::default(); operations.len()];
    let mut live = Live::default();
    let mut profile = ResourceProfile {
        instructions: operations.len(),
        simple_arithmetic: true,
        ..Default::default()
    };
    for (i, op) in operations.iter().enumerate() {
        let op = op.operation();
        profile.instruction(op);
        let mut length = 1;
        op.visit_input_registers(|reg| {
            let id = reg.index();
            length = length.max(depth[id] + 1);
            profile.edges += 1;
            profile.reuses += u64::from(std::mem::replace(&mut seen[id], true));
        });
        live.release(expired[i]);
        profile.dependency_depth = profile.dependency_depth.max(length);
        op.visit_output_registers(|reg| {
            let id = reg.index();
            depth[id] = length;
            if let Some(last) = program.register_last_reads()[id] {
                let loaded = matches!(op, Op::Load { .. });
                live.update(&types[id], loaded);
                expired[last].update(&types[id], loaded);
            }
        });
        profile.observe(live);
    }
    profile
}
