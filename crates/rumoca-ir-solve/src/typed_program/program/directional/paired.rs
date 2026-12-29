// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! An opt-in floating-point schedule for forward sweeps. Rebuild from
//! the same primal owners so control flow and the dependency closure
//! stay intact. Only the grouping of tangent arithmetic changes.

use super::pointwise::{load_indices, tensor_domain};
use super::*;
use crate::typed_program::{SolvePureCallOwnerId, SolvePureCallTable};

impl SolvePureCallTable {
    /// Reissue an admitted directional body with paired product terms.
    /// Callers must use the same schedule for every callee in its closure.
    /// This is an execution choice, never a replacement for the canonical
    /// directional owner used for structural analysis and wire replay.
    pub fn paired_directional_body(
        &self,
        id: SolvePureCallOwnerId,
    ) -> Result<Option<TypedProgram>, SolveProgramConstructionError> {
        let Some(owner) = self.owner(id) else {
            return Ok(None);
        };
        let Some(directional) = owner.directional() else {
            return Ok(None);
        };
        let locations: Vec<_> = directional_output_locations(owner.outputs()).collect();
        derive_program(
            owner.body(),
            owner.inputs().len(),
            owner.outputs().len(),
            SolvePureCallTableView::directional(&self.owners()[..id.index() as usize]),
            DirectionalContext {
                outputs: directional.outputs(),
                locations: &locations,
                paired: true,
            },
            None,
        )
        .map(Some)
    }
}

/// Group the two product-rule terms at each contraction index. An outer
/// map covers result axes and a single fold carries the inner sum, even
/// for long vectors. Scalar results need only the fold.
pub(super) fn contraction<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    factors: [ProgramRegister<'p>; 4],
    shape: [&SolveValueType; 3],
    provenance: Span,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let [left, right, result] = shape;
    let axes = Axes {
        row: left.dimensions().len() == 2,
        column: right.dimensions().len() == 2,
        inner: right.dimensions()[0],
    };
    let scalar = SolveValueType::scalar(result.element_type());
    if result.dimensions().is_empty() {
        return axes.sum(builder, &factors, &scalar, provenance);
    }
    builder.map(
        tensor_domain(result.dimensions()),
        &factors,
        scalar.clone(),
        provenance,
        |builder, captures, binders, out| {
            let mut inputs = load_indices(builder, captures, provenance)?;
            inputs.extend(load_indices(builder, binders, provenance)?);
            let value = axes.sum(builder, &inputs, &scalar, provenance)?;
            builder.store(out, value, provenance)
        },
    )
}

struct Axes {
    row: bool,
    column: bool,
    inner: u32,
}

impl Axes {
    fn sum<'p>(
        &self,
        builder: &mut TypedProgramBuilder<'p>,
        captures: &[ProgramRegister<'p>],
        scalar: &SolveValueType,
        provenance: Span,
    ) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
        let zero = DirectionalArithmetic::dense(builder).zero(scalar, provenance)?;
        let result = builder.fold(
            tensor_domain(&[self.inner]),
            &[zero],
            captures,
            provenance,
            |builder, state, slots, binders, out| {
                let k = builder.load(binders[0], provenance)?;
                let mut left = Vec::with_capacity(2);
                let mut right = vec![k];
                if self.row {
                    left.push(builder.load(slots[4], provenance)?);
                }
                left.push(k);
                if self.column {
                    right.push(builder.load(slots[4 + usize::from(self.row)], provenance)?);
                }
                let mut element = |i: usize, indices: &[_]| {
                    let value = builder.load(slots[i], provenance)?;
                    builder.project_element_dynamic(value, indices, provenance)
                };
                let x = [element(0, &left)?, element(1, &left)?];
                let y = [element(2, &right)?, element(3, &right)?];
                let term = product(builder, x, y, provenance)?;
                let prior = builder.load(state[0], provenance)?;
                let next = builder.binary(SolveBinaryOperator::Add, prior, term, provenance)?;
                builder.store(out[0], next, provenance)
            },
        )?;
        Ok(result[0])
    }
}

pub(super) fn product<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    [a, da]: [ProgramRegister<'p>; 2],
    [b, db]: [ProgramRegister<'p>; 2],
    provenance: Span,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let second = builder.binary(SolveBinaryOperator::Multiply, a, db, provenance)?;
    let terms = builder.native(NativeBody::FusedMultiplyAdd, &[da, b, second], provenance)?;
    Ok(terms[0])
}
