use crate::{LinearOp as Op, ScalarProgramBlock, SolvePureCallTable, TensorIndex, TensorInputKind};

pub(super) fn outputs(
    table: &SolvePureCallTable,
    block: &ScalarProgramBlock,
    y: &[bool],
    p: &[bool],
) -> Option<Vec<bool>> {
    let mut outputs = Vec::new();
    for program in block.programs() {
        outputs.extend(program_outputs(table, program, y, p)?);
    }
    Some(outputs)
}

/// Whether each output of `program` is settled under `y` and `p`.
///
/// A settled output is also one whose evaluation has a settled outcome: an
/// execution obligation of the program (a checked call's guard, an operation
/// that can fault, a fold that holds either) that reads an unsettled value
/// leaves every output unsettled, even when no output uses its result, since
/// the runtime evaluates the program where its guard can fail and a
/// partition that keeps it static never does.
pub(in crate::fmi) fn program_outputs(
    table: &SolvePureCallTable,
    program: &[Op],
    y: &[bool],
    p: &[bool],
) -> Option<Vec<bool>> {
    outputs_in_mode(table, program, y, p, None)
}

/// Only the accepted-step observer knows that the initialization flag is
/// clear. All other callers must account for both modes.
pub(super) fn outputs_in_mode(
    table: &SolvePureCallTable,
    program: &[Op],
    y: &[bool],
    p: &[bool],
    initial_flag: Option<usize>,
) -> Option<Vec<bool>> {
    let mut obligations = true;
    let mut outputs = region_outputs(table, program, y, p, initial_flag, &[], &mut obligations)?;
    if !obligations {
        outputs.fill(false);
    }
    Some(outputs)
}

/// [`program_outputs`] of a program whose function-conditional capture loads
/// read `captures`; `obligations` is cleared by an execution obligation that
/// reads an unsettled value.
fn region_outputs(
    table: &SolvePureCallTable,
    program: &[Op],
    y: &[bool],
    p: &[bool],
    initial_flag: Option<usize>,
    captures: &[bool],
    obligations: &mut bool,
) -> Option<Vec<bool>> {
    let mut outputs = Vec::new();
    let mut registers = Vec::new();
    for (index, op) in program.iter().enumerate() {
        let end = op
            .dst_register()
            .map_or(0, |dst| dst as usize + op.dst_register_count());
        registers.resize(registers.len().max(end), false);
        match op {
            Op::LoadFunctionConditionalCapture { dst, index } => {
                registers[*dst as usize] = *captures.get(*index)?;
            }
            Op::LoadFunctionConditionalCaptureRange {
                dst_start,
                index_start,
                count,
            } => registers
                .get_mut(*dst_start as usize..*dst_start as usize + count)?
                .copy_from_slice(captures.get(*index_start..*index_start + count)?),
            Op::FunctionConditional {
                dst_start,
                capture_start,
                program,
            } => {
                // Every reachable region must settle over the captures.
                let inner = registers
                    .get(*capture_start as usize..*capture_start as usize + program.capture_count)?
                    .to_vec();
                // Whether an arm's obligation runs depends on the captured
                // condition values.
                if crate::structural_pattern::conditional_obligation(program) {
                    *obligations &= inner.iter().all(|value| *value);
                }
                let mut settled = true;
                for region in program
                    .arms
                    .iter()
                    .flat_map(|arm| {
                        let initial_only = initial_flag.is_some_and(|flag| {
                            crate::parameter_reads::scalar_parameter_output(&arm.condition)
                                == Some(flag)
                        });
                        std::iter::once(&arm.condition)
                            .chain((!initial_only).then_some(&arm.result))
                    })
                    .chain(std::iter::once(&program.fallback))
                {
                    settled &=
                        region_outputs(table, region, y, p, initial_flag, &inner, obligations)?
                            .iter()
                            .all(|value| *value);
                }
                registers
                    .get_mut(*dst_start as usize..*dst_start as usize + program.result_count)?
                    .fill(settled);
            }
            _ => {
                *obligations &= obligation_settled(op, index, &registers);
                transfer(table, op, &mut registers, y, p, &mut outputs)?;
            }
        }
    }
    Some(outputs)
}

/// Whether what `op`'s execution obligations read is settled in `registers`
/// (before `op` writes its results). A call's guard reads the arguments its
/// owner's execution reads name; another operation that can fault reads its
/// register operands; a fold holding an obligation is not analysed here.
fn obligation_settled(op: &Op, index: usize, registers: &[bool]) -> bool {
    match op {
        Op::PureCall {
            input_starts, site, ..
        } => site.execution_reads().iter().all(|&input| {
            let (Some(&start), Some(value_type)) =
                (input_starts.get(input), site.inputs().get(input))
            else {
                return false;
            };
            registers
                .get(start as usize..start as usize + value_type.scalar_count() as usize)
                .is_some_and(|values| values.iter().all(|value| *value))
        }),
        Op::FunctionFold { program, .. }
        | Op::GuardedFunctionFold { program, .. }
        | Op::StoreOutputFunctionFold { program, .. } => {
            !crate::structural_pattern::fold_obligation(program)
                && crate::ScalarProgramRegisterFlow::op_reads_only(op, index, registers)
        }
        Op::StoreOutput { .. } | Op::StoreOutputRange { .. } => true,
        _ if op.fault_class().is_prunable() => true,
        _ => crate::ScalarProgramRegisterFlow::op_reads_only(op, index, registers),
    }
}

/// Settle a runtime-indexed load from a packed register range: a runtime
/// subscript may select any element, so every element and every runtime index
/// must be settled.
fn indexed_register(op: &Op, r: &mut [bool]) -> Option<()> {
    let Op::LoadIndexedRegister {
        dst,
        base,
        stride,
        dimensions,
        indices,
    } = op
    else {
        return None;
    };
    let count = dimensions
        .iter()
        .map(|extent| *extent as usize)
        .product::<usize>();
    let mut settled = true;
    for element in 0..count {
        settled &= *r.get(*base as usize + element * stride)?;
    }
    for index in indices {
        if let TensorIndex::Runtime(register) = index {
            settled &= *r.get(*register as usize)?;
        }
    }
    *r.get_mut(*dst as usize)? = settled;
    Some(())
}

fn transfer(
    table: &SolvePureCallTable,
    op: &Op,
    r: &mut [bool],
    y: &[bool],
    p: &[bool],
    outputs: &mut Vec<bool>,
) -> Option<()> {
    match op {
        Op::PureCallObservation {
            dst_start,
            input_starts,
            site,
        } => {
            observation(table, r, *dst_start, input_starts, site)?;
        }
        Op::Const { dst, .. } => r[*dst as usize] = true,
        Op::LoadY { dst, index } => r[*dst as usize] = *y.get(*index)?,
        Op::LoadP { dst, index } => r[*dst as usize] = *p.get(*index)?,
        Op::LoadTime { dst } => r[*dst as usize] = false,
        Op::Move { dst, src } => r[*dst as usize] = r[*src as usize],
        Op::Unary { dst, arg, .. } => r[*dst as usize] = r[*arg as usize],
        Op::Binary { dst, lhs, rhs, .. } | Op::Compare { dst, lhs, rhs, .. } => {
            r[*dst as usize] = r[*lhs as usize] && r[*rhs as usize]
        }
        Op::Select {
            dst,
            cond,
            if_true,
            if_false,
        } => r[*dst as usize] = r[*cond as usize] && r[*if_true as usize] && r[*if_false as usize],
        Op::TensorLoad {
            dst_start,
            input,
            input_start,
            count,
            lanes: 1,
            ..
        } => {
            let source = match input {
                TensorInputKind::Y => y,
                TensorInputKind::P => p,
            };
            r.get_mut(*dst_start as usize..*dst_start as usize + count)?
                .copy_from_slice(source.get(*input_start..*input_start + count)?);
        }
        Op::PureCall {
            dst_start,
            input_starts,
            site,
        } => {
            pure_call(table, r, *dst_start, input_starts, site)?;
        }
        Op::LoadIndexedRegister { .. } => indexed_register(op, r)?,
        Op::TensorBinary {
            dst_start,
            lhs_start,
            rhs_start,
            count,
            lhs_stride,
            rhs_stride,
            lanes: 1,
            ..
        } => {
            for i in 0..*count {
                r[*dst_start as usize + i] = r[*lhs_start as usize + i * lhs_stride]
                    && r[*rhs_start as usize + i * rhs_stride];
            }
        }
        // Each element of a literal power reads its source element alone.
        Op::TensorIntegerPower {
            dst_start: dst,
            src_start: src,
            count,
            lanes: 1,
            ..
        } => copy_elements(r, *src as usize, *dst as usize, *count)?,
        // Every filled element repeats the value lanes.
        Op::TensorFill {
            dst_start,
            value_start,
            count,
            lanes,
        } => {
            let start = *value_start as usize;
            let stable = r.get(start..start + lanes)?.iter().all(|v| *v);
            let start = *dst_start as usize;
            r.get_mut(start..start + count * lanes)?.fill(stable);
        }
        Op::MatrixMultiply { .. }
        | Op::TensorCross { .. }
        | Op::TensorConcatenate { .. }
        | Op::TensorTranspose { .. } => tensor_kernel(op, r)?,
        Op::StoreOutput { src } => outputs.push(r[*src as usize]),
        Op::StoreOutputRange {
            start,
            count,
            stride,
        } => {
            for i in 0..*count {
                outputs.push(*r.get(*start as usize + i * stride)?);
            }
        }
        _ => {
            let dst = op.dst_register()? as usize;
            r.get_mut(dst..dst + op.dst_register_count())?.fill(false);
        }
    }
    Some(())
}

/// Element `i` of `dst..dst + count` takes element `i` of `src..`, or `None`
/// when either range leaves the dependency vector.
fn copy_elements(r: &mut [bool], src: usize, dst: usize, count: usize) -> Option<()> {
    let (source_end, destination_end) = (src.checked_add(count)?, dst.checked_add(count)?);
    (source_end <= r.len() && destination_end <= r.len())
        .then(|| r.copy_within(src..source_end, dst))
}

fn pure_call(
    table: &SolvePureCallTable,
    registers: &mut [bool],
    destination: crate::Reg,
    starts: &[crate::Reg],
    site: &crate::SolvePureCallSite,
) -> Option<()> {
    let inputs = starts
        .iter()
        .zip(site.inputs())
        .map(|(start, ty)| {
            registers
                .get(*start as usize..*start as usize + ty.scalar_count() as usize)
                .map(|values| values.iter().all(|value| *value))
        })
        .collect::<Option<Vec<_>>>()?;
    let owner = table.owner(site.owner())?;
    let values = super::typed_dependencies::owner_outputs(table, owner, &inputs);
    let mut start = destination as usize;
    for (value, output) in values.iter().zip(owner.outputs()) {
        let end = start + output.value_type().scalar_count() as usize;
        registers.get_mut(start..end)?.fill(*value);
        start = end;
    }
    Some(())
}

fn observation(
    table: &SolvePureCallTable,
    registers: &mut [bool],
    destination: crate::Reg,
    starts: &[crate::Reg],
    site: &crate::SolveAssertionObservationSite,
) -> Option<()> {
    if !site.matches_table(table) || starts.len() != site.value_site().inputs().len() {
        return None;
    }
    let settled = starts.iter().zip(site.value_site().inputs()).try_fold(
        true,
        |settled, (start, value_type)| {
            let range = registers
                .get(*start as usize..*start as usize + value_type.scalar_count() as usize)?;
            Some(settled && range.iter().all(|value| *value))
        },
    )?;
    registers
        .get_mut(destination as usize..destination as usize + site.output_scalar_count())?
        .fill(settled);
    Some(())
}

/// Whole-tensor kernels: every result element is settled exactly when every
/// element of every operand range is.
fn tensor_kernel(op: &Op, r: &mut [bool]) -> Option<()> {
    match op {
        Op::MatrixMultiply {
            dst_start,
            lhs_start,
            rhs_start,
            rows,
            inner,
            columns,
            lanes,
        } => {
            let sources = [
                (*lhs_start, rows * inner * lanes),
                (*rhs_start, inner * columns * lanes),
            ];
            settle_from_ranges(r, &sources, *dst_start, rows * columns * lanes)
        }
        Op::TensorCross {
            dst_start,
            lhs_start,
            rhs_start,
            lanes,
        } => {
            let sources = [(*lhs_start, 3 * lanes), (*rhs_start, 3 * lanes)];
            settle_from_ranges(r, &sources, *dst_start, 3 * lanes)
        }
        Op::TensorConcatenate {
            dst_start,
            sources,
            dimensions,
            lanes,
            ..
        } => {
            let extent = |dimensions: &[u32]| {
                dimensions
                    .iter()
                    .fold(*lanes, |count, extent| count * *extent as usize)
            };
            let ranges = sources
                .iter()
                .map(|source| (source.start, extent(&source.dimensions)))
                .collect::<Vec<_>>();
            settle_from_ranges(r, &ranges, *dst_start, extent(dimensions))
        }
        Op::TensorTranspose {
            dst_start,
            src_start,
            rows,
            columns,
            element_width,
            lanes,
        } => {
            let width = element_width.checked_mul(*lanes)?;
            let count = rows.checked_mul(*columns)?.checked_mul(width)?;
            let src = *src_start as usize;
            let dst = *dst_start as usize;
            let values = r.get(src..src.checked_add(count)?)?.to_vec();
            for (index, value) in r
                .get_mut(dst..dst.checked_add(count)?)?
                .iter_mut()
                .enumerate()
            {
                let source = crate::structural_pattern::transpose_source_offset(
                    index, *rows, *columns, width,
                );
                *value = values[source];
            }
            Some(())
        }
        _ => None,
    }
}

/// Mark `count` registers from `dst` settled exactly when every register of
/// every `(start, count)` source range is settled.
fn settle_from_ranges(
    r: &mut [bool],
    sources: &[(crate::Reg, usize)],
    dst: crate::Reg,
    count: usize,
) -> Option<()> {
    let mut settled = true;
    for (start, width) in sources {
        let start = *start as usize;
        settled &= r.get(start..start + width)?.iter().all(|value| *value);
    }
    let dst = dst as usize;
    r.get_mut(dst..dst + count)?.fill(settled);
    Some(())
}

/// Why no dependency order exists.
pub(in crate::fmi) enum OrderError {
    /// A program holds an operation the dependence analysis does not model.
    Unsupported,
    /// A program reads a value nothing settles (time, a state, an input, or a
    /// cycle).
    Unsettled,
}

/// The order in which `candidates` (indices into `programs`) can each be
/// evaluated once from settled values, grouped into dependency levels: a
/// program joins the first level at which every output it computes is settled
/// under `p`, and its `outputs` settle for the levels after it. Returns the
/// order and the number of levels, which is the number of repeated
/// simultaneous sweeps that settle every program from arbitrary values.
pub(in crate::fmi) fn dependency_order(
    table: &SolvePureCallTable,
    programs: &[Vec<Op>],
    candidates: &[usize],
    outputs: &[Vec<usize>],
    y: &[bool],
    p: &mut [bool],
) -> Result<(Vec<usize>, usize), OrderError> {
    let mut pending = candidates.to_vec();
    let mut order = Vec::with_capacity(pending.len());
    let mut levels = 0;
    while !pending.is_empty() {
        let first = order.len();
        let mut waiting = Vec::new();
        for index in pending {
            let settled =
                program_outputs(table, &programs[index], y, p).ok_or(OrderError::Unsupported)?;
            if settled.iter().all(|value| *value) {
                order.push(index);
            } else {
                waiting.push(index);
            }
        }
        if order.len() == first {
            return Err(OrderError::Unsettled);
        }
        for index in &order[first..] {
            outputs[*index].iter().for_each(|target| p[*target] = true);
        }
        levels += 1;
        pending = waiting;
    }
    Ok((order, levels))
}
