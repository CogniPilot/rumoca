//! Pull back through a typed call using its construction-issued directional body.
//! A single basis seed at a time keeps the local Jacobian implicit. The outer
//! program still visits each call site once on the reverse sweep.
use super::{EvalSolveError, Reg, add_adj, unsupported};
use crate::{
    RowEvalContext, TypedValue, checked_scalar_payload_value, eval_pure_call_directional_payload,
    eval_pure_call_payload, invalid_row, pure_call_execution, typed_program,
};
use rumoca_ir_solve::{SolvePureCallSite, SolveScalarType, SolveValueType};

pub(super) fn admitted(dst: Reg, starts: &[Reg], site: &SolvePureCallSite) -> bool {
    let Some(count) = site.output_scalar_count() else {
        return false;
    };
    site.directional().is_some()
        && starts.len() == site.inputs().len()
        && starts.iter().zip(site.inputs()).all(|(&start, ty)| {
            u64::from(start) + u64::from(ty.scalar_count()) <= u64::from(dst)
                || u64::from(dst) + count as u64 <= u64::from(start)
        })
}

pub(super) fn forward(
    dst: Reg,
    starts: &[Reg],
    site: &SolvePureCallSite,
    context: RowEvalContext<'_>,
    regs: &mut [f64],
) -> Result<(), EvalSolveError> {
    if !admitted(dst, starts, site) {
        return Err(unsupported(
            "reverse pure call requires disjoint results and a directional owner",
        ));
    }
    let values = eval_pure_call_payload(context, site, starts, |r| Ok(regs[r as usize]))?;
    regs[dst as usize..dst as usize + values.len()].copy_from_slice(&values);
    Ok(())
}

struct Arguments {
    values: Vec<f64>,
    starts: Vec<Reg>,
    seeds: Vec<(usize, Reg)>,
}

impl Arguments {
    fn pack(
        site: &SolvePureCallSite,
        starts: &[Reg],
        regs: &[f64],
    ) -> Result<Self, EvalSolveError> {
        let mut args = Self {
            values: vec![],
            starts: vec![],
            seeds: vec![],
        };
        for (&start, ty) in starts.iter().zip(site.inputs()) {
            let count = ty.scalar_count() as usize;
            args.begin_argument()?;
            args.values
                .extend_from_slice(&regs[start as usize..start as usize + count]);
            if !matches!(ty.element_type(), SolveScalarType::Real { .. }) {
                continue;
            }
            args.begin_argument()?;
            for i in 0..count {
                args.seeds.push((args.values.len(), start + i as Reg));
                args.values.push(0.0);
            }
        }
        Ok(args)
    }

    fn begin_argument(&mut self) -> Result<(), EvalSolveError> {
        self.starts.push(
            Reg::try_from(self.values.len())
                .map_err(|_| unsupported("directional call arguments exceed register range"))?,
        );
        Ok(())
    }
}

pub(super) fn reverse(
    dst: Reg,
    starts: &[Reg],
    site: &SolvePureCallSite,
    context: RowEvalContext<'_>,
    regs: &[f64],
    adj: &mut [f64],
    untaken: &mut [bool],
) -> Result<(), EvalSolveError> {
    let directional = site
        .directional()
        .ok_or_else(|| unsupported("missing directional call owner"))?;
    let mut weights = Vec::new();
    let mut cotangents = Vec::with_capacity(site.outputs().len());
    let mut primal = dst as usize;
    let mut dual = 0;
    let mut unselected = false;
    for out in site.outputs() {
        let width = out.value_type().scalar_count() as usize;
        dual += width;
        let mut cotangent = Vec::with_capacity(width);
        for i in 0..width {
            let weight = std::mem::take(&mut adj[primal + i]);
            unselected |= std::mem::take(&mut untaken[primal + i]);
            cotangent.push(weight);
            if out.carries_tangent() && weight != 0.0 {
                weights.push((dual + i, weight));
            }
        }
        cotangents.push(out.carries_tangent().then_some(cotangent));
        primal += width;
        if out.carries_tangent() {
            dual += width;
        }
    }
    // One reverse evaluation, where the callee has a reverse form. An output
    // marked untaken must pass nothing back, while the reverse form would
    // pull its zero cotangent back as 0 times its partial (NaN where the
    // partial overflows), so such a call keeps the column sweep, which skips
    // zero weights. An output that is merely unused still pulls back 0 times
    // its partial, as the inline scalar sweep does.
    if !weights.is_empty()
        && !unselected
        && let Some(gradient) =
            reverse_payload(context, site, starts, |r| Ok(regs[r as usize]), &cotangents)?
    {
        let mut values = gradient.into_iter();
        for (&start, ty) in starts.iter().zip(site.inputs()) {
            if !matches!(ty.element_type(), SolveScalarType::Real { .. }) {
                continue;
            }
            for i in 0..ty.scalar_count() {
                let value = values
                    .next()
                    .ok_or_else(|| unsupported("reverse call returned too few cotangents"))?;
                add_adj(adj, start + i as Reg, value);
            }
        }
        return Ok(());
    }
    let mut args = Arguments::pack(site, starts, regs)?;
    for (slot, r) in args.seeds {
        if weights.is_empty() {
            if unselected && adj[r as usize] == 0.0 {
                untaken[r as usize] = true;
            }
            continue;
        }
        args.values[slot] = 1.0;
        let column =
            eval_pure_call_directional_payload(context, directional, &args.starts, |index| {
                Ok(args.values[index as usize])
            })?;
        args.values[slot] = 0.0;
        let contribution = weights.iter().map(|&(i, w)| w * column[i]).sum();
        add_adj(adj, r, contribution);
    }
    Ok(())
}

/// The input cotangents of one call from its construction-issued reverse
/// owner, in one evaluation where the directional sweep takes one per input
/// scalar. `cotangents` holds each output's cotangent (none for an output
/// that carries no tangent). The result is each Real input's cotangent,
/// flattened in input order, or none when the owner has no reverse form.
fn reverse_payload(
    context: RowEvalContext<'_>,
    site: &SolvePureCallSite,
    input_starts: &[Reg],
    mut read: impl FnMut(Reg) -> Result<f64, EvalSolveError>,
    cotangents: &[Option<Vec<f64>>],
) -> Result<Option<Vec<f64>>, EvalSolveError> {
    let Some(table) = context.pure_calls else {
        return Ok(None);
    };
    if !table.matches_site(site)
        || input_starts.len() != site.inputs().len()
        || cotangents.len() != site.outputs().len()
    {
        return Err(invalid_row("pure-call site does not match its model owner"));
    }
    let Some(owner) = table
        .owner(site.owner())
        .filter(|owner| owner.reverse().is_some())
    else {
        return Ok(None);
    };
    let provenance = Some(owner.provenance());
    let typed = |start: Reg,
                 value_type: &SolveValueType,
                 read: &mut dyn FnMut(Reg) -> Result<f64, EvalSolveError>|
     -> Result<TypedValue, EvalSolveError> {
        let elements = (0..value_type.scalar_count() as usize)
            .map(|offset| {
                pure_call_execution::read_input_element(start, offset, value_type, &mut &mut *read)
                    .map_err(|error| error.with_source_span(provenance))
            })
            .collect::<Result<Vec<_>, _>>()?;
        TypedValue::construct(value_type.clone(), elements)
            .map_err(|error| invalid_row(error.to_string()))
    };
    let mut arguments = Vec::with_capacity(input_starts.len() + cotangents.len());
    for (&start, value_type) in input_starts.iter().zip(site.inputs()) {
        arguments.push(typed(start, value_type, &mut read)?);
    }
    for (output, cotangent) in site.outputs().iter().zip(cotangents) {
        if !output.carries_tangent() {
            continue;
        }
        let values = cotangent
            .as_deref()
            .ok_or_else(|| invalid_row("reverse call is missing an output cotangent"))?;
        arguments.push(typed(0, output.value_type(), &mut |r| {
            Ok(values[r as usize])
        })?);
    }
    let results = typed_program::eval_pure_call_reverse(table, owner.id(), &arguments)
        .map_err(EvalSolveError::from)?;
    let mut flattened = Vec::new();
    for value in results.iter().skip(site.outputs().len()) {
        for &element in value.elements() {
            flattened.push(
                checked_scalar_payload_value(element)
                    .map_err(|error| error.with_source_span(provenance))?,
            );
        }
    }
    Ok(Some(flattened))
}
