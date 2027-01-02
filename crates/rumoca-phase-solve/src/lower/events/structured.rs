mod selected_indices;

use super::*;
use std::collections::HashMap;

pub(super) fn lower_discrete_value_owners<'dae>(
    view: dae::DaeView<'dae>,
    layout: &EventCompilationContext<'_, 'dae>,
    clocks: &LoweredClocks<'dae>,
    rows: &mut DiscreteRows<'dae>,
) -> Result<(), LowerError> {
    for index in 0..view.discrete_value_owner_count() {
        let id = view
            .discrete_value_owner_id(index)
            .expect("dense B.1c owner identity resolves");
        let owner = view
            .discrete_value_owner(id)
            .expect("checked B.1c owner resolves");
        if layout.receipts.owns(index) {
            continue;
        }
        let first = owner
            .branches()
            .get(0)
            .expect("checked B.1c owner has a nonempty branch set");
        if owner.structure().is_some() {
            lower_structured_discrete_value_owner(view, layout, clocks, rows, owner)?;
            continue;
        }
        let tick = owner
            .targets()
            .iter()
            .find_map(|target| clocks.variable_trigger(dae::VariableId::from(target)));
        match (first.activation(), tick) {
            (_, Some(_)) if owner.observed() => {
                return Err(LowerError::contract(
                    "an observed B.1c owner must not be clock-triggered",
                    owner.provenance().span(),
                ));
            }
            (_, Some(tick)) => {
                lower_triggered_discrete_value_owner(view, layout, clocks, rows, owner, tick)?;
            }
            (dae::DiscreteBranchActivation::Always, None) => {
                lower_unconditional_discrete_value_owner(view, layout, clocks, rows, owner)?;
            }
            (dae::DiscreteBranchActivation::When { .. }, _) => {
                lower_conditional_discrete_value_owner(view, layout, clocks, rows, owner)?;
            }
        }
    }
    Ok(())
}

/// Lowers an always-active B.1c owner (`Integer`/`Boolean`/enumeration discretes).
///
/// A clocked partition can own such a target without any `when`: MLS §16.5 makes every
/// equation of a clocked partition active exactly on its partition's clock ticks, so
/// `counter = previous(counter) + 1` is an unconditional equation whose target carries a
/// clock ownership. The row therefore has to be compiled *under* that clock — the same
/// treatment [`lower_unconditional_discrete_real`] gives a clocked discrete `Real` — so
/// that `previous(...)` resolves against its owning schedule and the row is scheduled on
/// its clock's ticks instead of on every event.
// SPEC_0021: Exception - exhaustive top-level lowering of one unconditional B.1c owner.
#[allow(clippy::too_many_lines)]
fn lower_unconditional_discrete_value_owner<'dae>(
    view: dae::DaeView<'dae>,
    layout: &EventCompilationContext<'_, 'dae>,
    clocks: &LoweredClocks<'dae>,
    rows: &mut DiscreteRows<'dae>,
    owner: dae::DiscreteValueOwnerView<'dae>,
) -> Result<(), LowerError> {
    let branch = owner
        .branches()
        .get(0)
        .expect("checked unconditional B.1c owner has one branch");
    debug_assert_eq!(owner.branches().len(), 1);
    let owner_values = owner
        .targets()
        .iter()
        .zip(branch.values().iter())
        .map(|(target, (value, provenance))| {
            let variable = dae::VariableId::from(target);
            let clock = clocks.variable_owner(variable);
            let sampled = clocks.variable_is_sampled(variable);
            let expression = view
                .expression(value)
                .expect("checked B.1c value expression resolves");
            (
                target,
                value,
                provenance.span(),
                variable,
                clock,
                sampled,
                expression
                    .value_type()
                    .scalar_count()
                    .expect("checked B.1c value scalar capacity"),
            )
        })
        .collect::<Vec<_>>();
    let total_outputs = owner_values.iter().map(|entry| entry.6).sum::<usize>();
    // SPEC_0022 EXPR-012: an observed owner's rows are unclocked scalar rows
    // refreshed at every output point.
    if owner.observed() && owner_values.iter().any(|entry| entry.4.is_some()) {
        return Err(LowerError::contract(
            "an observed B.1c owner must not be clock-owned",
            owner.provenance().span(),
        ));
    }
    // Family fusion is restored: a multi-variable owner keeps its single
    // program whenever no member observes another member on the tick. Where a
    // member *does* observe another, the members stay separate producers and
    // the SOLVE-C57 issued order sequences them.
    let fusable = || -> Result<bool, LowerError> {
        Ok(SameTickExchange::new(
            &owner_values
                .iter()
                .map(|entry| {
                    Ok(SameTickExchangeMember {
                        event_reads: None,
                        targets: vec![entry.3.index()],
                        entry_reads: BTreeSet::new(),
                        reads: if entry.5 {
                            BTreeSet::new()
                        } else {
                            rows.same_tick_definitions.read_closure(
                                view,
                                std::slice::from_ref(&entry.1),
                                &[],
                            )?
                        },
                    })
                })
                .collect::<Result<Vec<_>, LowerError>>()?,
        )
        .all_fusable())
    };
    if let Some((clock_id, solve_clock)) = owner_values.first().and_then(|entry| entry.4)
        && total_outputs > 1
        && fusable()?
        && owner_values
            .iter()
            .all(|entry| entry.4 == Some((clock_id, solve_clock)) && entry.5 == owner_values[0].5)
    {
        let sampled = owner_values[0].5;
        let program = layout
            .scalar_compiler(view, None)
            .clocked_aggregate_programs(
                clock_id,
                owner_values.iter().map(|entry| entry.1),
                sampled,
            )?;
        let mut outputs = Vec::with_capacity(total_outputs);
        for &(_, value, span, variable, _, _, scalar_count) in &owner_values {
            let pre_mode = expression_pre_mode(view, value, sampled);
            for scalar in 0..scalar_count {
                let target = variable_scalar_slot(layout, variable.index(), scalar, span)?;
                outputs.push((variable, target, pre_mode));
            }
        }
        let start_row = rows.targets.len();
        rows.record_clocked_producer(
            PendingClockedStep::ScalarRows {
                start_row,
                count: outputs.len(),
            },
            solve_clock,
            owner_values.iter().map(|entry| entry.3).collect(),
            if sampled {
                Vec::new()
            } else {
                owner_values.iter().map(|entry| entry.1).collect()
            },
            Vec::new(),
            owner_values[0].2,
        );
        return rows.push_owner_group(
            program,
            &outputs,
            owner_values[0].2,
            solve::DiscreteRowRole::Equation,
            Some(solve_clock),
        );
    }
    let projected = if owner_values
        .iter()
        .any(|entry| entry.0.scalar_selection().is_some())
    {
        vec![false; owner_values.len()]
    } else {
        lower_call_projection_values(
            view,
            layout,
            rows,
            owner.observed(),
            &owner_values
                .iter()
                .map(|entry| CallProjectionValue {
                    value: entry.1,
                    span: entry.2,
                    variable: entry.3,
                    scalar_count: entry.6,
                    unclocked: entry.4.is_none(),
                })
                .collect::<Vec<_>>(),
        )?
    };
    for (index, (target, value, span, variable, clock, sampled, scalar_count)) in
        owner_values.into_iter().enumerate()
    {
        if projected[index] {
            continue;
        }
        if let Some((clock_id, solve_clock)) = clock
            && scalar_count > 1
        {
            let compiler = layout.scalar_compiler(view, None);
            let program = if sampled {
                compiler.sampled_aggregate_program(clock_id, value)?
            } else {
                compiler.clocked_aggregate_program(clock_id, value)?
            };
            let targets = (0..scalar_count)
                .map(|scalar| {
                    variable_scalar_slot(
                        layout,
                        target.index(),
                        target.scalar_selection().unwrap_or(0) as usize + scalar,
                        span,
                    )
                })
                .collect::<Result<Vec<_>, _>>()?;
            let start_row = rows.targets.len();
            rows.record_clocked_producer(
                PendingClockedStep::ScalarRows {
                    start_row,
                    count: targets.len(),
                },
                solve_clock,
                vec![variable],
                if sampled { Vec::new() } else { vec![value] },
                Vec::new(),
                span,
            );
            rows.push_contiguous_group(
                program,
                variable,
                &targets,
                ContiguousGroupMetadata {
                    span,
                    role: solve::DiscreteRowRole::Equation,
                    pre_mode: expression_pre_mode(view, value, sampled),
                    clock_owner: Some(solve_clock),
                },
            )?;
            continue;
        }
        let first_row = rows.targets.len();
        for scalar in 0..scalar_count {
            let program = match clock {
                Some((clock, _)) if sampled => layout
                    .scalar_compiler(view, None)
                    .sampled_program(clock, value, scalar)?,
                Some((clock, _)) => layout
                    .scalar_compiler(view, None)
                    .clocked_program(clock, value, scalar)?,
                None => layout
                    .discrete_scalar_compiler(view, None)
                    .program(value, scalar)?,
            };
            let target = variable_scalar_slot(
                layout,
                target.index(),
                target.scalar_selection().unwrap_or(0) as usize + scalar,
                span,
            )?;
            rows.claim_scalar_event_owner(variable, target, span)?;
            let pre_mode = expression_pre_mode(view, value, sampled);
            if clock.is_none() && pre_mode == solve::DiscreteEventPreMode::FollowCurrent {
                rows.push_root_refresh_candidate(program.clone(), span, target);
            }
            if owner.observed() {
                rows.observed_rows.push(rows.targets.len());
            }
            rows.push(
                program,
                span,
                target,
                solve::DiscreteRowRole::Equation,
                pre_mode,
                clock.map(|(_, solve)| solve),
            );
        }
        if let Some((_, clock_owner)) = clock {
            rows.record_clocked_producer(
                PendingClockedStep::ScalarRows {
                    start_row: first_row,
                    count: scalar_count,
                },
                clock_owner,
                vec![variable],
                if sampled { Vec::new() } else { vec![value] },
                Vec::new(),
                span,
            );
        }
    }
    Ok(())
}

/// One value of an unconditional B.1c owner, as the call-projection lowering reads it.
struct CallProjectionValue<'dae> {
    value: dae::ExprId<'dae>,
    span: Span,
    variable: dae::VariableId<'dae>,
    scalar_count: usize,
    unclocked: bool,
}

/// Lower the unclocked values that project one pure call occurrence together.
///
/// A call occurrence is one evaluation of its callee. The values of an owner
/// that read fields of the same occurrence are therefore one program that
/// evaluates the call once and stores every projected scalar, wherever the
/// values sit in the owner; a row program per scalar would evaluate the callee
/// once per scalar. A program that calls a typed pure function reads storage
/// the root-refresh dependency proof does not model, so these rows are never
/// root-refresh candidates and need no per-scalar program for one.
///
/// Returns, per value, whether it was lowered here.
fn lower_call_projection_values<'dae>(
    view: dae::DaeView<'dae>,
    layout: &EventCompilationContext<'_, 'dae>,
    rows: &mut DiscreteRows<'dae>,
    observed: bool,
    values: &[CallProjectionValue<'dae>],
) -> Result<Vec<bool>, LowerError> {
    let mut handled = vec![false; values.len()];
    let mut groups: Vec<Vec<usize>> = Vec::new();
    let mut group_of = HashMap::new();
    for (index, entry) in values.iter().enumerate() {
        if !entry.unclocked {
            continue;
        }
        let Some(call) = crate::lower::pure_call_projection_root(view, entry.value) else {
            continue;
        };
        let group = *group_of.entry(call).or_insert_with(|| {
            groups.push(Vec::new());
            groups.len() - 1
        });
        groups[group].push(index);
    }
    for members in groups {
        let scalars: usize = members
            .iter()
            .map(|&index| values[index].scalar_count)
            .sum();
        if scalars <= 1 {
            continue;
        }
        let program = layout
            .discrete_scalar_compiler(view, None)
            .aggregate_program(members.iter().map(|&index| values[index].value))?;
        let mut outputs = Vec::with_capacity(scalars);
        for &index in &members {
            let entry = &values[index];
            let pre_mode = expression_pre_mode(view, entry.value, false);
            for scalar in 0..entry.scalar_count {
                let target =
                    variable_scalar_slot(layout, entry.variable.index(), scalar, entry.span)?;
                outputs.push((entry.variable, target, pre_mode));
            }
            handled[index] = true;
        }
        let first_row = rows.targets.len();
        if observed {
            rows.observed_rows.extend(first_row..first_row + scalars);
        }
        rows.push_owner_group(
            program,
            &outputs,
            values[members[0]].span,
            solve::DiscreteRowRole::Equation,
            None,
        )?;
    }
    Ok(handled)
}

fn lower_structured_discrete_value_owner<'dae>(
    view: dae::DaeView<'dae>,
    layout: &EventCompilationContext<'_, 'dae>,
    clocks: &LoweredClocks<'dae>,
    rows: &mut DiscreteRows<'dae>,
    owner: dae::DiscreteValueOwnerView<'dae>,
) -> Result<(), LowerError> {
    let structure = owner
        .structure()
        .expect("caller selects one checked structured B.1c owner");
    let branch = owner
        .branches()
        .get(0)
        .expect("checked structured B.1c owner has a branch");
    if owner.branches().len() != 1
        || !matches!(branch.activation(), dae::DiscreteBranchActivation::Always)
    {
        return Err(LowerError::non_computable(
            "conditional structured B.1c maps are not yet representable",
            owner.provenance().span(),
        ));
    }
    let domain = view
        .domain(structure.domain())
        .expect("checked structured B.1c domain resolves")
        .structured()
        .clone();
    let point_count = domain.scalar_count().map_err(|error| {
        LowerError::contract(
            format!("structured B.1c domain is invalid: {error}"),
            owner.provenance().span(),
        )
    })?;
    for (target, (value, provenance)) in owner.targets().iter().zip(branch.values().iter()) {
        let span = provenance.span();
        let variable = dae::VariableId::from(target);
        let clock = clocks.variable_owner(variable);
        let sampled = clocks.variable_is_sampled(variable);
        let (base_ops, load_strides, const_strides) =
            structured_map_program(StructuredMapProgramInput {
                view,
                layout,
                derivatives: layout.derivatives,
                domain_id: structure.domain(),
                domain: &domain,
                scalar_view: structure.scalar_view(),
                value,
                clock,
                sampled,
                span,
            })?;
        let output_map =
            solve::TensorOutputMap::dense_contiguous(rows.structured_output_cursor, &domain)
                .map_err(|_| LowerError::contract("structured B.1c output map overflow", span))?;
        let node_index = rows.structured_rhs.nodes.len();
        rows.structured_rhs.nodes.push(solve::ComputeNode::Map {
            domain: domain.clone(),
            output_map,
            base_ops,
            load_strides,
            const_strides,
            metadata: solve::TensorNodeMetadata::default(),
            span,
        });
        let base = variable_scalar_slot(layout, target.index(), 0, span)?;
        prove_contiguous_structured_target(layout, target.index(), base, point_count, span)?;
        let target_map = solve::TensorOutputMap::dense_contiguous(0, &domain)
            .map_err(|_| LowerError::contract("structured B.1c target map overflow", span))?;
        let update_index = rows.structured_updates.len();
        rows.structured_updates
            .push(solve::StructuredDiscreteUpdate {
                node_index,
                target: solve::StructuredDiscreteTargetMap {
                    base,
                    map: target_map,
                },
                role: solve::DiscreteRowRole::Equation,
                pre_mode: expression_pre_mode(view, value, sampled),
                observation_refresh: false,
                integrator_history_effect: solve::IntegratorHistoryEffect::Restart,
                clock_owner: clock.map(|(_, solve)| solve),
            });
        rows.claim_whole_event_owner(
            variable.index() as usize,
            super::EventIterationOwnerClaim::StructuredUpdate { update_index },
            span,
        )?;
        if let Some((_, clock_owner)) = clock {
            rows.record_clocked_producer(
                PendingClockedStep::StructuredUpdate { update_index },
                clock_owner,
                vec![variable],
                if sampled { Vec::new() } else { vec![value] },
                Vec::new(),
                span,
            );
        }
        rows.structured_output_cursor = rows
            .structured_output_cursor
            .checked_add(point_count)
            .ok_or_else(|| LowerError::contract("structured B.1c row count overflow", span))?;
    }
    Ok(())
}

struct StructuredMapProgramInput<'scope, 'dae> {
    view: dae::DaeView<'dae>,
    layout: &'scope LoweredLayout<'dae>,
    derivatives: &'scope super::super::ContinuousRowIndex<'dae>,
    domain_id: dae::DomainId<'dae>,
    domain: &'scope rumoca_core::StructuredIndexDomain,
    scalar_view: rumoca_core::ComprehensionScalarView,
    value: dae::ExprId<'dae>,
    clock: Option<(dae::ClockId<'dae>, solve::PeriodicClockId)>,
    sampled: bool,
    span: Span,
}

pub(in crate::lower) type AffineProgramCertificate = (
    Vec<solve::LinearOp>,
    Vec<solve::AffineStencilLoadStride>,
    Vec<solve::AffineStencilConstStride>,
);

fn structured_map_program(
    input: StructuredMapProgramInput<'_, '_>,
) -> Result<AffineProgramCertificate, LowerError> {
    let points = input.domain.index_tuples().map_err(|error| {
        LowerError::contract(
            format!("structured B.1c domain is invalid: {error}"),
            input.span,
        )
    })?;
    let Some(base_point) = points.first() else {
        return Err(LowerError::non_computable(
            "empty structured B.1c domain has no compact base program",
            input.span,
        ));
    };
    let extents = input
        .domain
        .extents()
        .map_err(|error| {
            LowerError::contract(
                format!("structured B.1c domain is invalid: {error}"),
                input.span,
            )
        })?
        .into_iter()
        .map(|extent| {
            u32::try_from(extent)
                .map_err(|_| LowerError::contract("structured B.1c extent overflow", input.span))
        })
        .collect::<Result<Vec<_>, _>>()?;
    let mut programs = Vec::with_capacity(points.len());
    for (point, values) in points.iter().enumerate() {
        let scalar = input
            .scalar_view
            .body_scalar(point, &extents)
            .ok_or_else(|| {
                LowerError::contract("structured B.1c scalar view overflow", input.span)
            })?;
        let mut compiler =
            ScalarCompiler::new(input.view, input.layout, Some((input.domain_id, values)))
                .with_derivative_definitions(input.derivatives);
        compiler.bind_symbolic_domain(input.domain_id, Some(values), input.span)?;
        programs.push(match input.clock {
            Some((clock, _)) if input.sampled => {
                compiler.sampled_program(clock, input.value, scalar)?
            }
            Some((clock, _)) => compiler.clocked_program(clock, input.value, scalar)?,
            None => compiler.program(input.value, scalar)?,
        });
    }
    // The complete family comes from this exact issued source value/domain/view.
    // Capture plumbing exposes index leaves; the unchanged certificate checks every point.
    selected_indices::expose_selected_indices(&mut programs, input.span)?;
    derive_affine_program_certificate(input.domain, base_point, &points, &programs, input.span)
}

pub(in crate::lower) fn unclocked_structured_program<'dae>(
    context: super::super::ContinuousContext<'_, 'dae>,
    domain_id: dae::DomainId<'dae>,
    domain: &rumoca_core::StructuredIndexDomain,
    scalar_view: rumoca_core::ComprehensionScalarView,
    value: dae::ExprId<'dae>,
    span: Span,
) -> Result<AffineProgramCertificate, LowerError> {
    structured_map_program(StructuredMapProgramInput {
        view: context.view,
        layout: context.layout,
        derivatives: context.derivatives,
        domain_id,
        domain,
        scalar_view,
        value,
        clock: None,
        sampled: false,
        span,
    })
}

/// The compact program of a family whose per-point `programs` (in domain
/// order) are one base program with affine load and constant strides; every
/// point is checked against the derived strides.
pub(in crate::lower) fn derive_affine_program_certificate(
    domain: &rumoca_core::StructuredIndexDomain,
    base_point: &[i64],
    points: &[Vec<i64>],
    programs: &[Vec<solve::LinearOp>],
    span: Span,
) -> Result<AffineProgramCertificate, LowerError> {
    let base = &programs[0];
    if let Some((point, program)) = programs
        .iter()
        .enumerate()
        .find(|(_, program)| program.len() != base.len())
    {
        return Err(LowerError::non_computable(
            format!(
                "structured B.1c body does not have one proven affine scalar program: \
                 point {point} has {} operations; base has {}",
                program.len(),
                base.len()
            ),
            span,
        ));
    }
    let offsets = points
        .iter()
        .map(|point| domain_point_offsets(domain, base_point, point, span))
        .collect::<Result<Vec<_>, _>>()?;
    let mut load_strides = Vec::new();
    let mut const_strides = Vec::new();
    let evidence = AffineProgramEvidence {
        programs,
        offsets: &offsets,
        rank: domain.binders.len(),
        span,
    };
    for (op_position, base_op) in base.iter().enumerate() {
        if let Some((kind, dst, base_index)) = affine_load(base_op) {
            let terms = infer_load_terms(kind, dst, base_index, op_position, evidence)?;
            if !terms.is_empty() {
                load_strides.push(solve::AffineStencilLoadStride { op_position, terms });
            }
        } else if let solve::LinearOp::Const { dst, value } = base_op {
            let terms = infer_const_terms(*dst, *value, op_position, evidence)?;
            if !terms.is_empty() {
                const_strides.push(solve::AffineStencilConstStride { op_position, terms });
            }
        } else if let Some((point, program)) = programs
            .iter()
            .enumerate()
            .find(|(_, program)| program[op_position] != *base_op)
        {
            return Err(non_affine_structured_operation(
                point,
                op_position,
                base_op,
                &program[op_position],
                span,
            ));
        }
    }
    Ok((base.clone(), load_strides, const_strides))
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum AffineLoadKind {
    Y,
    P,
    Seed,
}

#[derive(Clone, Copy)]
struct AffineProgramEvidence<'scope> {
    programs: &'scope [Vec<solve::LinearOp>],
    offsets: &'scope [Vec<isize>],
    rank: usize,
    span: Span,
}

fn affine_load(op: &solve::LinearOp) -> Option<(AffineLoadKind, solve::Reg, usize)> {
    match *op {
        solve::LinearOp::LoadY { dst, index } => Some((AffineLoadKind::Y, dst, index)),
        solve::LinearOp::LoadP { dst, index } => Some((AffineLoadKind::P, dst, index)),
        solve::LinearOp::LoadSeed { dst, index } => Some((AffineLoadKind::Seed, dst, index)),
        _ => None,
    }
}

fn domain_point_offsets(
    domain: &rumoca_core::StructuredIndexDomain,
    base: &[i64],
    point: &[i64],
    span: Span,
) -> Result<Vec<isize>, LowerError> {
    domain
        .binders
        .iter()
        .enumerate()
        .map(|(dimension, binder)| {
            isize::try_from(
                (i128::from(point[dimension]) - i128::from(base[dimension]))
                    / i128::from(binder.step),
            )
            .map_err(|_| LowerError::contract("structured B.1c domain offset overflow", span))
        })
        .collect()
}

fn prove_contiguous_structured_target(
    layout: &LoweredLayout<'_>,
    variable: u32,
    base: solve::ScalarSlot,
    scalar_count: usize,
    span: Span,
) -> Result<(), LowerError> {
    for scalar in 0..scalar_count {
        let actual = variable_scalar_slot(layout, variable, scalar, span)?;
        let expected = match base {
            solve::ScalarSlot::Y { index, .. } => {
                index.checked_add(scalar).map(solve::scalar_slot_y)
            }
            solve::ScalarSlot::P { index, .. } => {
                index.checked_add(scalar).map(solve::scalar_slot_p)
            }
            solve::ScalarSlot::Time | solve::ScalarSlot::Constant(_) => None,
        }
        .ok_or_else(|| LowerError::contract("structured B.1c target map overflow", span))?;
        if actual != expected {
            return Err(LowerError::contract(
                "structured B.1c target does not own contiguous Solve storage",
                span,
            ));
        }
    }
    Ok(())
}

fn dimension_probe(offsets: &[Vec<isize>], dimension: usize) -> Option<usize> {
    offsets.iter().position(|offset| {
        offset[dimension] == 1
            && offset
                .iter()
                .enumerate()
                .all(|(other, value)| other == dimension || *value == 0)
    })
}

fn infer_load_terms(
    kind: AffineLoadKind,
    dst: solve::Reg,
    base_index: usize,
    op_position: usize,
    evidence: AffineProgramEvidence<'_>,
) -> Result<Vec<solve::AffineStencilIndexStrideTerm>, LowerError> {
    let mut coefficients = vec![0_isize; evidence.rank];
    for (dimension, coefficient) in coefficients.iter_mut().enumerate() {
        let Some(probe) = dimension_probe(evidence.offsets, dimension) else {
            continue;
        };
        let Some((probe_kind, probe_dst, probe_index)) =
            affine_load(&evidence.programs[probe][op_position])
        else {
            return Err(non_affine_structured_program(evidence.span));
        };
        if probe_kind != kind || probe_dst != dst {
            return Err(non_affine_structured_program(evidence.span));
        }
        *coefficient = isize::try_from(probe_index)
            .ok()
            .and_then(|value| value.checked_sub(isize::try_from(base_index).ok()?))
            .ok_or_else(|| non_affine_structured_program(evidence.span))?;
    }
    for (program, offset) in evidence.programs.iter().zip(evidence.offsets) {
        let Some((actual_kind, actual_dst, actual_index)) = affine_load(&program[op_position])
        else {
            return Err(non_affine_structured_program(evidence.span));
        };
        let expected = affine_index(base_index, &coefficients, offset)
            .ok_or_else(|| non_affine_structured_program(evidence.span))?;
        if actual_kind != kind || actual_dst != dst || actual_index != expected {
            return Err(non_affine_structured_program(evidence.span));
        }
    }
    Ok(coefficients
        .into_iter()
        .enumerate()
        .filter_map(|(dimension, stride)| {
            (stride != 0).then_some(solve::AffineStencilIndexStrideTerm { dimension, stride })
        })
        .collect())
}

fn affine_index(base: usize, coefficients: &[isize], offsets: &[isize]) -> Option<usize> {
    let mut value = isize::try_from(base).ok()?;
    for (&coefficient, &offset) in coefficients.iter().zip(offsets) {
        value = value.checked_add(coefficient.checked_mul(offset)?)?;
    }
    usize::try_from(value).ok()
}

fn infer_const_terms(
    dst: solve::Reg,
    base_value: f64,
    op_position: usize,
    evidence: AffineProgramEvidence<'_>,
) -> Result<Vec<solve::AffineStencilConstStrideTerm>, LowerError> {
    let mut coefficients = vec![0.0; evidence.rank];
    for (dimension, coefficient) in coefficients.iter_mut().enumerate() {
        let Some(probe) = dimension_probe(evidence.offsets, dimension) else {
            continue;
        };
        let solve::LinearOp::Const {
            dst: probe_dst,
            value,
        } = evidence.programs[probe][op_position]
        else {
            return Err(non_affine_structured_program(evidence.span));
        };
        if probe_dst != dst {
            return Err(non_affine_structured_program(evidence.span));
        }
        *coefficient = value - base_value;
    }
    for (program, offset) in evidence.programs.iter().zip(evidence.offsets) {
        let solve::LinearOp::Const {
            dst: actual_dst,
            value,
        } = program[op_position]
        else {
            return Err(non_affine_structured_program(evidence.span));
        };
        let expected = coefficients
            .iter()
            .zip(offset)
            .fold(base_value, |value, (coefficient, offset)| {
                value + coefficient * (*offset as f64)
            });
        if actual_dst != dst || value != expected {
            return Err(non_affine_structured_program(evidence.span));
        }
    }
    Ok(coefficients
        .into_iter()
        .enumerate()
        .filter_map(|(dimension, stride)| {
            (stride != 0.0).then_some(solve::AffineStencilConstStrideTerm { dimension, stride })
        })
        .collect())
}

fn non_affine_structured_operation(
    point: usize,
    position: usize,
    base: &solve::LinearOp,
    actual: &solve::LinearOp,
    span: Span,
) -> LowerError {
    let detail = match (base, actual) {
        (
            solve::LinearOp::PureCall {
                input_starts: base_inputs,
                site: base_site,
                ..
            },
            solve::LinearOp::PureCall {
                input_starts: actual_inputs,
                site: actual_site,
                ..
            },
        ) => format!(
            "call owners {:?}/{:?}, input counts {}/{}, first differing input {:?}",
            base_site.owner(),
            actual_site.owner(),
            base_inputs.len(),
            actual_inputs.len(),
            base_inputs
                .iter()
                .zip(actual_inputs.iter())
                .position(|(base, actual)| base != actual)
        ),
        (
            solve::LinearOp::StoreOutput { src: base },
            solve::LinearOp::StoreOutput { src: actual },
        ) => format!("output registers {base}/{actual}"),
        _ => String::new(),
    };
    LowerError::non_computable(
        format!(
            "structured B.1c body does not have one proven affine scalar program: \
             point {point}, operation {position}: {}/{}, destinations {:?}/{:?}, \
             widths {}/{}; {detail}",
            base.kind_name(),
            actual.kind_name(),
            base.dst_register(),
            actual.dst_register(),
            base.dst_register_count(),
            actual.dst_register_count(),
        ),
        span,
    )
}

fn non_affine_structured_program(span: Span) -> LowerError {
    LowerError::non_computable(
        "structured B.1c body does not have one proven affine scalar program",
        span,
    )
}

fn lower_conditional_discrete_value_owner<'dae>(
    view: dae::DaeView<'dae>,
    layout: &EventCompilationContext<'_, 'dae>,
    clocks: &LoweredClocks<'dae>,
    rows: &mut DiscreteRows<'dae>,
    owner: dae::DiscreteValueOwnerView<'dae>,
) -> Result<(), LowerError> {
    let mut lowered = Vec::new();
    let common_clock = common_periodic_clock(
        view,
        owner
            .branches()
            .iter()
            .map(|branch| match branch.activation() {
                dae::DiscreteBranchActivation::When { guard, .. } => {
                    condition_clock_owner(view, guard)
                }
                dae::DiscreteBranchActivation::Always => None,
            }),
    );
    for (target_ordinal, target) in owner.targets().iter().enumerate() {
        let target_variable = dae::VariableId::from(target);
        let variable = view
            .variable(target_variable)
            .expect("checked B.1c target resolves");
        for branch in owner.branches().iter() {
            let mut branch = lower_checked_discrete_value_branch(
                view,
                layout,
                clocks,
                target,
                target_ordinal,
                branch,
            )?;
            if is_ordinary_target(clocks, target_variable) && common_clock.is_none() {
                branch.clock = None;
            }
            record_guarded_target(
                &mut lowered,
                GuardedTargetMetadata {
                    variable: dae::VariableId::from(target),
                    target_base: branch.target_base,
                    width: target
                        .scalar_selection()
                        .map_or_else(|| variable.scalar_count(), |_| 1),
                    pre_mode: branch.pre_mode,
                    span: branch.span,
                    event_clock: None,
                    sampled: false,
                },
                branch.assignment,
                branch.clock,
                &[],
            )?;
        }
    }
    rows.guarded_equation_targets.extend(lowered);
    Ok(())
}

/// Lowers an always-active B.1c owner of an MLS §16.3 event clock: its
/// partition is active only on the clock's ticks, so every target is a
/// guarded update whose trigger and guard are the tick condition.
fn lower_triggered_discrete_value_owner<'dae>(
    view: dae::DaeView<'dae>,
    layout: &EventCompilationContext<'_, 'dae>,
    clocks: &LoweredClocks<'dae>,
    rows: &mut DiscreteRows<'dae>,
    owner: dae::DiscreteValueOwnerView<'dae>,
    (event_clock, tick): (dae::ClockId<'dae>, dae::ConditionId<'dae>),
) -> Result<(), LowerError> {
    let branch = owner
        .branches()
        .get(0)
        .expect("checked B.1c owner has a nonempty branch set");
    let clock_activated = match branch.activation() {
        dae::DiscreteBranchActivation::Always => true,
        dae::DiscreteBranchActivation::When { trigger, guard } => {
            condition_clock_owner(view, trigger).is_some()
                && condition_clock_owner(view, guard).is_some()
        }
    };
    if owner.branches().len() != 1 || !clock_activated {
        return Err(LowerError::non_computable(
            "an event-clock row is activated by a condition other than its clock",
            owner.provenance().span(),
        ));
    }
    let mut lowered = Vec::new();
    for (target, (value, provenance)) in owner.targets().iter().zip(branch.values().iter()) {
        let variable = dae::VariableId::from(target);
        let span = provenance.span();
        let sampled = clocks.variable_is_sampled(variable);
        let pre_mode = merge_pre_mode(
            expression_pre_mode(view, value, sampled),
            condition_pre_mode(view, tick),
        );
        record_guarded_target(
            &mut lowered,
            GuardedTargetMetadata {
                variable,
                target_base: variable_scalar_slot(
                    layout,
                    target.index(),
                    target.scalar_selection().unwrap_or(0) as usize,
                    span,
                )?,
                width: target.scalar_selection().map_or_else(
                    || {
                        view.variable(variable)
                            .expect("checked B.1c target resolves")
                            .scalar_count()
                    },
                    |_| 1,
                ),
                pre_mode,
                span,
                event_clock: Some(event_clock),
                sampled,
            },
            (tick, tick, value, condition_memory(layout, tick, span)?),
            None,
            &[],
        )?;
    }
    rows.guarded_equation_targets.extend(lowered);
    Ok(())
}

struct LoweredDiscreteValueBranch<'dae> {
    target_base: solve::ScalarSlot,
    assignment: GuardedAssignment<'dae>,
    clock: Option<(dae::ClockId<'dae>, solve::PeriodicClockId)>,
    pre_mode: solve::DiscreteEventPreMode,
    span: Span,
}

fn lower_checked_discrete_value_branch<'dae>(
    view: dae::DaeView<'dae>,
    layout: &EventCompilationContext<'_, 'dae>,
    clocks: &LoweredClocks<'dae>,
    target: dae::DiscreteValueTarget<'dae>,
    target_ordinal: usize,
    branch: dae::DiscreteValueBranchView<'dae>,
) -> Result<LoweredDiscreteValueBranch<'dae>, LowerError> {
    let dae::DiscreteBranchActivation::When { trigger, guard } = branch.activation() else {
        unreachable!("checked B.1c owner cannot mix always and when branches")
    };
    let (value, provenance) = branch
        .values()
        .get(target_ordinal)
        .expect("checked B.1c branch arity matches its target set");
    let span = provenance.span();
    let target_base = variable_scalar_slot(
        layout,
        target.index(),
        target.scalar_selection().unwrap_or(0) as usize,
        span,
    )?;
    let clock = condition_clock_owner(view, guard)
        .map(|clock| clocks.clock(clock).map(|solve| (clock, solve)))
        .transpose()?;
    let trigger_memory = condition_memory(layout, trigger, span)?;
    let pre_mode = merge_pre_mode(
        expression_pre_mode(view, value, false),
        merge_pre_mode(
            condition_pre_mode(view, trigger),
            condition_pre_mode(view, guard),
        ),
    );
    Ok(LoweredDiscreteValueBranch {
        target_base,
        assignment: (trigger, guard, value, trigger_memory),
        clock,
        pre_mode,
        span,
    })
}
