//! Scalar views of checked selected regions, with private register files.
//!
//! A branch on a run-time condition becomes one `FunctionConditional`: each
//! arm is projected into its own scalar program, and only the selected arm
//! runs. Its interface is fixed here, for every printer of that operation.
//!
//! Captures, in order: the condition; then every run-time element of each
//! captured value; then, for each captured assigned state, its presence when
//! that is a run-time element, followed by the run-time elements of its
//! payload. Elements known at expansion time are not captured.
//!
//! Outputs, in order: the scalars of each value output, row-major; then, for
//! each assigned state the branch publishes, one presence scalar followed by
//! the scalars of its payload, row-major, which hold the type's neutral value
//! where the state is absent.

use super::*;

/// What one projected arm stores, and the presence of each state it publishes
/// when that is known at expansion time.
struct ProjectedArm {
    ops: Vec<LinearOp>,
    presence: Vec<Option<bool>>,
}

impl Inliner<'_> {
    pub(super) fn selected_regions(
        &mut self,
        condition: Reg,
        captures: Vec<Val>,
        if_true: &SolveProgramRegion,
        if_false: &SolveProgramRegion,
    ) -> Option<Vec<Val>> {
        let (values, states) =
            self.selected_assigned_regions(condition, (captures, Vec::new()), if_true, if_false)?;
        states.is_empty().then_some(values)
    }

    /// The selected arm's value outputs and the assigned states it publishes.
    pub(super) fn selected_assigned_regions(
        &mut self,
        condition: Reg,
        (captures, states): (Vec<Val>, Vec<Assigned>),
        if_true: &SolveProgramRegion,
        if_false: &SolveProgramRegion,
    ) -> Option<(Vec<Val>, Vec<Assigned>)> {
        let state_types = if_true.body().assigned_state_outputs();
        if if_true.inputs() != if_false.inputs()
            || if_true.outputs() != if_false.outputs()
            || if_true.body().assigned_state_inputs() != if_false.body().assigned_state_inputs()
            || state_types != if_false.body().assigned_state_outputs()
        {
            return None;
        }
        let types = if_true.outputs();
        if types.iter().chain(state_types).any(|value| {
            value.scalar_count() == 0
                || matches!(value.element_type(), solve::SolveScalarType::Integer(_))
        }) {
            return None;
        }
        self.budget.reserve(
            captures
                .len()
                .checked_add(states.len())?
                .checked_add(types.len())?
                .checked_add(state_types.len().checked_mul(2)?)?,
        )?;
        // Only runtime elements enter the numeric capture ABI. Exact integer
        // binders and other construction-known elements remain typed constants.
        let captured = captured_registers(&captures, &states);
        let capture_count = captured.len().checked_add(1)?;
        self.budget.reserve(capture_count)?;
        let taken = self.project_region(if_true, &captures, &states)?;
        let fallback = self.project_region(if_false, &captures, &states)?;
        let predicate = vec![
            LinearOp::LoadFunctionConditionalCapture { dst: 0, index: 0 },
            LinearOp::StoreOutput { src: 0 },
        ];
        self.budget.reserve(predicate.len())?;
        let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
        let published = state_types
            .iter()
            .flat_map(|payload| [&boolean, payload])
            .collect::<Vec<_>>();
        let widths = types
            .iter()
            .chain(published.iter().copied())
            .map(|value| value.scalar_count() as usize)
            .collect::<Vec<_>>();
        let program = solve::FunctionConditionalProgram::checked(
            capture_count,
            widths,
            [(predicate, taken.ops)],
            fallback.ops,
        )
        .ok()?;
        let capture_start = *self.next;
        self.capture(condition)?;
        for source in captured {
            self.capture(source)?;
        }
        let dst_start = *self.next;
        let values = types
            .iter()
            .map(|value| self.fresh_value(value))
            .collect::<Option<Vec<_>>>()?;
        let merged = published
            .chunks(2)
            .zip(taken.presence.iter().zip(&fallback.presence))
            .map(|(pair, (taken, fallback))| {
                let presence = self.fresh_value(pair[0])?.one()?;
                let payload = self.fresh_value(pair[1])?;
                Some(match (taken, fallback) {
                    (Some(true), Some(true)) => Assigned::present(payload),
                    (Some(false), Some(false)) => Assigned::absent(),
                    _ => Assigned::at_run_time(presence, payload),
                })
            })
            .collect::<Option<Vec<_>>>()?;
        self.push(LinearOp::FunctionConditional {
            dst_start,
            capture_start,
            program: Arc::new(program),
        })?;
        Some((values, merged))
    }

    /// The selected region of an `if`/`elseif` chain whose guards only
    /// decide (each rebinds no capture), as one function conditional:
    /// the condition and then each guard's Boolean is a predicate over the
    /// shared captures, tried in order, and only the selected region runs. A
    /// guard that rebinds a capture has no such predicate, so the call stays
    /// unexpandable.
    pub(super) fn selected_chain(
        &mut self,
        condition: Reg,
        captures: Vec<Val>,
        (if_true, else_ifs, otherwise): (
            &SolveProgramRegion,
            &[solve::SolveConditionalArm],
            &SolveProgramRegion,
        ),
    ) -> Option<Vec<Val>> {
        if !else_ifs
            .iter()
            .all(solve::SolveConditionalArm::guard_is_transparent)
        {
            return None;
        }
        let types = if_true.outputs();
        if types.iter().any(|value| {
            value.scalar_count() == 0
                || matches!(value.element_type(), solve::SolveScalarType::Integer(_))
        }) {
            return None;
        }
        self.budget
            .reserve(captures.len().checked_add(types.len())?)?;
        let captured = captured_registers(&captures, &[]);
        let capture_count = captured.len().checked_add(1)?;
        self.budget.reserve(capture_count)?;
        let predicate = vec![
            LinearOp::LoadFunctionConditionalCapture { dst: 0, index: 0 },
            LinearOp::StoreOutput { src: 0 },
        ];
        self.budget.reserve(predicate.len())?;
        let mut arms = vec![(predicate, self.project_region(if_true, &captures, &[])?.ops)];
        for arm in else_ifs {
            let decision = self.project_decision(arm.guard(), &captures)?;
            arms.push((
                decision,
                self.project_region(arm.body(), &captures, &[])?.ops,
            ));
        }
        let fallback = self.project_region(otherwise, &captures, &[])?;
        let widths = types
            .iter()
            .map(|value| value.scalar_count() as usize)
            .collect::<Vec<_>>();
        let program =
            solve::FunctionConditionalProgram::checked(capture_count, widths, arms, fallback.ops)
                .ok()?;
        let capture_start = *self.next;
        self.capture(condition)?;
        for source in captured {
            self.capture(source)?;
        }
        let dst_start = *self.next;
        let values = types
            .iter()
            .map(|value| self.fresh_value(value))
            .collect::<Option<Vec<_>>>()?;
        self.push(LinearOp::FunctionConditional {
            dst_start,
            capture_start,
            program: Arc::new(program),
        })?;
        Some(values)
    }

    /// A transparent guard projected as a predicate: its ops, storing only
    /// its Boolean.
    fn project_decision(
        &mut self,
        guard: &SolveProgramRegion,
        captures: &[Val],
    ) -> Option<Vec<LinearOp>> {
        let mut ops = Vec::new();
        let mut next = 0;
        let mut child = Inliner {
            table: self.table,
            out: &mut ops,
            next: &mut next,
            depth: self.depth,
            budget: self.budget,
            provenance: Some(guard.provenance()),
            assertions: self.assertions,
            require_true_assertions: self.require_true_assertions,
            named: self.named,
        };
        let mut index = 1;
        let arguments = captures
            .iter()
            .map(|value| child.region_capture(value, &mut index))
            .collect::<Option<Vec<_>>>()?;
        let outputs = child.region(guard, arguments)?;
        let taken = outputs.first()?;
        if outputs.len() != guard.outputs().len() || !taken.matches(guard.outputs().first()?) {
            return None;
        }
        child.store_elements(&taken.elems)?;
        Some(ops)
    }

    /// Fresh registers for one output of the operation about to be pushed.
    fn fresh_value(&mut self, value: &solve::SolveValueType) -> Option<Val> {
        self.budget
            .reserve((value.scalar_count() as usize).checked_add(value.dimensions().len())?)?;
        let elems = (0..value.scalar_count())
            .map(|_| self.fresh().map(Elem::Reg))
            .collect::<Option<Vec<_>>>()?;
        Some(Val {
            scalar: value.element_type(),
            dims: Arc::new(value.dimensions().to_vec()),
            elems: Arc::new(elems),
        })
    }

    fn capture(&mut self, src: Reg) -> Option<()> {
        let dst = self.fresh()?;
        self.push(LinearOp::Move { dst, src })
    }

    /// Project once through the same owner interpreter and cumulative budget;
    /// branch-local registers never escape into the enclosing straight-line ops.
    fn project_region(
        &mut self,
        region: &SolveProgramRegion,
        captures: &[Val],
        states: &[Assigned],
    ) -> Option<ProjectedArm> {
        let mut ops = Vec::new();
        let mut next = 0;
        let mut child = Inliner {
            table: self.table,
            out: &mut ops,
            next: &mut next,
            depth: self.depth,
            budget: self.budget,
            provenance: Some(region.provenance()),
            assertions: self.assertions,
            require_true_assertions: self.require_true_assertions,
            named: self.named,
        };
        let mut index = 1;
        let arguments = captures
            .iter()
            .map(|value| child.region_capture(value, &mut index))
            .collect::<Option<Vec<_>>>()?;
        let states = states
            .iter()
            .map(|state| state.captured(&mut child, &mut index))
            .collect::<Option<Vec<_>>>()?;
        let (outputs, published) = child.region_with_states(region, arguments, states)?;
        let state_types = region.body().assigned_state_outputs();
        if outputs.len() != region.outputs().len() || published.len() != state_types.len() {
            return None;
        }
        for (value, expected) in outputs.iter().zip(region.outputs()) {
            if !value.matches(expected) {
                return None;
            }
            child.store_elements(&value.elems)?;
        }
        for (state, payload) in published.iter().zip(state_types) {
            state.store(&mut child, payload)?;
        }
        let presence = published.iter().map(Assigned::known_presence).collect();
        Some(ProjectedArm { ops, presence })
    }

    pub(super) fn store_elements(&mut self, elems: &[Elem]) -> Option<()> {
        for elem in elems {
            let src = self.materialize(*elem)?;
            self.push(LinearOp::StoreOutput { src })?;
        }
        Some(())
    }

    /// One captured value inside an arm: its run-time elements are loaded
    /// from the next capture indices, its known elements stay constants.
    pub(super) fn region_capture(&mut self, value: &Val, index: &mut usize) -> Option<Val> {
        self.budget.reserve(value.elems.len())?;
        let elems = value
            .elems
            .iter()
            .map(|elem| self.region_capture_element(*elem, index))
            .collect::<Option<Vec<_>>>()?;
        Some(Val {
            scalar: value.scalar,
            dims: Arc::clone(&value.dims),
            elems: Arc::new(elems),
        })
    }

    pub(super) fn region_capture_element(&mut self, elem: Elem, index: &mut usize) -> Option<Elem> {
        match elem {
            Elem::Const(_) => Some(elem),
            Elem::Reg(_) => {
                let dst = self.fresh()?;
                self.push(LinearOp::LoadFunctionConditionalCapture { dst, index: *index })?;
                *index = index.checked_add(1)?;
                Some(Elem::Reg(dst))
            }
        }
    }
}

/// The run-time registers a branch captures, in capture order after the
/// condition.
fn captured_registers(captures: &[Val], states: &[Assigned]) -> Vec<Reg> {
    let values = captures
        .iter()
        .flat_map(|value| value.elems.iter().copied());
    let states = states.iter().flat_map(Assigned::elements);
    values
        .chain(states)
        .filter_map(|elem| match elem {
            Elem::Reg(register) => Some(register),
            Elem::Const(_) => None,
        })
        .collect()
}
