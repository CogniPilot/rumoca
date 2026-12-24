//! Bound continuing warnings and collect every source, including fatal checks.
use super::super::layout::FramePlan;
use super::*;

#[derive(Default, Clone)]
pub(super) struct SourceContext {
    regions: Vec<(usize, usize)>,
    loops: Vec<rumoca_core::StructuredIndexDomain>,
}

impl SourceContext {
    fn region(&self, operation: usize, arm: usize) -> Self {
        let mut context = self.clone();
        context.regions.push((operation, arm));
        context
    }

    fn frame(&self, owner: solve::SolvePureCallOwnerId, operation: usize) -> ObservationFrame {
        ObservationFrame {
            owner,
            operation,
            regions: self.regions.clone(),
            loops: self.loops.clone(),
            arguments: Vec::new(),
        }
    }
}

impl ObservationPlan {
    pub(super) fn collect(
        &mut self,
        owner: &solve::SolvePureCallOwner,
        program: &solve::TypedProgram,
        callees: &[Option<FramePlan>],
        context: &SourceContext,
    ) -> Result<u32, TypedCallCompileError> {
        program
            .operations()
            .iter()
            .enumerate()
            .try_fold(0, |capacity, (index, operation)| {
                add(
                    capacity,
                    self.operation(owner, index, operation, callees, context)?,
                )
            })
    }

    fn operation(
        &mut self,
        owner: &solve::SolvePureCallOwner,
        index: usize,
        spanned: &solve::SolveSpannedOperation,
        callees: &[Option<FramePlan>],
        context: &SourceContext,
    ) -> Result<u32, TypedCallCompileError> {
        match spanned.operation() {
            solve::SolveOperation::CheckAssertion {
                predicate_output,
                message_outputs,
                ..
            } => {
                self.direct(
                    owner,
                    context.frame(owner.id(), index),
                    *predicate_output,
                    message_outputs,
                    spanned.provenance(),
                )?;
                Ok(u32::from(!is_fatal(owner, *predicate_output)))
            }
            solve::SolveOperation::Call {
                owner: child,
                assertion_forwarding,
                ..
            } => {
                let child = callees
                    .get(child.index() as usize)
                    .and_then(Option::as_ref)
                    .ok_or(TypedCallCompileError::SiteMismatch)?;
                self.call(
                    owner,
                    context.frame(owner.id(), index),
                    child,
                    assertion_forwarding,
                )
            }
            solve::SolveOperation::AssignedConditional { program } => self.arms(
                owner,
                index,
                [program.if_true(), program.if_false()],
                callees,
                context,
            ),
            solve::SolveOperation::Conditional {
                if_true,
                else_ifs,
                otherwise,
                ..
            } => self.chain(
                owner,
                index,
                (if_true, else_ifs, otherwise),
                callees,
                context,
            ),
            solve::SolveOperation::Fold {
                domain,
                transition,
                continuation,
                ..
            } => {
                let iterations = count(
                    domain
                        .scalar_count()
                        .map_err(|_| TypedCallCompileError::SizeLimit)?,
                )?;
                let mut nested = context.clone();
                nested.loops.push(domain.clone());
                let transition =
                    self.collect(owner, transition.body(), callees, &nested.region(index, 0))?;
                let continuation = continuation
                    .as_deref()
                    .map(|body| self.collect(owner, body.body(), callees, &nested.region(index, 1)))
                    .transpose()?
                    .unwrap_or(0);
                // The emitter checks the finite bound before continuation;
                // neither region executes in a zero-iteration domain.
                mul(iterations, add(transition, continuation)?)
            }
            // CheckedAssertionFlow excludes observed Map/message regions.
            _ => Ok(0),
        }
    }

    fn direct(
        &mut self,
        owner: &solve::SolvePureCallOwner,
        frame: ObservationFrame,
        predicate: usize,
        messages: &[usize],
        provenance: rumoca_core::Span,
    ) -> Result<(), TypedCallCompileError> {
        let captures = messages
            .iter()
            .map(|output| {
                Ok((
                    *output,
                    owner
                        .outputs()
                        .get(*output)
                        .ok_or(TypedCallCompileError::SiteMismatch)?
                        .value_type()
                        .clone(),
                ))
            })
            .collect::<Result<Vec<_>, TypedCallCompileError>>()?;
        let payload_bytes = captures
            .iter()
            .try_fold(mul(count(frame.loops.len())?, 8)?, |n, (_, ty)| {
                add(n, super::super::layout::bytes(ty)?)
            })?;
        self.sources.push(ObservationSource {
            predicate,
            origin_predicate: predicate,
            projected_captures: messages.to_vec(),
            provenance,
            frames: vec![frame],
            captures,
            payload_bytes,
        });
        count(self.sources.len())?;
        Ok(())
    }

    fn call(
        &mut self,
        owner: &solve::SolvePureCallOwner,
        frame: ObservationFrame,
        child: &FramePlan,
        forwarding: &[solve::SolveAssertionForwarding],
    ) -> Result<u32, TypedCallCompileError> {
        let Some(observed) = &child.observations else {
            return Ok(0);
        };
        let prefix_bytes = add(mul(count(frame.loops.len())?, 8)?, child.input_bytes)?;
        let mut fatal = false;
        for (tag, source) in observed.sources.iter().enumerate() {
            let binding = forwarding
                .iter()
                .find(|binding| binding.child_predicate() == source.predicate)
                .ok_or(TypedCallCompileError::SiteMismatch)?;
            let mut source = source.clone();
            // Root input types are retained on every owner frame plan.
            source.frames[0].arguments = child.input_types.clone();
            source.frames.insert(0, frame.clone());
            source.predicate = binding.parent_predicate();
            // Checked forwarding preserves severity.
            fatal |= source.stops_invocation(owner);
            source.projected_captures = owner
                .outputs()
                .iter()
                .enumerate()
                .filter_map(|(output, value)| {
                    (value.message_predicate_output(output) == Some(source.predicate))
                        .then_some(output)
                })
                .collect();
            if source.projected_captures.len() != source.captures.len() {
                return Err(TypedCallCompileError::SiteMismatch);
            }
            source.payload_bytes = add(prefix_bytes, source.payload_bytes)?;
            self.forwarding.push(ObservationForwarding {
                regions: frame.regions.clone(),
                operation: frame.operation,
                child_tag: tag,
                parent_tag: self.sources.len(),
                prefix_bytes,
            });
            self.sources.push(source);
            count(self.sources.len())?;
        }
        observed
            .capacity
            .checked_sub(u32::from(fatal))
            .ok_or(TypedCallCompileError::SiteMismatch)
    }

    fn arms(
        &mut self,
        owner: &solve::SolvePureCallOwner,
        operation: usize,
        arms: [&solve::SolveProgramRegion; 2],
        callees: &[Option<FramePlan>],
        context: &SourceContext,
    ) -> Result<u32, TypedCallCompileError> {
        let left = self.collect(
            owner,
            arms[0].body(),
            callees,
            &context.region(operation, 0),
        )?;
        let right = self.collect(
            owner,
            arms[1].body(),
            callees,
            &context.region(operation, 1),
        )?;
        Ok(left.max(right))
    }

    /// The most observations one path through an `if`/`elseif` chain makes:
    /// every guard it tests, then the selected region. Regions are numbered
    /// in [`solve::conditional_regions`] order.
    fn chain(
        &mut self,
        owner: &solve::SolvePureCallOwner,
        operation: usize,
        (if_true, else_ifs, otherwise): (
            &solve::SolveProgramRegion,
            &[solve::SolveConditionalArm],
            &solve::SolveProgramRegion,
        ),
        callees: &[Option<FramePlan>],
        context: &SourceContext,
    ) -> Result<u32, TypedCallCompileError> {
        let mut most = self.collect(
            owner,
            if_true.body(),
            callees,
            &context.region(operation, 0),
        )?;
        let mut tested = 0u32;
        for (arm, branch) in else_ifs.iter().enumerate() {
            let guard = &context.region(operation, 1 + 2 * arm);
            tested = tested
                .checked_add(self.collect(owner, branch.guard().body(), callees, guard)?)
                .ok_or(TypedCallCompileError::SizeLimit)?;
            let body = &context.region(operation, 2 + 2 * arm);
            let body = self.collect(owner, branch.body().body(), callees, body)?;
            most = most.max(tested.saturating_add(body));
        }
        let last = &context.region(operation, 1 + 2 * else_ifs.len());
        let last = self.collect(owner, otherwise.body(), callees, last)?;
        Ok(most.max(tested.saturating_add(last)))
    }
}
