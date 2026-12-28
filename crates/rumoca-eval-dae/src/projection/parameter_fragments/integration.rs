use super::*;
use crate::projection::FieldPath;
use crate::projection::{FunctionFrame, Projection, ProjectionError, fold_graph};

impl<'dae> Projection<'_, 'dae> {
    pub(in crate::projection) fn begin_parameter_fragment(
        &mut self,
        expression: dae::ExprId<'dae>,
        field: Option<FieldPath>,
        scalar: usize,
    ) -> Start {
        #[cfg(test)]
        if self.cache.uncached_fold_reference || self.cache.uncached_parameter_fragments {
            return Start::None;
        }
        let Some(FunctionFrame::Summary { function, .. }) = self.function_frames.last() else {
            return Start::None;
        };
        let function = function.index();
        let key = ScalarExpressionDependency {
            activation: self.activation,
            expression: expression.index(),
            field: field.clone(),
            scalar,
            domain_context: self.expression_domain_context(expression),
        };
        let Some(capture) = self
            .function_summary_captures
            .last_mut()
            .filter(|capture| capture.function == function)
        else {
            return Start::None;
        };
        let context = key.domain_context;
        let result = capture
            .fragments
            .begin(self.view, expression, key, self.binder_reads.len());
        if !matches!(result, Start::Checking) {
            return result;
        }
        // A repeated hash of a whole index table can cost more than the
        // fragment itself. The invocation-local cache still owns this walk.
        if capture.integer_profile.len() > crate::projection::literal_profile::SMALL_PROFILE {
            return result;
        }
        let reusable = reuse::Key {
            activation: self.activation,
            function,
            integer_profile: Arc::clone(&capture.integer_profile),
            expression: expression.index(),
            field,
            scalar,
            parent: self.domain_contexts.snapshot(context),
        };
        if let Some(values) = self.cache.parameter_fragments.get(&reusable) {
            capture.fragments.import(Rc::clone(&values));
            #[cfg(test)]
            {
                self.cache.imported_fragment_hits += 1;
            }
            return Start::Imported(values);
        }
        capture.fragments.reusable(reusable);
        result
    }

    pub(in crate::projection) fn finish_parameter_fragment(&mut self, success: bool) {
        let fragments = &mut self
            .function_summary_captures
            .last_mut()
            .expect("the active summary opened this fragment")
            .fragments;
        let reads = fragments.recording_reads();
        let binder_reads = self.binder_reads.get(reads..).expect(
            "fragments and folds nest like a stack, so a fold only forgets binder reads above its own mark and a finishing fragment's mark is within the log",
        );
        fragments.finish(success, binder_reads);
    }

    /// Issue everything a completed fragment's walk issued: its parameter
    /// dependencies and its binder reads, so an enclosing fold scan walks
    /// exactly the points a fresh walk of the fragment would make it walk.
    pub(in crate::projection) fn replay_fragment(&mut self, fragment: &Fragment, imported: bool) {
        self.replay_parameter_fragment(&fragment.dependencies, imported);
        self.binder_reads.extend_from_slice(&fragment.reads);
    }

    /// A call forwarding a prefix of its caller's formals unchanged has
    /// the same parameter ordinals, scalar offsets and field paths. There
    /// are no addresses, fold edges or binder reads to substitute. The
    /// callee summary was checked under this invocation's activation.
    pub(in crate::projection) fn forwards_summary_inputs(
        &self,
        arguments: &[dae::ExprId<'dae>],
    ) -> bool {
        #[cfg(test)]
        if self.cache.uncached_parameter_fragments {
            return false;
        }
        let Some(FunctionFrame::Summary { function, .. }) = self.function_frames.last() else {
            return false;
        };
        self.omitted.is_none() && arguments.iter().enumerate().all(|(index, &argument)| {
            matches!(
                self.node(argument).operation(),
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::FunctionParameter(input))
                    if input.function() == *function && input.ordinal() as usize == index
            )
        })
    }

    pub(in crate::projection) fn replay_parameter_fragment(
        &mut self,
        dependencies: &Arc<[FunctionParameterDependency]>,
        imported: bool,
    ) {
        let Some(FunctionFrame::Summary { function, .. }) = self.function_frames.last() else {
            unreachable!("only a function summary can replay its parameter fragment");
        };
        let function = function.index();
        let capture = self
            .function_summary_captures
            .last_mut()
            .expect("the completed fragment belongs to this active summary");
        assert_eq!(
            capture.function, function,
            "fragments cannot cross function-summary invocations"
        );
        if imported {
            capture
                .dependencies
                .insert_completed(dependencies, &self.cache.replay_plans);
        }
        // Construction of this completed fragment already captured every key
        // into its original invocation's global ordered summary. An imported
        // fragment first records the same parameter-relative inventory into
        // this invocation. All hits still replay into the active graph node
        // and independently recorded parent fragments.
        capture.folds.capture_completed(dependencies);
        capture.fragments.capture_completed(dependencies);
        capture.sweeps.capture_completed(dependencies);
    }

    /// Project one expression scalar, replaying a completed parameter
    /// fragment when the enclosing summary already captured it.
    pub(in crate::projection) fn expression(
        &mut self,
        expression: dae::ExprId<'dae>,
        scalar_index: usize,
    ) -> Result<(), ProjectionError> {
        if self.omitted.is_some_and(|omitted| omitted(expression))
            || self.expression_is_query_free(expression)
        {
            return Ok(());
        }
        let node = self.node(expression);
        if node.kind() == dae::ExpressionKind::Literal {
            return self.expect_scalar_index(node, scalar_index);
        }
        let fragment = self.begin_parameter_fragment(expression, None, scalar_index);
        if let Start::Cached(cached) | Start::Imported(cached) = &fragment {
            self.replay_fragment(cached, matches!(fragment, Start::Imported(_)));
            return Ok(());
        }
        let result = self.expression_uncached(expression, node, scalar_index);
        if matches!(fragment, Start::Checking) {
            self.finish_parameter_fragment(result.is_ok());
        }
        result
    }

    /// Defer one carried fold dependency to the enclosing summary's fold
    /// graph, or replay its completed dependencies.
    pub(in crate::projection) fn enqueue_fold(
        &mut self,
        fold: dae::FunctionFoldId<'dae>,
        carried: u32,
        field: Option<FieldPath>,
        scalar: usize,
    ) -> Result<(), ProjectionError> {
        let transition = self
            .view
            .function_fold(fold)
            .expect("checked fold resolves");
        let parent = self.view.domain(transition.domain()).unwrap().parent();
        let context = self.domain_contexts.for_domain(self.view, parent);
        // The node is keyed by its enclosing points, so it reads each of them
        // as surely as a binder value does.
        let parent_points = self.domain_contexts.snapshot(context);
        self.binder_reads
            .extend(parent_points.iter().map(|(domain, _)| *domain));
        let integer_profile = Arc::clone(
            &self
                .fold_summary_capture(fold.function())
                .expect("the active summary owns the fold profile")
                .integer_profile,
        );
        let node = fold_graph::FoldNode {
            activation: self.activation,
            integer_profile,
            fold,
            carried,
            field,
            scalar,
            initial: transition.initial_values().rhs(carried as usize).unwrap(),
            update: transition.update_values().rhs(carried as usize).unwrap(),
            parent: parent_points,
        };
        let node = self.cache.fold_nodes.intern(node);
        self.fold_summary_capture(fold.function())
            .unwrap()
            .folds
            .enqueue(node);
        Ok(())
    }
}
