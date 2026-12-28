//! The walk of a fold's points, which ends after the first pass when that
//! pass reads no binder of the fold.
use super::{ALL_DOMAINS, Projection, ProjectionError, dae};

impl<'dae> Projection<'_, 'dae> {
    pub(super) fn project_fold_points(
        &mut self,
        domain: dae::DomainId<'dae>,
        point: impl FnMut(&mut Self) -> Result<(), ProjectionError>,
    ) -> Result<(), ProjectionError> {
        let points = self
            .view
            .domain(domain)
            .unwrap()
            .structured()
            .index_tuple_iter()
            .expect("checked fold domain remains representable");
        self.walk_fold_points(domain, points, point)
    }

    /// Project `point` at each of `points` of `domain`, in order. The first
    /// must be the domain's first point, so a first pass that reads no binder
    /// ends the walk as it does for the whole domain.
    pub(super) fn walk_fold_points(
        &mut self,
        domain: dae::DomainId<'dae>,
        points: impl IntoIterator<Item = Vec<i64>>,
        mut point: impl FnMut(&mut Self) -> Result<(), ProjectionError>,
    ) -> Result<(), ProjectionError> {
        let reads = self.binder_reads.len();
        for (pass, indices) in points.into_iter().enumerate() {
            #[cfg(test)]
            {
                self.cache.fold_point_walks += 1;
            }
            self.domain_contexts.push(domain, indices);
            let projected = point(self);
            self.domain_contexts.pop();
            projected?;
            // A pass reaches its point only through a binder value of this
            // fold's domain or one nested in it. A first pass that read none
            // projected exactly what every later pass would: the same
            // coordinates, parameter dependencies and fold edges, which a
            // summary records once each in first-occurrence order. A `while`
            // loop compacted to `for w in 1:B loop if c then S end if` is such
            // a fold whenever its body never reads `w`.
            if pass == 0
                && (!self.read_binder_within(reads, domain) || !self.uses_binder_value(domain))
            {
                break;
            }
        }
        self.forget_binder_reads_within(reads, domain);
        Ok(())
    }

    /// A nested fold records its entire enclosing point for replay, even
    /// when its outer loop is a compacted while with an unused counter.
    /// Such a key change cannot affect the result. Only an explicit Binder
    /// coordinate can observe that counter, including through a conditional
    /// subscript. Index the whole checked arena once so that the proof also
    /// covers deferred reads in nested folds and shared expressions.
    fn uses_binder_value(&mut self, domain: dae::DomainId<'dae>) -> bool {
        let referenced = self
            .cache
            .bound_values
            .get_or_insert_with(|| bound_values(self.view));
        referenced[domain.index() as usize]
    }

    /// Whether a binder value read since `reads` belongs to `domain` or a
    /// domain nested in it.
    pub(super) fn read_binder_within(&self, reads: usize, domain: dae::DomainId<'dae>) -> bool {
        self.binder_reads[reads..].iter().any(|&read| {
            read == ALL_DOMAINS
                || self
                    .view
                    .domain_id(read as usize)
                    .is_some_and(|read| self.domain_is_within(read, domain))
        })
    }

    /// Drop the reads of `domain` and its nested domains made since `reads`:
    /// enclosing folds are told apart by their own domains, so only the other
    /// reads still bear on them (once each).
    pub(super) fn forget_binder_reads_within(&mut self, reads: usize, domain: dae::DomainId<'dae>) {
        let mut kept = self.binder_reads.split_off(reads);
        kept.retain(|&read| {
            read == ALL_DOMAINS
                || !self
                    .view
                    .domain_id(read as usize)
                    .is_some_and(|read| self.domain_is_within(read, domain))
        });
        kept.sort_unstable();
        kept.dedup();
        self.binder_reads.extend(kept);
    }
}

fn bound_values(view: dae::DaeView<'_>) -> Box<[bool]> {
    let mut referenced = vec![false; view.domain_count()];
    for index in 0..view.expression_count() {
        let id = view.expression_id(index).expect("checked expression index");
        let node = view.expression(id).expect("checked expression");
        if let dae::ExpressionOperation::Coordinate(dae::CoordinateView::Binder(binder)) =
            node.operation()
        {
            referenced[binder.domain().index() as usize] = true;
        }
    }
    referenced.into_boxed_slice()
}
