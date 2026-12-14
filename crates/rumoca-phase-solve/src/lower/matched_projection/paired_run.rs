//! Exact source-order paired projections within a declaration.

use super::{CheckedFamilyStorage, LoweredLayout, MatchedFamily, checked_storage_run, dae, solve};
use crate::LowerError;
use std::ops::Range;

pub(in crate::lower) struct MatchedDeclarationRowRun<'view, 'dae> {
    family: &'view MatchedFamily<'dae>,
    declaration_index: usize,
    storage: solve::SolveVariableStorageRun,
    y_range: Range<usize>,
}

impl<'dae> MatchedFamily<'dae> {
    pub(in crate::lower) fn affine_projection_run(
        &self,
        view: dae::DaeView<'dae>,
        layout: &LoweredLayout<'dae>,
        residual: &solve::ComputeBlock,
    ) -> Result<Option<solve::ProjectionStage>, LowerError> {
        let Some(context) = self.matching.context() else {
            return Ok(None);
        };
        let Some([rumoca_phase_structural::UnknownId::Algebraic { variable, .. }]) =
            context.declaration_bases()
        else {
            return Ok(None);
        };
        let rows = self.matching.row_range();
        let Some((storage, domain)) =
            self.paired_declaration_storage(view, layout, context.source(), *variable, &rows)?
        else {
            return Ok(None);
        };
        let mut map = storage.scalar_image;
        map.start = storage
            .y_bounds
            .start
            .checked_add(map.start)
            .ok_or_else(|| {
                LowerError::contract(
                    "affine projection target overflows Y storage",
                    self.matching.span(),
                )
            })?;
        solve::ProjectionStage::singleton_affine_run(
            rows.start,
            variable.index() as usize,
            domain.structured(),
            map,
            residual,
            &layout.layout,
        )
        .map_err(|error| LowerError::contract(error.to_string(), self.matching.span()))
    }

    pub(in crate::lower) fn full_declaration_row_run(
        &self,
        view: dae::DaeView<'dae>,
        layout: &LoweredLayout<'dae>,
    ) -> Result<Option<MatchedDeclarationRowRun<'_, 'dae>>, LowerError> {
        let Some(context) = self.matching.context() else {
            return Ok(None);
        };
        let Some([rumoca_phase_structural::UnknownId::Algebraic { variable, .. }]) =
            context.declaration_bases()
        else {
            return Ok(None);
        };
        self.declaration_row_run(
            view,
            layout,
            context.source(),
            *variable,
            &self.matching.row_range(),
        )
    }
    pub(in crate::lower) fn declaration_row_run(
        &self,
        view: dae::DaeView<'dae>,
        layout: &LoweredLayout<'dae>,
        source: dae::ContinuousFamilyId<'dae>,
        target: dae::AlgebraicId<'dae>,
        rows: &Range<usize>,
    ) -> Result<Option<MatchedDeclarationRowRun<'_, 'dae>>, LowerError> {
        let Some((storage, domain)) =
            self.paired_declaration_storage(view, layout, source, target, rows)?
        else {
            return Ok(None);
        };
        if storage.scalar_image.start != 0
            || storage.run.scalar_count != self.matching.point_count()
        {
            return Ok(None);
        }
        let dense =
            solve::TensorOutputMap::dense_contiguous(0, domain.structured()).map_err(|error| {
                LowerError::contract(
                    format!("paired declaration image: {error:?}"),
                    self.matching.span(),
                )
            })?;
        if !dense
            .strides
            .iter()
            .all(|term| storage.scalar_image.strides.get(term.dimension) == Some(term))
        {
            return Ok(None);
        }
        Ok(Some(MatchedDeclarationRowRun {
            family: self,
            declaration_index: target.index() as usize,
            storage: storage.run,
            y_range: storage.y_bounds,
        }))
    }

    pub(in crate::lower) fn paired_declaration_image(
        &self,
        view: dae::DaeView<'dae>,
        layout: &LoweredLayout<'dae>,
        source: dae::ContinuousFamilyId<'dae>,
        target: dae::AlgebraicId<'dae>,
        rows: &Range<usize>,
    ) -> Result<Option<solve::AffineOutputOrdinalImage>, LowerError> {
        let Some((storage, domain)) =
            self.paired_declaration_storage(view, layout, source, target, rows)?
        else {
            return Ok(None);
        };
        storage
            .scalar_image
            .checked_ordinal_image(domain.structured())
            .map_err(|error| {
                LowerError::contract(
                    format!("paired declaration image: {error:?}"),
                    self.matching.span(),
                )
            })
    }

    fn paired_declaration_storage(
        &self,
        view: dae::DaeView<'dae>,
        layout: &LoweredLayout<'dae>,
        source: dae::ContinuousFamilyId<'dae>,
        target: dae::AlgebraicId<'dae>,
        rows: &Range<usize>,
    ) -> Result<Option<(CheckedFamilyStorage, dae::DomainView<'dae>)>, LowerError> {
        let Some(context) = self.matching.context() else {
            return Ok(None);
        };
        if context.source() != source
            || self.matching.equations_per_point() != 1
            || self.matching.row_range() != *rows
        {
            return Ok(None);
        }
        let Some([rumoca_phase_structural::UnknownId::Algebraic { variable, scalar }]) =
            context.declaration_bases()
        else {
            return Ok(None);
        };
        let [Some(storage)] = self.storage_runs.as_ref() else {
            return Ok(None);
        };
        if *variable != target {
            return Ok(None);
        }
        let domain = view.domain(context.domain()).ok_or_else(|| {
            LowerError::contract(
                "paired source domain does not resolve",
                self.matching.span(),
            )
        })?;
        let current = checked_storage_run(
            layout,
            &self.matching,
            0,
            target,
            *scalar,
            domain.structured(),
        )?;
        if current.run != *storage {
            return Err(LowerError::contract(
                "paired family storage belongs to another layout",
                self.matching.span(),
            ));
        }
        Ok(Some((current, domain)))
    }
}

impl MatchedDeclarationRowRun<'_, '_> {
    pub(in crate::lower) fn declaration_storage(&self) -> (usize, solve::SolveVariableStorageRun) {
        (self.declaration_index, self.storage)
    }
    pub(in crate::lower) fn rows(&self) -> Range<usize> {
        self.family.matching.row_range()
    }

    pub(in crate::lower) fn y_range(&self) -> Range<usize> {
        self.y_range.clone()
    }
}
