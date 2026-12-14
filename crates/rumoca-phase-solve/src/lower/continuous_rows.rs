//! Matched source row views shared by derivative substitution and initialization.

use super::{
    LoweredLayout, MatchedProjection, MatchingRows, ScalarRowSource, continuous_scalar_row_count,
    first_model_span, owner_provenance, scalar_count,
};
use crate::LowerError;
use rumoca_core::Span;
use rumoca_ir_dae as dae;
use rumoca_ir_solve::AffineOutputOrdinalImage;
use rumoca_phase_structural::UnknownId;
use std::borrow::Cow;
use std::collections::HashMap;

/// Source equations named by the structural matching. Tensor and structured
/// rows retain their exact component and enclosing domain point.
#[derive(Default)]
pub(super) struct ContinuousRowIndex<'dae> {
    rows: HashMap<UnknownId<'dae>, ScalarRowSource<'dae>>,
    compact_families: Vec<CompactFamilyDefinition<'dae>>,
}

struct CompactFamilyDefinition<'dae> {
    source: dae::ContinuousFamilyId<'dae>,
    variable: dae::AlgebraicId<'dae>,
    family: dae::StructuredFamilyView<'dae>,
    domain: dae::DomainView<'dae>,
    image: AffineOutputOrdinalImage,
}

impl<'dae> CompactFamilyDefinition<'dae> {
    fn source_at(&self, point: usize) -> Option<ScalarRowSource<'dae>> {
        let tuple = self
            .domain
            .structured()
            .index_tuple_at(point)
            .expect("retained checked domain remains valid")?;
        Some(ScalarRowSource {
            expression: self.family.bodies().get(0)?,
            scalar: self
                .family
                .scalar_view()
                .body_scalar(point, self.domain.extents())?,
            domain_point: Some((self.family.domain(), tuple)),
        })
    }
}

impl<'dae> ContinuousRowIndex<'dae> {
    pub(super) fn has_affine_algebraic_source(
        &self,
        source: dae::ContinuousFamilyId<'dae>,
    ) -> bool {
        self.compact_families
            .iter()
            .any(|family| family.source == source)
    }

    pub(super) fn derivative_sources(
        &self,
    ) -> impl Iterator<Item = rumoca_phase_structural::MatchedDerivativeSource<'dae>> + '_ {
        self.rows.iter().filter_map(|(unknown, row)| match unknown {
            UnknownId::Derivative { state, scalar } => {
                Some(rumoca_phase_structural::MatchedDerivativeSource {
                    state: *state,
                    state_scalar: *scalar as usize,
                    expression: row.expression,
                    expression_scalar: row.scalar,
                    domain_point: row.domain_point.clone(),
                })
            }
            UnknownId::Algebraic { .. } | UnknownId::Solver(_) | UnknownId::Unmatched { .. } => {
                None
            }
        })
    }

    /// The matched row of every algebraic scalar, compact family scalars
    /// included at their own domain points.
    pub(super) fn algebraic_sources(
        &self,
    ) -> impl Iterator<Item = rumoca_phase_structural::MatchedAlgebraicSource<'dae>> + '_ {
        let rows = self.rows.iter().filter_map(|(unknown, row)| match unknown {
            UnknownId::Algebraic { variable, scalar } => {
                Some(rumoca_phase_structural::MatchedAlgebraicSource {
                    variable: *variable,
                    scalar: *scalar as usize,
                    expression: row.expression,
                    expression_scalar: row.scalar,
                    domain_point: row.domain_point.clone(),
                })
            }
            UnknownId::Derivative { .. } | UnknownId::Solver(_) | UnknownId::Unmatched { .. } => {
                None
            }
        });
        let compact = self.compact_families.iter().flat_map(|recipe| {
            (0..recipe.domain.scalar_count() as usize).filter_map(move |point| {
                let scalar = recipe.image.output_at(point)?;
                let source = recipe.source_at(point)?;
                Some(rumoca_phase_structural::MatchedAlgebraicSource {
                    variable: recipe.variable,
                    scalar,
                    expression: source.expression,
                    expression_scalar: source.scalar,
                    domain_point: source.domain_point,
                })
            })
        });
        rows.chain(compact)
    }

    pub(super) fn definition(
        &self,
        state: dae::StateId<'dae>,
        scalar: usize,
    ) -> Option<&ScalarRowSource<'dae>> {
        let scalar = u32::try_from(scalar).ok()?;
        self.rows.get(&UnknownId::Derivative { state, scalar })
    }

    pub(super) fn algebraic_definition(
        &self,
        variable: dae::AlgebraicId<'dae>,
        scalar: usize,
    ) -> Option<Cow<'_, ScalarRowSource<'dae>>> {
        let scalar_index = u32::try_from(scalar).ok()?;
        if let Some(source) = self.rows.get(&UnknownId::Algebraic {
            variable,
            scalar: scalar_index,
        }) {
            return Some(Cow::Borrowed(source));
        }
        self.compact_families
            .iter()
            .filter(|recipe| recipe.variable == variable)
            .find_map(|recipe| {
                let point = recipe.image.ordinal_of(scalar)?;
                recipe.source_at(point).map(Cow::Owned)
            })
    }

    #[cfg(test)]
    pub(super) fn storage_counts(&self) -> (usize, usize) {
        (self.rows.len(), self.compact_families.len())
    }
}

pub(super) fn index_continuous_rows<'dae>(
    view: dae::DaeView<'dae>,
    matching: &MatchingRows<'dae>,
    stages: &[MatchedProjection<'dae>],
    layout: &LoweredLayout<'dae>,
) -> Result<ContinuousRowIndex<'dae>, LowerError> {
    let mut rows = HashMap::new();
    let mut compact_families = Vec::new();
    let mut row = 0usize;
    for owner in view.continuous_owners() {
        let span = owner_provenance(owner).span();
        match owner {
            dae::ContinuousOwnerView::Residual { equation, .. } => {
                for scalar in 0..scalar_count(view, equation.residual()) {
                    insert_matched_row(
                        matching,
                        row,
                        ScalarRowSource {
                            expression: equation.residual(),
                            scalar,
                            domain_point: None,
                        },
                        &mut rows,
                        span,
                    )?;
                    row += 1;
                }
            }
            dae::ContinuousOwnerView::Structured { id, family } => {
                let end = row
                    .checked_add(family.scalar_rows() as usize)
                    .ok_or_else(|| LowerError::contract("continuous row ordinal overflow", span))?;
                if let Some(recipe) =
                    compact_family_definition(view, layout, stages, id, family, row..end)?
                {
                    compact_families.push(recipe);
                    row = end;
                } else {
                    row = index_family_rows(view, matching, row, family, &mut rows, span)?;
                }
            }
        }
    }
    if row != continuous_scalar_row_count(view)? {
        return Err(LowerError::contract(
            "continuous row enumeration disagrees with the checked row count",
            first_model_span(view),
        ));
    }
    for (unknown, source) in &rows {
        if matches!(unknown, UnknownId::Algebraic { variable, scalar } if compact_families
            .iter()
            .any(|family| family.variable == *variable && family.image.ordinal_of(*scalar as usize).is_some()))
        {
            let span = view
                .expression(source.expression)
                .expect("indexed source expression resolves")
                .provenance()
                .span();
            return Err(LowerError::contract(
                "two continuous rows matched the same unknown",
                span,
            ));
        }
    }
    Ok(ContinuousRowIndex {
        rows,
        compact_families,
    })
}

fn compact_family_definition<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
    stages: &[MatchedProjection<'dae>],
    source: dae::ContinuousFamilyId<'dae>,
    family: dae::StructuredFamilyView<'dae>,
    rows: std::ops::Range<usize>,
) -> Result<Option<CompactFamilyDefinition<'dae>>, LowerError> {
    for stage in stages {
        let MatchedProjection::Family(matched) = stage else {
            continue;
        };
        let Some(context) = matched.matching().context() else {
            continue;
        };
        if context.source() != source {
            continue;
        }
        let Some([UnknownId::Algebraic { variable, .. }]) = context.declaration_bases() else {
            continue;
        };
        if let Some(image) =
            matched.paired_declaration_image(view, layout, source, *variable, &rows)?
        {
            return Ok(Some(CompactFamilyDefinition {
                source,
                variable: *variable,
                family,
                domain: view
                    .domain(context.domain())
                    .expect("checked matching source domain resolves"),
                image,
            }));
        }
    }
    Ok(None)
}

fn index_family_rows<'dae>(
    view: dae::DaeView<'dae>,
    matching: &MatchingRows<'dae>,
    mut row: usize,
    family: dae::StructuredFamilyView<'dae>,
    rows: &mut HashMap<UnknownId<'dae>, ScalarRowSource<'dae>>,
    span: Span,
) -> Result<usize, LowerError> {
    for source in family_row_sources(view, family) {
        insert_matched_row(matching, row, source, rows, span)?;
        row += 1;
    }
    Ok(row)
}

/// The scalar rows of a structured family in row order: per domain point,
/// one row per body, each with its point's index values.
pub(super) fn family_row_sources<'dae>(
    view: dae::DaeView<'dae>,
    family: dae::StructuredFamilyView<'dae>,
) -> Vec<ScalarRowSource<'dae>> {
    let domain = view
        .domain(family.domain())
        .expect("checked family domain resolves");
    let mut sources = Vec::with_capacity(family.scalar_rows() as usize);
    for point in 0..domain.scalar_count() as usize {
        let values = domain
            .structured()
            .index_tuple_at(point)
            .expect("checked domain remains valid")
            .expect("checked point ordinal is in range");
        for body in family.bodies().iter() {
            let scalar = family
                .scalar_view()
                .body_scalar(point, domain.extents())
                .expect("checked family view projects its domain point");
            sources.push(ScalarRowSource {
                expression: body,
                scalar,
                domain_point: Some((family.domain(), values.clone())),
            });
        }
    }
    sources
}

fn insert_matched_row<'dae>(
    matching: &MatchingRows<'dae>,
    row: usize,
    source: ScalarRowSource<'dae>,
    rows: &mut HashMap<UnknownId<'dae>, ScalarRowSource<'dae>>,
    span: Span,
) -> Result<(), LowerError> {
    let Some(unknown) = matching.get(&row) else {
        return Ok(());
    };
    if rows.insert(unknown, source).is_some() {
        return Err(LowerError::contract(
            "two continuous rows matched the same unknown",
            span,
        ));
    }
    Ok(())
}
