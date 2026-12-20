//! Conservative indexed reads retain the bounds of independently known axes.

use super::*;
use std::ops::Range;

impl<'dae> Projection<'_, 'dae> {
    pub(super) fn project_partial_index(
        &mut self,
        base: dae::ExprId<'dae>,
        subscripts: dae::SubscriptsView<'dae>,
        result_dimensions: &[u32],
        result_index: usize,
    ) -> Result<(), ProjectionError> {
        let Some(axes) = self.partial_index_axes(base, subscripts, result_dimensions, result_index)
        else {
            return self.all_scalars(base);
        };
        if axes.iter().all(|(extent, bounds)| bounds == &(0..*extent)) {
            return self.all_scalars(base);
        }
        self.visit_index_axes(base, &axes)
    }

    fn partial_index_axes(
        &mut self,
        base: dae::ExprId<'dae>,
        subscripts: dae::SubscriptsView<'dae>,
        result_dimensions: &[u32],
        result_index: usize,
    ) -> Option<Vec<(u32, Range<u32>)>> {
        let coordinates = row_major_coordinates(result_dimensions, result_index)?;
        let mut remaining = coordinates.into_iter();
        let shape = self.node(base).value_type().dimensions();
        let mut axes = Vec::with_capacity(shape.len());
        for (axis, &extent) in shape.iter().enumerate() {
            let bounds = match subscripts.get(axis) {
                Some(dae::SubscriptView::Index {
                    expression,
                    provenance,
                }) => match self.integer(expression, 0) {
                    Ok(index) => {
                        let index = checked_index(index, extent, provenance.span()).ok()?;
                        index..index + 1
                    }
                    Err(ProjectionError::DynamicSubscript { .. }) => 0..extent,
                    Err(_) => return None,
                },
                Some(dae::SubscriptView::Whole { .. }) | None => {
                    let coordinate = remaining.next()?;
                    coordinate..coordinate + 1
                }
                Some(dae::SubscriptView::Slice { .. }) => return None,
            };
            axes.push((extent, bounds));
        }
        Some(axes)
    }

    fn visit_index_axes(
        &mut self,
        base: dae::ExprId<'dae>,
        axes: &[(u32, Range<u32>)],
    ) -> Result<(), ProjectionError> {
        let cells = axes.iter().map(|(_, bounds)| bounds.len()).product();
        for mut ordinal in 0..cells {
            let mut scalar = 0;
            let mut stride = 1;
            for (extent, bounds) in axes.iter().rev() {
                scalar += (bounds.start as usize + ordinal % bounds.len()) * stride;
                ordinal /= bounds.len();
                stride *= *extent as usize;
            }
            self.expression(base, scalar)?;
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_core::{SourceMap, Span, VarName};

    #[test]
    fn dynamic_row_indices_preserve_the_selected_column_in_reads_and_writes() {
        let mut sources = SourceMap::new();
        let text = "B = A[i,:]; A[i,:] := row;";
        let source = sources.add("dynamic_row.mo", text);
        let at = dae::DaeProvenance::source(Span::from_offsets(source, 0, text.len())).unwrap();
        let mut roots = [0; 2];
        let model = dae::Dae::construct(sources, |model| {
            let (matrix, vector, integer) = model.types(|types| {
                Ok((
                    types.derived(dae::ValueType::array(dae::ScalarType::Real, [2, 3]), at)?,
                    types.derived(dae::ValueType::array(dae::ScalarType::Real, [3]), at)?,
                    types.derived(dae::ValueType::scalar(dae::ScalarType::Integer), at)?,
                ))
            })?;
            let (base, replacement, index) = model.variables(|variables| {
                Ok((
                    variables.algebraic(VarName::new("base"), matrix, at, Default::default())?,
                    variables.algebraic(VarName::new("row"), vector, at, Default::default())?,
                    variables.input(
                        VarName::new("i"),
                        integer,
                        dae::InputVariability::Discrete,
                        at,
                        Default::default(),
                    )?,
                ))
            })?;
            model.expressions(|e| {
                let base = e.at(at).coordinate(dae::CoordinateInput::Algebraic(base))?;
                let row = e
                    .at(at)
                    .coordinate(dae::CoordinateInput::Algebraic(replacement))?;
                let index = e.at(at).coordinate(dae::CoordinateInput::Input(index))?;
                let axes = [
                    dae::Subscript::Index {
                        expression: index,
                        provenance: at,
                    },
                    dae::Subscript::Whole { provenance: at },
                ];
                roots[0] = e.at(at).index(base, axes.clone())?.index();
                roots[1] = e.at(at).array_update(base, row, axes)?.index();
                Ok(())
            })
        })
        .unwrap();
        let [read, write] = model.inspect(|view| {
            roots.map(|root| {
                let mut cells = Vec::new();
                let mut index_reads = 0;
                for_each_scalar_coordinate(
                    view,
                    view.expression_id(root as usize).unwrap(),
                    1,
                    None,
                    |coordinate, index| match coordinate {
                        dae::CoordinateView::Algebraic(variable) => {
                            cells.push((variable.index(), index))
                        }
                        dae::CoordinateView::Input(_) => index_reads += 1,
                        unexpected => panic!("unexpected coordinate {unexpected:?}"),
                    },
                )
                .unwrap();
                assert_eq!(index_reads, 1);
                cells
            })
        });
        assert_eq!(read, [(0, 1), (0, 4)]);
        assert_eq!(write, [(0, 1), (1, 1)]);
    }
}
