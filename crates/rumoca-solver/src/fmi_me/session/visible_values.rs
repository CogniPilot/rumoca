//! Visible values in a stable order, read without rebuilding their names.

use indexmap::IndexMap;

use super::{MeSessionError, MeSimulationSession};

/// Where each output value and recorded input lands in the visible order.
#[derive(Debug)]
pub(super) struct VisibleLayout {
    /// Changes whenever the order is derived again.
    stamp: u64,
    /// The recorded input names this layout was built for, in record order.
    inputs: Vec<String>,
    /// The visible position of each output value, in output order.
    output_positions: Vec<usize>,
    /// The visible position of each recorded input, in record order.
    input_positions: Vec<usize>,
    len: usize,
}

impl MeSimulationSession<'_, '_> {
    /// The names [`Self::visible_values`] keys, in its order.
    pub fn visible_value_names(&self) -> Result<Vec<String>, MeSessionError> {
        Ok(self.visible_values_with_names()?.into_keys().collect())
    }

    /// The values [`Self::visible_values`] returns, in the order of
    /// [`Self::visible_value_names`], without building any name.
    ///
    /// The order is derived once from the output names and the recorded input
    /// names, and derived again only when the recorded inputs change. The
    /// returned stamp changes exactly when the order does, so a caller keeps
    /// the names it read for one stamp.
    pub fn visible_value_vector(&self, values: &mut Vec<f64>) -> Result<u64, MeSessionError> {
        let outputs = self.output_values()?;
        let mut layout = self.visible_layout.borrow_mut();
        let current = layout.as_ref().is_some_and(|layout| {
            layout.output_positions.len() == outputs.len()
                && layout.inputs.len() == self.host.inputs.len()
                && layout
                    .inputs
                    .iter()
                    .zip(self.host.inputs.keys())
                    .all(|(cached, recorded)| cached == recorded)
        });
        if !current {
            let stamp = layout
                .as_ref()
                .map_or(1, |layout| layout.stamp.wrapping_add(1));
            *layout = Some(self.visible_layout_for(outputs.len(), stamp)?);
        }
        let layout = layout
            .as_ref()
            .expect("the visible layout was just derived");
        values.clear();
        values.resize(layout.len, 0.0);
        for (position, value) in layout.output_positions.iter().zip(&outputs) {
            values[*position] = *value;
        }
        for (position, value) in layout.input_positions.iter().zip(self.host.inputs.values()) {
            values[*position] = *value;
        }
        Ok(layout.stamp)
    }

    /// Replay `visible_values`'s keyed insertion order once: a repeated name
    /// keeps its first position and takes the later value.
    fn visible_layout_for(
        &self,
        output_count: usize,
        stamp: u64,
    ) -> Result<VisibleLayout, MeSessionError> {
        let names = self.output_names()?;
        if names.len() != output_count {
            return Err(MeSessionError::Contract {
                reason: format!(
                    "the component returned {output_count} output values for {} declared outputs",
                    names.len()
                ),
            });
        }
        let mut order: IndexMap<&str, ()> = IndexMap::with_capacity(names.len());
        let output_positions = names
            .iter()
            .map(|name| order.insert_full(name.as_str(), ()).0)
            .collect();
        let input_positions = self
            .host
            .inputs
            .keys()
            .map(|name| order.insert_full(name.as_str(), ()).0)
            .collect();
        Ok(VisibleLayout {
            stamp,
            inputs: self.host.inputs.keys().cloned().collect(),
            output_positions,
            input_positions,
            len: order.len(),
        })
    }
}
