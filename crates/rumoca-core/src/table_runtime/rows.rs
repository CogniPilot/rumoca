//! Row storage for the native table descriptor.

use super::{ExternalTableData, TableRuntimeError, akima::Column};
use serde::{Deserialize, Serialize};
use std::ops::{Deref, DerefMut};
use std::sync::{Arc, OnceLock};

#[cfg(test)]
mod tests;

/// A table's numeric rows and their derived interpolation data share one
/// lifetime. The wire format contains only the original rows.
#[derive(Clone, Default, Serialize, Deserialize)]
#[serde(transparent)]
pub struct TableRows(Arc<Storage>);

#[derive(Default, Serialize, Deserialize)]
#[serde(transparent)]
struct Storage {
    rows: Vec<Vec<f64>>,
    #[serde(skip)]
    columns: OnceLock<Box<[OnceLock<Box<Column>>]>>,
}

impl Clone for Storage {
    fn clone(&self) -> Self {
        Self {
            rows: self.rows.clone(),
            columns: OnceLock::new(),
        }
    }
}

impl From<Vec<Vec<f64>>> for TableRows {
    fn from(rows: Vec<Vec<f64>>) -> Self {
        Self(Arc::new(Storage {
            rows,
            columns: OnceLock::new(),
        }))
    }
}

impl FromIterator<Vec<f64>> for TableRows {
    fn from_iter<T: IntoIterator<Item = Vec<f64>>>(rows: T) -> Self {
        Self::from(rows.into_iter().collect::<Vec<_>>())
    }
}

impl std::fmt::Debug for TableRows {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.0.rows.fmt(f)
    }
}

impl Deref for TableRows {
    type Target = Vec<Vec<f64>>;

    fn deref(&self) -> &Self::Target {
        &self.0.rows
    }
}

impl DerefMut for TableRows {
    fn deref_mut(&mut self) -> &mut Self::Target {
        let storage = Arc::make_mut(&mut self.0);
        storage.columns.take();
        &mut storage.rows
    }
}

impl ExternalTableData {
    /// Share only a successfully read physical column. Selection, table IDs,
    /// time shifts and extrapolation remain properties of each lookup.
    pub(super) fn akima_column(&self, column: usize) -> Result<&Column, TableRuntimeError> {
        let columns = self.data.0.columns.get_or_init(|| {
            let width = self.data.first().map_or(0, Vec::len);
            (0..width).map(|_| OnceLock::new()).collect()
        });
        let slot = columns
            .get(column)
            .ok_or(TableRuntimeError::InvalidDataShape {
                table_id: self.id,
                reason: "row is missing the selected output column",
            })?;
        if let Some(cached) = slot.get() {
            return Ok(cached);
        }
        let read = Column::read(self, column)?;
        Ok(slot.get_or_init(|| Box::new(read)))
    }
}
