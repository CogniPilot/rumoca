//! A template call that names a span's source as `file:line:column`.

use minijinja::{Error, ErrorKind, State, Value, value::Object};
use rumoca_core::{SourceMap, Span};
use std::{fmt, sync::Arc};

use crate::views::source_trace::SourceTraceResolver;

/// `source_location(span)`: the span's place in the source it was compiled
/// from, `file:line:column`, with an absolute path cut to its file name, so a
/// rendered artifact that ships (the web demo's layout) names no host path;
/// `none` for a span whose source the map doesn't hold.
pub(super) struct SourceLocations(pub(super) Arc<SourceMap>);

impl fmt::Debug for SourceLocations {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("SourceLocations").finish_non_exhaustive()
    }
}

impl Object for SourceLocations {
    fn call(self: &Arc<Self>, _state: &State<'_, '_>, args: &[Value]) -> Result<Value, Error> {
        let [span] = args else {
            return Err(Error::new(
                ErrorKind::InvalidOperation,
                "source_location takes one span",
            ));
        };
        let span: Span = serde_json::to_value(span)
            .and_then(serde_json::from_value)
            .map_err(|error| Error::new(ErrorKind::InvalidOperation, error.to_string()))?;
        Ok(SourceTraceResolver::new(&self.0)
            .trace(&span)
            .and_then(|trace| trace.display_location())
            .map_or(Value::from(()), Value::from))
    }
}
