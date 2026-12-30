// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use crate::Result;
use serde::Serialize;
use serde_json::{Value, json};
use std::collections::BTreeMap;

#[derive(Default)]
pub(super) struct Report(BTreeMap<&'static str, (f64, f64)>);
impl Report {
    pub(super) fn check(
        &mut self,
        label: &'static str,
        x: impl Serialize,
        y: &Value,
        limit: f64,
    ) -> Result<()> {
        let score = error(&serde_json::to_value(x)?, y)?;
        let entry = self.0.entry(label).or_insert((0., limit));
        entry.0 = entry.0.max(score);
        Ok(())
    }
    pub(super) fn finish(self) -> Value {
        let passed = self.0.values().all(|(err, limit)| err <= limit);
        json!({"passed":passed,"max_abs_and_limit":self.0})
    }
}

fn error(x: &Value, y: &Value) -> Result<f64> {
    match (x, y) {
        (Value::Array(a), Value::Array(b)) if a.len() == b.len() => {
            let mut max: f64 = 0.;
            for (i, j) in a.iter().zip(b) {
                max = max.max(error(i, j)?);
            }
            Ok(max)
        }
        _ => {
            let a = x.as_f64().ok_or("nonfinite or malformed learner output")?;
            let b = y.as_f64().ok_or("invalid reference shape")?;
            Ok((a - b).abs())
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn identical_values_with_different_shapes_cannot_pass() {
        assert!(error(&json!([[1], [2]]), &json!([[1, 2]])).is_err());
        assert!(error(&json!([1, 2]), &json!([1, null])).is_err());
        let mut report = Report::default();
        assert!(
            report
                .check("weight", [1., 0.], &json!([1., 0.25]), 0.2)
                .is_ok()
        );
        assert!(
            report
                .check("weight", [0., 0.], &json!([0., 0.]), 0.2)
                .is_ok()
        );
        assert_eq!(report.finish()["passed"], false);
    }
}
