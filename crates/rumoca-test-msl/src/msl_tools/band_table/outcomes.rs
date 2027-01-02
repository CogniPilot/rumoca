//! A comparator candidate has exactly one outcome (SPEC_0033). Validate the
//! partition before either raw report can assign a band, and on the same
//! comparator bytes used to bind a saved table.

use super::{BandRow, TraceExitKind, TraceExitRecord, ensure_metric_identity};
use anyhow::{Context, Result, bail};
use serde::Deserialize;
use serde_json::{Map, Value};
use std::collections::{BTreeMap, BTreeSet};

type Object = Map<String, Value>;

pub(in crate::msl_tools) struct Comparison<'a> {
    pub(super) models: &'a Object,
    pub(super) exits: Exits<'a>,
}

impl<'a> Comparison<'a> {
    pub(in crate::msl_tools) fn read(trace: &'a Value, missing: &'static str) -> Result<Self> {
        let header = trace.as_object().context(missing)?;
        let models = header
            .get("models")
            .and_then(Value::as_object)
            .context(missing)?;
        let exits = Exits::read(header, models.len(), |name| models.contains_key(name))?;
        Ok(Self { models, exits })
    }
}

pub(super) struct Exits<'a> {
    pub(super) missing: Option<&'a Object>,
    pub(super) skipped: Option<&'a Object>,
    pub(super) nonidentifiable: Option<&'a Object>,
}

impl<'a> Exits<'a> {
    fn read(
        header: &'a Object,
        compared: usize,
        is_compared: impl Fn(&str) -> bool,
    ) -> Result<Self> {
        check_count(header, "models_compared", compared)?;
        let read_map = |key, count| -> Result<Option<&'a Object>> {
            let entries = header
                .get(key)
                .map(|value| {
                    value
                        .as_object()
                        .with_context(|| format!("trace comparison `{key}` must be an object"))
                })
                .transpose()?;
            check_count(header, count, entries.map_or(0, Object::len))?;
            Ok(entries)
        };
        let exits = Self {
            missing: read_map("missing_trace", "missing_trace_models")?,
            skipped: read_map("skipped", "skipped_models")?,
            nonidentifiable: read_map("trace_nonidentifiable", "trace_nonidentifiable_models")?,
        };
        let mut names = BTreeSet::new();
        let maps = [exits.missing, exits.skipped, exits.nonidentifiable];
        for name in maps.into_iter().flatten().flat_map(Object::keys) {
            if is_compared(name) || !names.insert(name) {
                bail!("multiple trace outcomes for `{name}`");
            }
        }
        check_count(header, "models_candidate", compared + names.len())?;
        if let Some(count) = declared(header, "policy_excluded_models")? {
            exits.check_policy_count(count)?;
        }
        Ok(exits)
    }

    // Legacy strings cannot distinguish policy from a comparator failure.
    // Count only what typed records prove and bound the unknown remainder.
    fn check_policy_count(&self, count: usize) -> Result<()> {
        let mut policy = 0;
        let mut unknown = 0;
        for entry in self.skipped.into_iter().flat_map(Object::values) {
            match TraceExitRecord::deserialize(entry) {
                Ok(record) => policy += usize::from(record.kind == TraceExitKind::PolicyExcluded),
                Err(_) => unknown += 1,
            }
        }
        if !(policy..=policy + unknown).contains(&count) {
            bail!("declares policy_excluded_models={count} inconsistent with skipped entries");
        }
        Ok(())
    }
}

fn declared(header: &Object, key: &str) -> Result<Option<usize>> {
    header
        .get(key)
        .map(|v| {
            v.as_u64()
                .and_then(|n| usize::try_from(n).ok())
                .with_context(|| format!("trace comparison `{key}` must be a nonnegative integer"))
        })
        .transpose()
}

pub(super) fn check_count(header: &Object, key: &str, actual: usize) -> Result<()> {
    if let Some(count) = declared(header, key)?
        && count != actual
    {
        bail!("declares {key}={count} but carries {actual} model entries");
    }
    Ok(())
}

pub(super) fn validate_bound(bytes: &[u8], rows: &[BandRow]) -> Result<()> {
    #[derive(Deserialize)]
    struct Projection {
        models: BTreeMap<String, Identity>,
        #[serde(flatten)]
        header: Object,
    }
    #[derive(Deserialize)]
    struct Identity {
        model_name: String,
    }
    let Projection { models, header } = serde_json::from_slice(bytes)?;
    Exits::read(&header, models.len(), |name| models.contains_key(name))?;
    for (key, metric) in &models {
        ensure_metric_identity(key, &metric.model_name)?;
    }
    let mut compared = rows.iter().filter(|row| row.band.is_compared());
    if compared.clone().count() != models.len()
        || compared.any(|row| !models.contains_key(&row.model_name))
    {
        bail!("saved compared models disagree with the comparator's models");
    }
    Ok(())
}
