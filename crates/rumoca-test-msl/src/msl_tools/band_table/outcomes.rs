//! A comparator candidate has exactly one outcome (SPEC_0033). Validate the
//! partition before either raw report can assign a band, and on the same
//! comparator bytes used to bind a saved table.

use super::{BandRow, TraceExitKind, TraceExitMap, ensure_metric_identity, is_trace_candidate};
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
    pub(in crate::msl_tools) fn check_attempts<'b>(
        &self,
        status: impl Fn(&str) -> Option<&'b str>,
    ) -> Result<()> {
        self.exits.check_attempts(self.models.keys(), status)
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
        for (category, name, entry) in exits.entries() {
            check_map(category, name, entry)?;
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

    fn entries(&self) -> impl Iterator<Item = (TraceExitMap, &'a String, &'a Value)> {
        [
            (TraceExitMap::MissingTrace, self.missing),
            (TraceExitMap::Skipped, self.skipped),
            (TraceExitMap::Nonidentifiable, self.nonidentifiable),
        ]
        .into_iter()
        .flat_map(|(category, entries)| {
            entries
                .into_iter()
                .flatten()
                .map(move |(name, entry)| (category, name, entry))
        })
    }

    // A retry can replace a result while leaving an older comparison on disk.
    // Check claims in this direction only: partial runs may omit an outcome.
    fn check_attempts<'m, 's>(
        &self,
        compared: impl Iterator<Item = &'m String>,
        status: impl Fn(&str) -> Option<&'s str>,
    ) -> Result<()> {
        for name in compared {
            require_candidate(name, status(name))?;
        }
        for (_, name, entry) in self.entries() {
            if known_kind(entry).is_some() {
                require_candidate(name, status(name))?;
            }
        }
        Ok(())
    }

    // The producer counts by kind alone. Only unrecognized entries widen the range.
    fn check_policy_count(&self, count: usize) -> Result<()> {
        let mut policy = 0;
        let mut unknown = 0;
        for entry in self.skipped.into_iter().flat_map(Object::values) {
            match known_kind(entry) {
                Some(kind) => policy += usize::from(kind == TraceExitKind::PolicyExcluded),
                None => unknown += 1,
            }
        }
        if !(policy..=policy + unknown).contains(&count) {
            bail!("declares policy_excluded_models={count} inconsistent with skipped entries");
        }
        Ok(())
    }
}

fn require_candidate(name: &str, status: Option<&str>) -> Result<()> {
    if !is_trace_candidate(status) {
        bail!(
            "trace outcome for `{name}` requires sim_ok, found {}",
            status.unwrap_or("no simulation status")
        );
    }
    Ok(())
}

// A legacy string or an unknown kind is not evidence of a particular category.
fn known_kind(entry: &Value) -> Option<TraceExitKind> {
    TraceExitKind::deserialize(entry.get("kind")?).ok()
}

fn check_map(map: TraceExitMap, name: &str, entry: &Value) -> Result<()> {
    if let Some(kind) = known_kind(entry)
        && kind.outcome_map() != map
    {
        bail!(
            "trace outcome for `{name}` has kind {kind:?} in {map:?}, expected {:?}",
            kind.outcome_map()
        );
    }
    Ok(())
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

pub(super) fn validate_bound(
    bytes: &[u8],
    rows: &[BandRow],
    attempts: Option<&BTreeMap<String, Option<String>>>,
) -> Result<()> {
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
    let exits = Exits::read(&header, models.len(), |name| models.contains_key(name))?;
    if let Some(attempts) = attempts {
        exits.check_attempts(models.keys(), |name| {
            attempts.get(name).and_then(|status| status.as_deref())
        })?;
    }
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
