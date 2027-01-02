//! Observation scopes for numeric getters over the admitted deployment.
//! A public refresh and a derivative refresh can write the same solver
//! coordinates, even when their published columns differ. Only adjacent
//! public reads share a settlement (ME-BATCH-001).

use super::FmiCCodegenView;
use serde::Serialize;

#[derive(Clone, Copy, Serialize)]
#[serde(rename_all = "SCREAMING_SNAKE_CASE")]
enum Column {
    Time,
    Y,
    P,
    Derivative,
    Indicator,
    DaeResidual,
    DaeSwitch,
    Attribute,
}

#[derive(Serialize)]
enum Scope {
    Public,
    Separate,
}

#[derive(Serialize)]
struct Read {
    column: Column,
    scope: Scope,
}

impl From<Column> for Read {
    fn from(column: Column) -> Self {
        let scope = match column {
            Column::Time | Column::Y | Column::P => Scope::Public,
            Column::Derivative
            | Column::Indicator
            | Column::DaeResidual
            | Column::DaeSwitch
            | Column::Attribute => Scope::Separate,
        };
        Self { column, scope }
    }
}

#[derive(Serialize)]
pub(super) struct NumericReads {
    scalar: [Read; 4],
    aggregate: Vec<Read>,
}

impl NumericReads {
    pub(super) fn for_view(view: &FmiCCodegenView) -> Self {
        let common = [Column::Time, Column::Y, Column::P, Column::Derivative];
        let mut aggregate = Vec::from(common.map(Read::from));
        if view.requires_event_iteration() {
            aggregate.push(Column::Indicator.into());
        }
        if view.deployment.dae_mode {
            aggregate.extend(
                [Column::DaeResidual, Column::DaeSwitch, Column::Attribute].map(Read::from),
            );
        }
        Self {
            scalar: common.map(Read::from),
            aggregate,
        }
    }
}
