//! Reuse each source lane across independent destination rows.

use rumoca_ir_solve::SolveBinaryOperator as B;

use super::{
    Index, Real, Row, Step, independent_range, index, range, real, subtract_product, update,
};

const ROWS: usize = 4;

pub(super) fn update_ancestors(row: Row, end: Index, parent: Option<Row>) -> Vec<Step> {
    let aligned = Index::Local("aligned");
    let tile = Index::Local("tile");
    vec![
        index(
            "aligned",
            end.clone()
                .minus(end.clone().minus(row.first()).remainder(ROWS)),
        ),
        range(
            "entry",
            aligned.clone(),
            end,
            true,
            1,
            update(row, Index::Local("entry"), parent),
        ),
        range(
            "tile",
            row.first(),
            aligned,
            true,
            ROWS,
            tile_body(row, parent, tile),
        ),
    ]
}

fn tile_body(row: Row, parent: Option<Row>, base: Index) -> Vec<Step> {
    let first_corner = base.clone().minus(row.first());
    let destinations = (0..ROWS)
        .map(|lane| Destination::new(row, parent, base.clone(), lane))
        .collect::<Vec<_>>();
    let mut body = Vec::new();
    for destination in &destinations {
        body.extend(destination.bindings());
    }
    body.push(independent_range(
        "lane",
        first_corner.clone(),
        destinations
            .iter()
            .map(|dest| dest.update(row, parent, Index::Local("lane")))
            .collect(),
    ));
    for (lane, destination) in destinations.iter().enumerate() {
        for corner in 0..=lane {
            body.push(destination.update(row, parent, first_corner.clone().plus(corner)));
        }
    }
    for destination in destinations {
        body.push(
            destination
                .entry
                .store("matrix", Real::Local(destination.multiplier)),
        );
        if let Some(entry) = destination.parent_entry {
            body.push(entry.store("matrix", Real::Local(destination.parent_multiplier)));
        }
    }
    body
}

struct Destination {
    entry: Index,
    target: &'static str,
    multiplier: &'static str,
    scale: Real,
    parent_entry: Option<Index>,
    parent_multiplier: &'static str,
    parent_scale: Option<Real>,
}

impl Destination {
    fn new(row: Row, parent: Option<Row>, base: Index, lane: usize) -> Self {
        let entry = base.plus(lane);
        let parent_entry =
            parent.map(|ancestor| ancestor.first().add(entry.clone().minus(row.first())));
        Self {
            entry,
            target: ["target0", "target1", "target2", "target3"][lane],
            multiplier: [
                "coefficient0",
                "coefficient1",
                "coefficient2",
                "coefficient3",
            ][lane],
            scale: row.scale(),
            parent_entry,
            parent_multiplier: [
                "parent_coefficient0",
                "parent_coefficient1",
                "parent_coefficient2",
                "parent_coefficient3",
            ][lane],
            parent_scale: parent.map(Row::scale),
        }
    }

    fn bindings(&self) -> Vec<Step> {
        let mut result = vec![
            index(self.target, self.entry.clone().lookup("targets")),
            real(
                self.multiplier,
                self.entry
                    .clone()
                    .read("matrix")
                    .binary(B::Multiply, self.scale.clone()),
            ),
        ];
        if let (Some(entry), Some(scale)) = (&self.parent_entry, &self.parent_scale) {
            result.push(real(
                self.parent_multiplier,
                entry
                    .clone()
                    .read("matrix")
                    .binary(B::Multiply, scale.clone()),
            ));
        }
        result
    }

    fn update(&self, source: Row, parent: Option<Row>, lane: Index) -> Step {
        let slot = Index::Local(self.target).add(lane.clone());
        let mut value = subtract_product(
            slot.clone().read("matrix"),
            source,
            lane.clone(),
            Real::Local(self.multiplier),
        );
        if let Some(parent) = parent {
            value = subtract_product(value, parent, lane, Real::Local(self.parent_multiplier));
        }
        slot.store("matrix", value)
    }
}
