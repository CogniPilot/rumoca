//! Check fitted bridges on a baked survey instead of authored crossings.
use super::super::survey;
use super::{Crossing, Grid, Kind, Span, candidates, fit};
use crate::{preview::Manifest, rules::street_profile};
use anyhow::{Context, Result};
use std::{fs, path::Path};

pub(super) fn clearance(spans: &[Span], hit: &Crossing) -> f32 {
    let h = |s: &Span| {
        let t = s.a.p.distance(hit.center) / s.a.p.distance(s.b.p);
        s.a.height() * (1. - t) + s.b.height() * t
    };
    h(&spans[hit.top]) - h(&spans[hit.low])
}

/// Fit the streets of a baked Indianapolis survey and check the clearance and
/// grade of every bridge.
pub(crate) fn check(file: &Path) -> Result<()> {
    let dir = file
        .parent()
        .context("The manifest has no directory")?
        .join("objects");
    let pack: Manifest = serde_json::from_slice(&fs::read(file)?)?;
    let region = pack
        .regions
        .iter()
        .find(|r| r.site.name == "indianapolis")
        .context("The manifest has no Indianapolis region")?;
    let [w, _, e, _] = region.site.bounds;
    let mut grid = Grid::new(region, &dir, ((e - w) * region.scale) as f32)?;
    let roads = serde_json::from_slice(&fs::read(dir.join(&region.roads))?)?;
    let mut spans = survey(roads, region, &grid, grid.size / 2.);
    let hits = candidates(&spans);
    // Remove the level hint on one genuine motorway crossing to exercise
    // the fallback on the same extracted centerlines, widths and heights.
    let crossing = hits
        .iter()
        .find(|h| {
            spans[h.top].road.kind == Kind::Main
                && spans[h.low].road.kind == Kind::Motorway
                && spans[h.low].road.level == 0
        })
        .context("The survey has no road above a motorway")?;
    let id = spans[crossing.top].road.id;
    let mut unlabelled = spans.clone();
    for span in unlabelled.iter_mut().filter(|s| s.road.id == id) {
        span.road.level = 0;
    }
    assert!(
        candidates(&unlabelled)
            .iter()
            .any(|h| h.top == crossing.top && h.low == crossing.low)
    );
    let mut second = Grid::new(region, &dir, grid.size)?;
    fit(&mut unlabelled, &mut second);
    assert!(clearance(&unlabelled, crossing) > 6.);
    fit(&mut spans, &mut grid);
    let min = hits
        .iter()
        .map(|h| {
            let low = spans[h.low];
            if !low.draped() {
                return clearance(&spans, h);
            }
            let u = low.a.p.distance(h.center) / low.a.p.distance(low.b.p);
            let center = low.a.height() * (1. - u) + low.b.height() * u;
            clearance(&spans, h) + center - grid.at(h.center.x, -h.center.y)
        })
        .fold(f32::INFINITY, f32::min);
    let max = spans
        .iter()
        .filter(|s| !s.draped())
        .map(|s| (s.a.height() - s.b.height()).abs() / s.a.p.distance(s.b.p))
        .fold(0., f32::max);
    println!(
        "{} crossings, minimum separation {min:.3} m, maximum grade {max:.5}",
        hits.len()
    );
    assert!(min > 6.);
    let [_, _, _, limit, ..] = street_profile::evaluate([0.; 7]);
    assert!(max < limit as f32 + 0.001);
    Ok(())
}
