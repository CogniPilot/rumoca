// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Matrix schedules belong to the target. Replaying the same rounded product
//! also requires the partial-result type and the order of the final reduction.

use super::Result;
use serde::Deserialize;
use std::{collections::BTreeMap, fs, path::Path};

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Table {
    #[serde(default)]
    reuse_actor_rows: bool,
    split_k: Vec<Group>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Group {
    rows: Vec<u32>,
    products: Vec<[u32; 2]>,
    #[serde(default)]
    transpose: bool,
    parts: u32,
}

#[derive(Ord, PartialOrd, Eq, PartialEq, Debug)]
struct Product {
    rows: u32,
    cols: u32,
    k: u32,
    transpose: bool,
}

pub(crate) struct Schedule {
    counts: BTreeMap<Product, u32>,
    reuse_actor_rows: bool,
}

impl Schedule {
    pub(crate) fn read(path: &Path) -> Result<Self> {
        Self::parse(&fs::read_to_string(path)?)
    }

    pub(super) fn parse(source: &str) -> Result<Self> {
        let table: Table = toml::from_str(source)?;
        let mut counts = BTreeMap::new();
        for group in table.split_k {
            if group.rows.is_empty() || group.products.is_empty() || !matches!(group.parts, 2 | 4) {
                return Err("expected nonempty two- or four-way matrix partitions".into());
            }
            group.insert(&mut counts)?;
        }
        Ok(Self {
            counts,
            reuse_actor_rows: table.reuse_actor_rows,
        })
    }

    pub(crate) fn actor_pool(&self, rows: u32, draws: u32) -> Option<u32> {
        (self.reuse_actor_rows && rows > 0 && rows < draws).then_some(rows)
    }

    pub(super) fn parts(&self, rows: u32, cols: u32, k: u32, transpose: bool) -> Option<u32> {
        self.counts
            .get(&Product {
                rows,
                cols,
                k,
                transpose,
            })
            .copied()
    }
}

impl Group {
    fn insert(&self, counts: &mut BTreeMap<Product, u32>) -> Result<()> {
        let keys = self.products.iter().flat_map(|&[k, cols]| {
            self.rows.iter().map(move |&rows| Product {
                rows,
                cols,
                k,
                transpose: self.transpose,
            })
        });
        for key in keys {
            if !key.valid(self.parts) || counts.insert(key, self.parts).is_some() {
                return Err("invalid or repeated contraction partition".into());
            }
        }
        Ok(())
    }
}

impl Product {
    fn valid(&self, parts: u32) -> bool {
        // Single rows and scalar value readouts use unpacked activations.
        let extent = 2..=i32::MAX as u32;
        extent.contains(&self.rows)
            && extent.contains(&self.cols)
            && extent.contains(&self.k)
            && self.k >= parts
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const EXAMPLE: &str = "split_k=[{rows=[7,64],products=[[63,21]],parts=4}]";

    #[test]
    fn dimensions_and_orientation_are_part_of_the_key() -> Result<()> {
        let table = Schedule::parse(EXAMPLE)?;
        assert_eq!(table.parts(7, 21, 63, false), Some(4));
        assert_eq!(table.parts(64, 21, 63, false), Some(4));
        assert_eq!(table.parts(64, 21, 63, true), None);
        assert_eq!(table.parts(64, 63, 21, false), None);
        assert_eq!(table.parts(8, 21, 63, false), None);
        assert_eq!(
            Schedule::parse("split_k=[]")?.parts(64, 21, 63, false),
            None
        );
        Ok(())
    }

    #[test]
    fn reuse_only_when_authorized_and_fewer_rows_are_evaluated() -> Result<()> {
        let baseline = Schedule::parse(EXAMPLE)?;
        assert_eq!(baseline.actor_pool(2, 8), None);
        let pooled = Schedule::parse(&format!("reuse_actor_rows=true\n{EXAMPLE}"))?;
        assert_eq!(pooled.actor_pool(2, 8), Some(2));
        for rows in [0, 8, 9] {
            assert_eq!(pooled.actor_pool(rows, 8), None);
        }
        Ok(())
    }

    #[test]
    fn reject_ambiguous_and_unrepresentable_plans() {
        for (from, to) in [
            ("7,64", "1"),
            ("7,64", "7,7"),
            ("21", "1"),
            ("63", "3"),
            ("63", "4294967295"),
            ("parts=4", "parts=3"),
            ("parts=4", "parts=4,typo=true"),
        ] {
            assert!(Schedule::parse(&EXAMPLE.replace(from, to)).is_err());
        }
    }
}
