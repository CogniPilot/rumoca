// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Validate the physical field widths before emitting one word per collision pair.

use super::unsigned_start;
use minijinja::{Error, ErrorKind, Value};

fn pack(row: &[String; 3]) -> Result<u32, Error> {
    let field = |index: usize, maximum| {
        unsigned_start(&row[index], maximum).ok_or_else(|| {
            Error::new(
                ErrorKind::InvalidOperation,
                "packed scene rows require two byte-sized shape indices and a 16-bit source",
            )
        })
    };
    let first = field(0, u8::MAX.into())?;
    let second = field(1, u8::MAX.into())?;
    let source = field(2, u16::MAX.into())?;
    Ok(first | (second << 8) | (source << 16))
}

fn packed_pairs(count: usize, values: Vec<String>) -> Result<Vec<u32>, Error> {
    let (rows, tail) = values.as_chunks::<3>();
    if count == 0 || rows.len() != count || !tail.is_empty() {
        return Err(Error::new(
            ErrorKind::InvalidOperation,
            "packed scene table must contain a complete row for every pair",
        ));
    }
    rows.iter().map(pack).collect()
}

pub(crate) fn scene_table(
    count: usize,
    values: Vec<String>,
    box_id: u8,
    grouped: bool,
) -> Result<Value, Error> {
    let words = packed_pairs(count, values)?;
    let mut floor = 0;
    for word in &words {
        let [first, second, ..] = word.to_le_bytes();
        if first >= box_id || second == 0 || second > box_id {
            return Err(Error::new(
                ErrorKind::InvalidOperation,
                "scene pair outside the collision shape table",
            ));
        }
        floor += usize::from(first == 0 && second == box_id);
    }
    if grouped && floor != 1 {
        return Err(Error::new(
            ErrorKind::InvalidOperation,
            "CUDA contact grouping requires exactly one floor–box pair",
        ));
    }
    Ok(Value::from_serialize(words))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn starts(text: &str) -> Vec<String> {
        text.split_whitespace().map(String::from).collect()
    }

    #[test]
    fn grouped_contacts_have_one_floor_box_pair_and_in_range_indices() {
        assert!(scene_table(2, starts("1 2 0 0 2 0"), 2, true).is_ok());
        for text in [
            "0 2 0 0 2 0",
            "0 1 1 1 2 0",
            "0 2 0 2 1 0",
            "0 2 0 1 3 0",
            "0 2 0 1 0 0",
        ] {
            assert!(scene_table(2, starts(text), 2, true).is_err(), "{text}");
        }
        assert!(scene_table(1, starts("1 2 0"), 2, false).is_ok());
    }

    #[test]
    fn canonical_real_literals_preserve_order_and_all_bits() {
        let table = packed_pairs(3, starts("0.0 1 2.0e0 255 254 256 255 255 65535")).unwrap();
        assert_eq!(table, [0x0002_0100u32, 0x0100_feff, u32::MAX]);
    }

    // One ticket belongs to one run only. The other run's lower bound
    // therefore counts all strictly earlier hits, even with repeated slots.
    #[test]
    fn two_sorted_runs_preserve_every_pair_and_slot() {
        for count in [1, 31, 32, 33, 64, 65, 536] {
            for pattern in 0..=16 {
                check_merged(count, pattern);
            }
        }
    }

    fn check_merged(count: usize, pattern: usize) {
        let mut runs = [Vec::new(), Vec::new()];
        let mut serial = Vec::new();
        for pair in 0..count {
            let floor = pair == count / 2;
            let right = !floor && (pair * 7 % 16) < pattern;
            let slots = if floor { 8 } else { pair % 3 };
            for slot in 0..slots {
                runs[usize::from(right)].push((pair, slot));
                serial.push((pair, slot));
            }
        }
        let split = runs[0].len();
        let mut merged = vec![None; serial.len()];
        for (i, &hit) in runs.iter().flatten().enumerate() {
            let lo = if i < split {
                split + runs[1].partition_point(|&(pair, _)| pair < hit.0)
            } else {
                runs[0].partition_point(|&(pair, _)| pair < hit.0)
            };
            assert!(merged[i + lo - split].replace(hit).is_none());
        }
        assert!(merged.into_iter().eq(serial.into_iter().map(Some)));
    }

    #[test]
    fn rejects_incomplete_rows_and_lossy_fields() {
        for value in [
            "1 2",
            "1 2 3 4",
            "-1 2 3",
            "1 2.1 3",
            "1 2 NaN",
            "1 2 inf",
            "256 0 0",
            "0 256 0",
            "0 0 65536",
            "0 0 missing",
        ] {
            assert!(packed_pairs(1, starts(value)).is_err(), "{value}");
        }
        assert!(packed_pairs(0, Vec::new()).is_err());
        assert!(packed_pairs(usize::MAX, Vec::new()).is_err());
    }
}
