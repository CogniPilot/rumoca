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

pub(crate) fn packed_pairs(count: usize, values: Vec<String>) -> Result<Value, Error> {
    let (rows, tail) = values.as_chunks::<3>();
    if count == 0 || rows.len() != count || !tail.is_empty() {
        return Err(Error::new(
            ErrorKind::InvalidOperation,
            "packed scene table must contain a complete row for every pair",
        ));
    }
    let words = rows.iter().map(pack).collect::<Result<Vec<_>, _>>()?;
    Ok(Value::from_serialize(words))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn starts(text: &str) -> Vec<String> {
        text.split_whitespace().map(String::from).collect()
    }

    #[test]
    fn canonical_real_literals_preserve_order_and_all_bits() {
        let table = packed_pairs(3, starts("0.0 1 2.0e0 255 254 256 255 255 65535")).unwrap();
        assert_eq!(
            table,
            Value::from_serialize([0x0002_0100u32, 0x0100_feff, u32::MAX])
        );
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
