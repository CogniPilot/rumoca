//! Convert between the C scalar and string representations and the
//! one-based Integer arrays of the Modelica text functions.

use super::{TextScan, Value, tokens};

pub(super) fn evaluate(read: TextScan, inputs: &[Value]) -> Option<Vec<Value>> {
    let [Value::String(text), Value::Integer(start), rest @ ..] = inputs else {
        return None;
    };
    let text = text.split('\0').next()?;
    let end = i64::from(i32::try_from(text.len()).ok()?);
    if *start < 1 || *start > end + 1 {
        return None;
    }
    let bytes: Vec<_> = text.bytes().map(i64::from).collect();
    let integer = |v| i32::try_from(v).ok().map(|n| Value::Integer(i64::from(n)));
    match (read, rest) {
        (TextScan::SkipWhiteSpace, []) => {
            let next = tokens::array_skip_white_space(bytes.len(), &bytes, *start, end)?;
            Some(vec![integer(next)?])
        }
        (TextScan::Integer, [Value::Bool(unsigned)]) => {
            // The negative limit has one more unit of magnitude. Refuse
            // out-of-range conversions instead of relying on C narrowing.
            let limit = i64::from(i32::MIN.unsigned_abs());
            let (next, number, overflow) =
                tokens::array_scan_integer(bytes.len(), &bytes, *start, *unsigned, end, limit)?;
            if overflow {
                return None;
            }
            Some(vec![integer(next)?, integer(number)?])
        }
        (TextScan::Real, [Value::Bool(unsigned)]) => {
            let (next, number, overflow) =
                tokens::array_scan_real(bytes.len(), &bytes, *start, *unsigned, end)?;
            if overflow || !number.is_finite() {
                return None;
            }
            Some(vec![integer(next)?, Value::Real(number)])
        }
        (TextScan::Identifier | TextScan::String, []) => {
            let scan = if read == TextScan::Identifier {
                tokens::array_scan_identifier
            } else {
                tokens::array_scan_string
            };
            let (next, first, length) = scan(bytes.len(), &bytes, *start, end)?;
            // A failed scan yields empty text, even if the original byte
            // position is inside a UTF-8 code point.
            let token = if length == 0 {
                ""
            } else {
                let start = usize::try_from(first).ok()?.checked_sub(1)?;
                let stop = start.checked_add(usize::try_from(length).ok()?)?;
                text.get(start..stop)?
            };
            Some(vec![integer(next)?, Value::String(token.to_owned())])
        }
        _ => None,
    }
}
