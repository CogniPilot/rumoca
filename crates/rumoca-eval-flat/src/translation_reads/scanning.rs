//! Convert between the C scalar and string representations and the
//! one-based Integer arrays of the Modelica text functions.

use super::{TranslationRead, Value, tokens};

pub(super) fn evaluate(read: TranslationRead, inputs: &[Value]) -> Option<Vec<Value>> {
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
        (TranslationRead::SkipWhiteSpace, []) => {
            let next = tokens::array_skip_white_space(bytes.len(), &bytes, *start, end)?;
            Some(vec![integer(next)?])
        }
        (TranslationRead::ScanInteger, [Value::Bool(unsigned)]) => {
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
        _ => None,
    }
}
