//! Punctuation in rendered Modelica paths. A Q-IDENT is one token (MLS §2.3.1).
//! A subscript may itself contain subscripts, quoted names and string literals.

pub(super) enum Boundary {
    Dot(usize),
    Subscript { start: usize, end: usize },
    Unmatched(usize),
}

pub(super) fn boundaries(path: &str) -> impl Iterator<Item = Boundary> + '_ {
    let mut bytes = path.bytes().enumerate();
    std::iter::from_fn(move || {
        let mut start = 0;
        let mut depth = 0usize;
        while let Some((i, byte)) = bytes.next() {
            match byte {
                b'\'' | b'"' => skip_quoted(&mut bytes, byte),
                b'.' if depth == 0 => return Some(Boundary::Dot(i)),
                b'[' if depth == 0 => {
                    start = i;
                    depth = 1;
                }
                b'[' => depth += 1,
                b']' if depth == 0 => return Some(Boundary::Unmatched(i)),
                b']' if depth == 1 => return Some(Boundary::Subscript { start, end: i }),
                b']' => depth -= 1,
                _ => {}
            }
        }
        (depth != 0).then_some(Boundary::Unmatched(start))
    })
}

fn skip_quoted(bytes: &mut impl Iterator<Item = (usize, u8)>, quote: u8) {
    while let Some((_, byte)) = bytes.next() {
        if byte == quote {
            break;
        }
        if byte == b'\\' {
            bytes.next();
        }
    }
}

pub(super) fn dots(path: &str) -> impl Iterator<Item = usize> + '_ {
    boundaries(path).filter_map(|boundary| match boundary {
        Boundary::Dot(i) => Some(i),
        _ => None,
    })
}

/// Includes empty segments so callers can reject malformed paths.
pub(super) fn segments(path: &str) -> impl Iterator<Item = &str> {
    let mut start = 0;
    dots(path).chain([path.len()]).map(move |end| {
        let segment = &path[start..end];
        start = end + 1;
        segment
    })
}
