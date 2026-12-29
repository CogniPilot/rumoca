//! Canonical immutable source-point register range versions.
mod call_demand;
mod call_inputs;
pub use call_demand::ScalarCallDemand;
pub use call_inputs::{BorrowedCallInput, BorrowedCallInputs};
mod parameter_gathers;
mod program;
#[cfg(test)]
mod tests;

pub use parameter_gathers::BorrowedParameterGathers;
pub use program::{RegisterOperandPiece, RegisterOperationVersions, RegisterVersionProgram};

use crate::Reg;
use std::{collections::BTreeMap, sync::Arc};

pub(crate) struct RegisterVersionInventory<T> {
    pieces: Pieces<T>,
}

type Version<T> = (Reg, RegisterVersionPiece<T>);

/// A single ordered sequence until a write needs a middle insertion.
/// Changing the index moves the same disjoint versions and their owners.
enum Pieces<T> {
    Ordered(Vec<Version<T>>),
    Indexed(BTreeMap<Reg, RegisterVersionPiece<T>>),
}
impl<T> Default for RegisterVersionInventory<T> {
    fn default() -> Self {
        Self {
            pieces: Pieces::Ordered(Vec::new()),
        }
    }
}
#[derive(Debug)]
pub(crate) struct RegisterVersionPiece<T> {
    pub(crate) end: u64,
    pub(crate) offset: usize,
    pub(crate) family: Arc<T>,
}
impl<T> Clone for RegisterVersionPiece<T> {
    fn clone(&self) -> Self {
        Self {
            end: self.end,
            offset: self.offset,
            family: self.family.clone(),
        }
    }
}
/// An immutable view retaining exactly the source owners present at capture.
pub(crate) struct RegisterVersionView<T> {
    pub(crate) pieces: Vec<(usize, usize, RegisterVersionPiece<T>)>,
}
impl<T> RegisterVersionInventory<T> {
    /// Install the complete write and report whether any earlier writer was
    /// displaced. Admission and operand capture use the same interval decision.
    pub(crate) fn install(&mut self, start: Reg, count: usize, family: Arc<T>) -> bool {
        if count == 0 {
            return false;
        }
        let piece = RegisterVersionPiece {
            end: u64::from(start) + count as u64,
            offset: 0,
            family,
        };
        let ordered = match &mut self.pieces {
            Pieces::Indexed(pieces) => return install_indexed(pieces, start, piece),
            Pieces::Ordered(ordered) => ordered,
        };
        if ordered
            .last()
            .is_none_or(|(_, p)| p.end <= u64::from(start))
        {
            ordered.push((start, piece));
            return false;
        }
        let index = first_reaching(ordered, start);
        if let Some((key, old)) = ordered.get_mut(index)
            && *key == start
            && old.end == piece.end
        {
            *old = piece;
            return true;
        }
        // A left-to-right update can keep splitting the final range without
        // moving any preceding piece. The gap before that range is excluded.
        if ordered.last().is_some_and(|(key, _)| *key <= start) {
            let (replaced, patch) = replacement(start, piece, ordered.pop());
            ordered.extend(patch.into_iter().flatten());
            return replaced;
        }
        let mut indexed = std::mem::take(ordered).into_iter().collect();
        let replaced = install_indexed(&mut indexed, start, piece);
        self.pieces = Pieces::Indexed(indexed);
        replaced
    }

    /// Iterate in register order starting at the first piece that could
    /// cover any part of the requested suffix.
    pub(crate) fn iter_from(
        &self,
        start: Reg,
    ) -> impl Iterator<Item = (&Reg, &RegisterVersionPiece<T>)> {
        let (ordered, indexed) = match &self.pieces {
            Pieces::Ordered(sequence) => (&sequence[first_reaching(sequence, start)..], None),
            Pieces::Indexed(pieces) => (&[][..], Some(pieces.range(first_key(pieces, start)..))),
        };
        ordered
            .iter()
            .map(|(k, p)| (k, p))
            .chain(indexed.into_iter().flatten())
    }

    pub(crate) fn at(&self, register: Reg) -> Option<(&T, usize)> {
        let (&start, piece) = self.iter_from(register).next()?;
        let index = register.checked_sub(start)?;
        Some((&piece.family, piece.offset + index as usize))
    }

    pub(crate) fn view(&self, start: Reg, count: usize) -> Option<RegisterVersionView<T>> {
        self.strided_view(start, count, 1, 1)
    }

    pub(crate) fn first_missing(&self, start: Reg, count: usize) -> Reg {
        let end = u64::from(start) + count as u64;
        let mut cursor = u64::from(start);
        for (&key, piece) in self.iter_from(start) {
            if u64::from(key) > cursor || cursor >= end {
                break;
            }
            cursor = piece.end.min(end);
        }
        cursor as Reg
    }
    pub(crate) fn strided_view(
        &self,
        start: Reg,
        count: usize,
        stride: usize,
        lanes: usize,
    ) -> Option<RegisterVersionView<T>> {
        if count == 0 {
            return Some(RegisterVersionView { pieces: Vec::new() });
        }
        let width = (count - 1)
            .checked_mul(stride)?
            .checked_add(1)?
            .checked_mul(lanes)?;
        let end = u64::from(start).checked_add(width as u64)?;
        if end > u64::from(Reg::MAX) + 1 {
            return None;
        }
        let mut pieces = Vec::new();
        let mut cursor = 0;
        for (&key, piece) in self
            .iter_from(start)
            .take_while(|(key, _)| u64::from(**key) < end)
        {
            let low = u64::from(key).max(u64::from(start)) - u64::from(start);
            let high = piece.end.min(end) - u64::from(start);
            if selected_gap(cursor, low as usize, stride, lanes) {
                return None;
            }
            pieces.push((
                low as usize,
                high as usize,
                RegisterVersionPiece {
                    offset: piece.offset + (u64::from(start) + low - u64::from(key)) as usize,
                    ..piece.clone()
                },
            ));
            cursor = high as usize;
        }
        if selected_gap(cursor, width, stride, lanes) {
            return None;
        }
        Some(RegisterVersionView { pieces })
    }
}

/// One entry per written range. A compact tensor, gap or high register
/// never allocates one slot per covered or skipped coordinate.
fn first_reaching<T>(pieces: &[Version<T>], start: Reg) -> usize {
    let index = start as usize;
    if pieces.get(index).is_some_and(|(key, _)| *key == start) {
        return index;
    }
    pieces.partition_point(|(_, p)| p.end <= u64::from(start))
}

fn first_key<T>(pieces: &BTreeMap<Reg, RegisterVersionPiece<T>>, start: Reg) -> Reg {
    pieces
        .range(..start)
        .next_back()
        .filter(|(_, p)| p.end > u64::from(start))
        .map_or(start, |(&key, _)| key)
}

fn install_indexed<T>(
    pieces: &mut BTreeMap<Reg, RegisterVersionPiece<T>>,
    start: Reg,
    write: RegisterVersionPiece<T>,
) -> bool {
    let first = first_key(pieces, start);
    let last = (write.end - 1) as Reg;
    let removed = pieces.extract_if(first..=last, |_, _| true);
    let (replaced, patch) = replacement(start, write, removed);
    pieces.extend(patch.into_iter().flatten());
    replaced
}

/// Keep precisely the two possible exterior fragments, preserving the
/// original family's offset on the right. A captured view owns its versions.
fn replacement<T>(
    start: Reg,
    write: RegisterVersionPiece<T>,
    removed: impl IntoIterator<Item = Version<T>>,
) -> (bool, [Option<Version<T>>; 3]) {
    let mut overlap = false;
    let mut left = None;
    let mut right = None;
    for (key, piece) in removed {
        overlap = true;
        if key < start {
            left = Some((
                key,
                RegisterVersionPiece {
                    end: u64::from(start),
                    ..piece.clone()
                },
            ));
        }
        if piece.end > write.end {
            let offset = piece.offset + (write.end - u64::from(key)) as usize;
            right = Some((write.end as Reg, RegisterVersionPiece { offset, ..piece }));
        }
    }
    (overlap, [left, Some((start, write)), right])
}

fn selected_gap(start: usize, end: usize, stride: usize, lanes: usize) -> bool {
    if start >= end {
        return false;
    }
    if stride == 0 {
        return start < lanes;
    }
    let step = stride * lanes;
    let block = start / step * step;
    let first = if start < block + lanes {
        start
    } else {
        block + step
    };
    first < end
}
