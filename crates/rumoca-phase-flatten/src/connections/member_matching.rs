//! Whether every member of two connected connectors has a counterpart
//! (MLS §9.3).
//!
//! MLS §9.3: "In a connect-equation the two connectors must have the same
//! named component elements with the same dimensions; recursively down to the
//! primitive components". Expanding a `connect` pairs members by name, so a
//! member with no counterpart would otherwise produce no equation at all and
//! leave each side treated as unconnected: a balanced model of a system nobody
//! described.
//!
//! The pairing is the one `expand_connector_connection` builds equations from:
//! each member of one side is looked up on the other with
//! [`ConnectionSubMatchIndex`], in both directions, because connector arrays
//! can be represented asymmetrically (an indexless collapsed array member on
//! one side, expanded connector elements on the other) and only one direction
//! then supplies the element index. A member counts as matched when either
//! direction pairs it. A member whose path does not extend its connector's
//! path carries no name to judge, so it is not counted against the connection.

use super::*;

/// The members of each side that the other side has no counterpart for.
#[derive(Debug, Default, PartialEq, Eq)]
pub(super) struct UnmatchedMembers {
    pub(super) a: Vec<String>,
    pub(super) b: Vec<String>,
}

impl UnmatchedMembers {
    pub(super) fn is_empty(&self) -> bool {
        self.a.is_empty() && self.b.is_empty()
    }

    /// `EF002` naming both connectors and the members each lacks a
    /// counterpart for.
    pub(super) fn into_error(self, path_a: &str, path_b: &str, span: Span) -> FlattenError {
        let side = |path: &str, members: &[String]| {
            if members.is_empty() {
                path.to_string()
            } else {
                format!("{path} (no counterpart for {})", members.join(", "))
            }
        };
        FlattenError::incompatible_connectors(side(path_a, &self.a), side(path_b, &self.b), span)
    }
}

/// Members of `subs_a` and `subs_b` that neither matching direction pairs.
pub(super) fn unmatched_connector_members(
    (path_a, subs_a): (&str, &[rumoca_core::VarName]),
    (path_b, subs_b): (&str, &[rumoca_core::VarName]),
    var_index: &ConnectionVarIndex,
) -> UnmatchedMembers {
    let mut matched_a = vec![false; subs_a.len()];
    let mut matched_b = vec![false; subs_b.len()];
    pair_members(
        (path_a, subs_a),
        (path_b, subs_b),
        var_index,
        &mut matched_a,
        &mut matched_b,
    );
    pair_members(
        (path_b, subs_b),
        (path_a, subs_a),
        var_index,
        &mut matched_b,
        &mut matched_a,
    );
    UnmatchedMembers {
        a: unmatched_names(path_a, subs_a, &matched_a),
        b: unmatched_names(path_b, subs_b, &matched_b),
    }
}

/// Mark every source member that finds a target counterpart, and that
/// counterpart.
fn pair_members(
    (source_path, source): (&str, &[rumoca_core::VarName]),
    (target_path, target): (&str, &[rumoca_core::VarName]),
    var_index: &ConnectionVarIndex,
    matched_source: &mut [bool],
    matched_target: &mut [bool],
) {
    let target_index = ConnectionSubMatchIndex::new(target_path, target, var_index);
    let target_position: FxHashMap<&str, usize> = target
        .iter()
        .enumerate()
        .map(|(position, member)| (member.as_str(), position))
        .collect();
    for (position, member) in source.iter().enumerate() {
        let Some((suffix, indices)) = extract_suffix(member.as_str(), source_path) else {
            continue;
        };
        let indices = strip_explicit_path_indices(&indices, source_path);
        let Some(counterpart) = find_matching_var_b_indexed(&suffix, &indices, &target_index)
        else {
            continue;
        };
        matched_source[position] = true;
        if let Some(&target_position) = target_position.get(counterpart.as_str()) {
            matched_target[target_position] = true;
        }
    }
}

/// The member names, relative to `path`, of the members left unmatched, each
/// once (array elements of one member share its name). A member whose path
/// does not extend `path` is not judged.
fn unmatched_names(path: &str, subs: &[rumoca_core::VarName], matched: &[bool]) -> Vec<String> {
    let mut names = Vec::new();
    for (member, _) in subs.iter().zip(matched).filter(|(_, matched)| !**matched) {
        if let Some((suffix, _)) = extract_suffix(member.as_str(), path)
            && !names.contains(&suffix)
        {
            names.push(suffix);
        }
    }
    names
}

/// Match two paths whose primitive leaves have already been expanded into
/// array elements. Declaration order need not be the same at both endpoints.
pub(super) fn expanded_leaf_pairs(
    a: &str,
    b: &str,
    index: &ConnectionVarIndex,
) -> Option<impl Iterator<Item = (rumoca_core::VarName, rumoca_core::VarName)>> {
    let mut left = find_exact_match_with_array_expansion(a, index);
    let mut right = find_exact_match_with_array_expansion(b, index);
    if left.is_empty() || left.len() != right.len() {
        return None;
    }
    for members in [&mut left, &mut right] {
        members.sort_by(|a, b| compare_path_index_order(a.as_str(), b.as_str()));
    }
    Some(left.into_iter().zip(right))
}

/// A reference to an array of expandable members can lack a declaration
/// at the unindexed path even though every selected element is declared
/// (MLS §9.1.3). Require the same free indices in every pair before
/// accepting the connection without augmentation.
pub(super) fn declared_leaf_arrays(
    flat: &flat::Model,
    a: &str,
    b: &str,
    index: &ConnectionVarIndex,
) -> bool {
    let Some(mut pairs) = expanded_leaf_pairs(a, b, index) else {
        return false;
    };
    let (left, right) = (path_segments_of(a), path_segments_of(b));
    pairs.all(|(x, y)| {
        is_primitive_flat_var(flat, &x)
            && is_primitive_flat_var(flat, &y)
            && free_indices(&left, x.as_str()).eq(free_indices(&right, y.as_str()))
    })
}

fn free_indices(path: &[&str], name: &str) -> impl Iterator<Item = String> {
    path_segments_of(name)
        .into_iter()
        .zip(path)
        .filter_map(|(actual, requested)| {
            (actual != *requested)
                .then(|| extract_array_index(actual))
                .flatten()
        })
}
