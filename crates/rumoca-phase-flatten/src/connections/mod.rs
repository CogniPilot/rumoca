//! Connection processing for the flatten phase (MLS §9).
//!
//! This module expands connect() statements into connection equations:
//! - Flow variables: sum to zero (Kirchhoff's current law)
//! - Non-flow (potential) variables: are equal
//!
//! ## MLS §9.2 Connection Semantics
//!
//! For each connection set:
//! - Potential (non-flow, non-stream) variables: equality equations
//!   `v1 = v2 = ... = vn` (n-1 equations)
//! - Flow variables: sum equation `f1 + f2 + ... + fn = 0` (1 equation)
//! - Stream variables: no ordinary equality equation for inside connectors;
//!   stream values are consumed through `inStream`/`actualStream` semantics
//!   (MLS §15).
//!
//! The sign convention for flow variables depends on whether the connector
//! is an inside or outside connector (MLS §9.2):
//! - Inside connector (component port): sign = +1
//! - Outside connector (model boundary): sign = -1
//!
//! ## Acceptance contract: subscripted connect endpoints (SPEC_0008)
//!
//! A `connect` argument may name one element or one slice of an array of
//! connectors (MLS §9.1.1: "the arguments of a connect-equation are component
//! references [...] the reference may include array subscripts"), and MLS §10.5
//! defines what such a reference denotes: a subscript consumes one *leading*
//! declared dimension, so a reference `a[i]` to a declaration `a[n, m]` denotes
//! a value of dimensions `[m]`, and `a[i, j]` denotes a scalar.
//!
//! Two consequences bind this module, and both are stated as acceptance
//! *before* any rejection:
//!
//! 1. **Accepted — element/slice endpoints count their own leaves.** The number
//!    of scalar equations generated for a connection set is the number of
//!    scalar leaves of its members (MLS §9.2: one equality per matched
//!    potential leaf, one sum per flow leaf; MLS §4.8 counts those scalars when
//!    balancing the model). The leaf count of an endpoint is therefore the
//!    product of the dimensions the endpoint *denotes* (MLS §10.5), never a
//!    constant 1 chosen because the endpoint carries a subscript. A connection
//!    `connect(a[i], b)` where `a[i]` and `b` both denote `Real[m]` is legal and
//!    must produce `m` scalar equations. Rejection as dimension-incompatible
//!    (CONN-008, MLS §9.2 "same named elements with the same dimensions") is
//!    admissible only when the denoted dimensions actually differ. This holds
//!    for endpoints whose base is one declared array in the flat model — a
//!    *primitive* connector array, or an array member of a connector. A slice of
//!    a *composite* connector array never reaches leaf counting at all; see the
//!    scope section below.
//!
//! 2. **Accepted — subscripts that a declaration can carry.** An endpoint
//!    subscript is accepted whenever the subscripted path names a declared
//!    component occurrence, whenever no declaration for its base is in view
//!    here, whenever its declaration carries *any* dimension, whenever the
//!    declaration still carries dimension expressions, and whenever the rank
//!    this phase can see is not authoritative evidence about the source (see
//!    `declared_rank_is_authoritative`). Only the provably impossible remainder
//!    is rejected: a subscript applied to a component whose declaration is
//!    proven to have *no* dimensions at all selects along a dimension MLS §10.5
//!    does not give it, so it is reported against both the connect endpoint and
//!    the declaration site (`EF026`) instead of being dropped. Dropping it would
//!    silently connect the whole component the subscript was meant to index.
//!
//! The scope of that `EF026` rejection — every shape MLS §9.1/§10.5 also
//! governs that the check structurally cannot see or deliberately does not
//! judge, each named with its current behaviour and its owner — is stated in
//! the [`endpoint_subscripts`] module docs.
//!
//! ## Acceptance contract: matched primitive member pairs (SPEC_0008)
//!
//! Expanding a `connect` pairs the primitive members of the two connectors by
//! name, and MLS §9.3 then constrains what such a matched pair may be: "flow
//! variables may only connect to other flow variables, stream variables only to
//! other stream variables" (CONN-003 and CONN-030), and "the primitive
//! components may only connect parameter variables to parameter variables and
//! constant variables to constant variables" (CONN-028). The stream and
//! variability clauses are decided in one place,
//! [`member_pairing::classify_connection_member_pair`], which
//! [`connect_primitive_vars`] and [`connect_sub_variable`] consult before
//! joining any pair to a connection set; the flow clause stays with
//! [`validate_flow_consistency`]. That module's docs state the full acceptance
//! contract — what is connected, what deliberately generates no equation, what
//! is not judged for lack of evidence — and the scope of the `EF027`/`EF028`
//! rejections it raises.

use rumoca_core::{ProvenanceSpan, Span, TypeId};
use rumoca_ir_ast as ast;
use rumoca_ir_ast::AstIndexMap as IndexMap;
use rumoca_ir_flat as flat;
use rustc_hash::FxHashMap;

use crate::errors::FlattenError;
use crate::path_utils::{segments as path_segments_of, strip_array_index};

mod active;
mod endpoint_subscripts;
mod equation_generation;
mod member_matching;
mod member_pairing;
mod path_index;
mod stream_operators;
pub(crate) use active::active_connections;
use endpoint_subscripts::*;
#[cfg(test)]
use equation_generation::process_connections;
use equation_generation::*;
pub(crate) use equation_generation::{
    connection_involves_disabled, process_connections_with_connector_quantity_policy,
    variables_referenced_in_statements,
};
use member_pairing::{
    MemberPairing, classify_connection_member_pair, connection_member_declaration,
};
use path_index::*;

/// Context for array output connection operations.
/// Groups related parameters to reduce function argument count.
struct ArrayConnCtx<'a> {
    path_a: &'a str,
    path_b: &'a str,
    var_a: &'a rumoca_core::VarName,
    var_b: &'a rumoca_core::VarName,
    a_is_primitive: bool,
    b_is_primitive: bool,
}

/// The connected pairs of constants or parameters (MLS §9.3): no connection
/// equation, but each must equal its partner, so each is asserted once, at
/// the span of the `connect` that paired it.
#[derive(Default)]
pub(super) struct StructuralPairs {
    pairs: Vec<(
        rumoca_core::VarName,
        rumoca_core::VarName,
        Option<rumoca_core::Span>,
    )>,
    seen: std::collections::BTreeSet<(rumoca_core::VarName, rumoca_core::VarName)>,
}

impl StructuralPairs {
    /// Record one pair, once whichever way round it was matched.
    fn record(&mut self, a: rumoca_core::VarName, b: rumoca_core::VarName) {
        let key = if a <= b {
            (a.clone(), b.clone())
        } else {
            (b.clone(), a.clone())
        };
        if self.seen.insert(key) {
            self.pairs.push((a, b, None));
        }
    }

    /// Give the pairs recorded since the last call the span of their `connect`.
    fn attribute(&mut self, span: rumoca_core::Span) {
        for (_, _, pair_span) in self.pairs.iter_mut().rev() {
            if pair_span.is_some() {
                break;
            }
            *pair_span = Some(span);
        }
    }

    /// The recorded pairs in the order their `connect`s were processed.
    pub(super) fn pairs(
        &self,
    ) -> impl Iterator<
        Item = (
            &rumoca_core::VarName,
            &rumoca_core::VarName,
            Option<rumoca_core::Span>,
        ),
    > {
        self.pairs.iter().map(|(a, b, span)| (a, b, *span))
    }
}

struct ConnectionBuildCtx<'a> {
    flat: &'a flat::Model,
    var_index: &'a ConnectionVarIndex,
    flow_pairs: &'a mut Vec<(rumoca_core::VarName, rumoca_core::VarName)>,
    potential_uf: &'a mut UnionFind,
    stream_uf: &'a mut UnionFind,
    structural_pairs: &'a mut StructuralPairs,
}

/// Precomputed lookup structures for connection path matching.
///
/// Built once per connection-processing pass to avoid repeated full scans and
/// repeated `path_segments_of` work in hot loops.
struct ConnectionVarIndex {
    /// Variables indexed by normalized base prefix (indices stripped), for
    /// connector-subvariable expansion lookups.
    subvars_by_base_prefix: FxHashMap<String, Vec<rumoca_core::VarName>>,
    /// Variables indexed by normalized full path (indices stripped), for exact
    /// path matching with array expansion.
    exact_by_base_path: FxHashMap<String, Vec<rumoca_core::VarName>>,
    /// Parsed path parts per variable name.
    parsed_parts_by_var: FxHashMap<rumoca_core::VarName, Vec<String>>,
}

impl ConnectionVarIndex {
    fn new(flat: &flat::Model) -> Self {
        Self::from_var_names(flat.variables.keys())
    }

    fn from_var_names<'a, I>(var_names: I) -> Self
    where
        I: IntoIterator<Item = &'a rumoca_core::VarName>,
    {
        let mut subvars_by_base_prefix: FxHashMap<String, Vec<rumoca_core::VarName>> =
            FxHashMap::default();
        let mut exact_by_base_path: FxHashMap<String, Vec<rumoca_core::VarName>> =
            FxHashMap::default();
        let mut parsed_parts_by_var: FxHashMap<rumoca_core::VarName, Vec<String>> =
            FxHashMap::default();

        for var_name in var_names {
            let parsed_parts: Vec<String> = path_segments_of(var_name.as_str())
                .into_iter()
                .map(std::borrow::ToOwned::to_owned)
                .collect();
            if parsed_parts.is_empty() {
                continue;
            }

            parsed_parts_by_var.insert(var_name.clone(), parsed_parts.clone());

            let exact_key = normalized_base_key_from_owned_parts(&parsed_parts);
            exact_by_base_path
                .entry(exact_key)
                .or_default()
                .push(var_name.clone());

            for prefix_len in 1..parsed_parts.len() {
                let key = normalized_base_key_from_owned_parts(&parsed_parts[..prefix_len]);
                subvars_by_base_prefix
                    .entry(key)
                    .or_default()
                    .push(var_name.clone());
            }
        }

        Self {
            subvars_by_base_prefix,
            exact_by_base_path,
            parsed_parts_by_var,
        }
    }

    fn parsed_parts(&self, var_name: &rumoca_core::VarName) -> Option<&[String]> {
        self.parsed_parts_by_var.get(var_name).map(Vec::as_slice)
    }

    fn subvar_candidates(&self, normalized_prefix: &str) -> Option<&[rumoca_core::VarName]> {
        self.subvars_by_base_prefix
            .get(normalized_prefix)
            .map(Vec::as_slice)
    }

    fn exact_candidates(&self, normalized_path: &str) -> Option<&[rumoca_core::VarName]> {
        self.exact_by_base_path
            .get(normalized_path)
            .map(Vec::as_slice)
    }
}

/// Per-connection lookup index for matching sub-variables on one connector side.
///
/// Built once for `(path_b, subs_b)` and reused for each sub-variable from the
/// opposite connector to avoid repeated scans in hot loops.
struct ConnectionSubMatchIndex {
    path_explicit_index_count: usize,
    exact_by_suffix: FxHashMap<String, rumoca_core::VarName>,
    by_suffix_and_indices: FxHashMap<String, rumoca_core::VarName>,
}

impl ConnectionSubMatchIndex {
    fn new(path: &str, subs: &[rumoca_core::VarName], var_index: &ConnectionVarIndex) -> Self {
        let path_segments = path_segments_of(path);
        let path_explicit_index_count = path_segments
            .iter()
            .filter(|segment| extract_array_index(segment).is_some())
            .count();

        let mut exact_by_suffix: FxHashMap<String, rumoca_core::VarName> = FxHashMap::default();
        let mut by_suffix_and_indices: FxHashMap<String, rumoca_core::VarName> =
            FxHashMap::default();

        for var in subs {
            if let Some(remainder) = var.as_str().strip_prefix(path)
                && let Some(suffix) = remainder.strip_prefix('.')
            {
                exact_by_suffix
                    .entry(suffix.to_string())
                    .or_insert_with(|| var.clone());
            }

            let fallback_parts;
            let b_parts = if let Some(parts) = var_index.parsed_parts(var) {
                parts
            } else {
                fallback_parts = path_segments_of(var.as_str())
                    .into_iter()
                    .map(std::borrow::ToOwned::to_owned)
                    .collect::<Vec<_>>();
                &fallback_parts
            };

            let Some((suffix, normalized_indices)) = extract_suffix_and_indices_for_path(
                b_parts,
                &path_segments,
                path_explicit_index_count,
            ) else {
                continue;
            };

            by_suffix_and_indices
                .entry(suffix_indices_key(&suffix, &normalized_indices))
                .or_insert_with(|| var.clone());
        }

        Self {
            path_explicit_index_count,
            exact_by_suffix,
            by_suffix_and_indices,
        }
    }

    fn find_match(&self, suffix: &str, normalized_indices_a: &str) -> Option<rumoca_core::VarName> {
        if let Some(var) = self.exact_by_suffix.get(suffix) {
            return Some(var.clone());
        }

        // If A has no indices and B path is also not explicitly indexed, there is
        // nothing else to match beyond the exact-name check above.
        if normalized_indices_a.is_empty() && self.path_explicit_index_count == 0 {
            return None;
        }

        self.by_suffix_and_indices
            .get(&suffix_indices_key(suffix, normalized_indices_a))
            .cloned()
    }
}

/// Check if a variable is a flow variable.
///
/// Per MLS §9.2 and CONN-003: Flow variables have the `flow` prefix
/// in their component declaration.
///
/// # Example
///
/// ```ignore
/// connector Pin
///     Real v;         // Potential variable (non-flow)
///     flow Real i;    // Flow variable
/// end Pin;
/// ```
pub(crate) fn is_flow_variable(flat: &flat::Model, var_name: &rumoca_core::VarName) -> bool {
    connection_member_declaration(flat, var_name).is_some_and(|v| v.flow)
}

/// Check if a variable is a stream variable.
///
/// Per MLS §15.2, stream connectors are handled by stream-specific equations
/// (`inStream`/`actualStream`) and must not be turned into direct potential
/// equality equations by `connect()`.
fn is_stream_variable(flat: &flat::Model, var_name: &rumoca_core::VarName) -> bool {
    connection_member_declaration(flat, var_name).is_some_and(|v| v.stream)
}

/// Check if a variable name is a subscripted reference to an existing array variable
/// with in-bounds subscript.
///
/// E.g., `"comp.v[1]"` is valid if `"comp.v"` exists in `flat.variables` with
/// dimension >= 1. Returns false for out-of-bounds subscripts like `"comp.v[2]"`
/// when `"comp.v"` is array[1].
///
/// This occurs when the instantiation phase resolves array dimension parameters
/// (e.g., `m=1`) and produces subscripted connection paths like `twoPulse.v[1]`.
fn is_subscripted_variable(var: &rumoca_core::VarName, flat: &flat::Model) -> bool {
    is_subscripted_variable_inner(var, flat).unwrap_or(false)
}

/// Resolve an element path to the declaration it selects from.
///
/// Returns the declaration's flat name, the declaration itself, and the literal
/// coordinates the path selects, so callers that must *name* the element
/// (equation generation) and callers that only need its rank share one proof.
fn declared_array_element<'flat>(
    var: &rumoca_core::VarName,
    flat: &'flat flat::Model,
) -> Option<(rumoca_core::VarName, &'flat flat::Variable, Vec<i64>)> {
    let (base_name, groups) = split_trailing_index_groups(var.as_str())?;
    let base = rumoca_core::VarName::new(&base_name);
    let base_var = flat.variables.get(&base)?;
    let indices: Option<Vec<i64>> = groups
        .iter()
        .map(|group| parse_literal_index_group_values(group))
        .collect::<Option<Vec<_>>>()
        .map(|groups| groups.into_iter().flatten().collect());
    let indices = indices?;

    if base_var.dims.is_empty() {
        // Collapsed connector-array fields may lose explicit dimensions in flat::Variable.
        // Accept positive scalar indices and map to the base variable.
        if indices.iter().all(|index| *index >= 1) {
            return Some((base, base_var, indices));
        }
        return None;
    }

    if indices.len() > base_var.dims.len() {
        return None;
    }

    let in_bounds = indices
        .iter()
        .zip(base_var.dims.iter())
        .all(|(index, dim)| *dim >= 1 && *index >= 1 && *index <= *dim);

    if in_bounds {
        Some((base, base_var, indices))
    } else {
        None
    }
}

fn subscripted_base_var_with_rank(
    var: &rumoca_core::VarName,
    flat: &flat::Model,
) -> Option<(rumoca_core::VarName, usize)> {
    declared_array_element(var, flat).map(|(base, _, indices)| (base, indices.len()))
}

/// Dimensions of the value one connection-set member denotes.
///
/// MLS §10.5: subscripting consumes leading dimensions, so an element path
/// `a[i]` of a declaration `a[n, m]` denotes dimensions `[m]` and `a[i, j]`
/// denotes a scalar `[]`. Whole-declaration members keep the declared
/// dimensions.
///
/// Returns `None` when the member resolves to no declaration, so callers keep
/// the difference between "denotes a scalar" and "unknown" instead of
/// collapsing both onto 1.
fn connection_endpoint_dims(flat: &flat::Model, var: &rumoca_core::VarName) -> Option<Vec<i64>> {
    if let Some(declared) = flat.variables.get(var) {
        return Some(declared.dims.clone());
    }
    let (_, base_var, indices) = declared_array_element(var, flat)?;
    if indices.len() >= base_var.dims.len() {
        return Some(Vec::new());
    }
    Some(base_var.dims[indices.len()..].to_vec())
}

fn subscripted_base_var(
    var: &rumoca_core::VarName,
    flat: &flat::Model,
) -> Option<rumoca_core::VarName> {
    subscripted_base_var_with_rank(var, flat).map(|(base, _)| base)
}

fn is_subscripted_variable_inner(var: &rumoca_core::VarName, flat: &flat::Model) -> Option<bool> {
    subscripted_base_var(var, flat).map(|_| true)
}

/// A set of variables that are connected together.
#[derive(Debug)]
struct ConnectionSet {
    /// All variables in this connection set.
    variables: Vec<rumoca_core::VarName>,
    /// Connection equation kind to generate for this set.
    kind: ConnectionKind,
    /// Scope where the connect() equation was declared.
    ///
    /// Empty string means root scope.
    scope: String,
    /// Representative source span for downstream diagnostics on generated
    /// connection equations. Points at the originating connect() statement
    /// (the first connection that contributed an endpoint to this set, in
    /// the order connections were processed). SPEC_0008: generated
    /// equations carry the originating connect() span, not Span::DUMMY.
    span: rumoca_core::Span,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ConnectionKind {
    Flow,
    Potential,
}

/// A semantic MLS §15.2 stream connection set.
///
/// Stream sets are kept per hierarchy level, exactly like the flow sets, because
/// MLS §9.1.2 defines the inside/outside role of a connector relative to the
/// class that declares the `connect`. A pass-through connector such as
/// `pipe.port_a` is the *outside* connector of the set declared inside `Pipe`
/// and the *inside* connector of the set declared in the enclosing model, and
/// MLS §15.2 weights the two roles with opposite flow signs. Merging the levels
/// into one global set would weight the same physical branch twice.
#[derive(Debug)]
struct StreamConnectionSet {
    /// Stream variables connected at this level.
    variables: Vec<rumoca_core::VarName>,
    /// Scope where the connect() equation was declared; empty means root scope.
    scope: String,
}

/// Union-Find data structure for building connection sets.
///
/// Uses index-based internal representation to minimize allocations.
/// rumoca_core::VarName strings are stored once and referenced by index.
struct UnionFind {
    /// Maps rumoca_core::VarName to its index.
    var_to_idx: IndexMap<rumoca_core::VarName, usize>,
    /// Parent array using indices (self-referential = root).
    parent: Vec<usize>,
    /// Rank for union-by-rank optimization.
    rank: Vec<usize>,
}

impl UnionFind {
    fn new() -> Self {
        Self {
            var_to_idx: IndexMap::default(),
            parent: Vec::new(),
            rank: Vec::new(),
        }
    }

    /// Get or create the index for a variable.
    fn get_or_insert_idx(&mut self, var: &rumoca_core::VarName) -> usize {
        if let Some(&idx) = self.var_to_idx.get(var) {
            idx
        } else {
            let idx = self.parent.len();
            self.var_to_idx.insert(var.clone(), idx);
            self.parent.push(idx); // Self-referential = root
            self.rank.push(0);
            idx
        }
    }

    /// Number of variables seen so far (a mark for [`Self::vars_since`]).
    fn len(&self) -> usize {
        self.parent.len()
    }

    /// Variables first seen after `mark`, in insertion order.
    fn vars_since(&self, mark: usize) -> impl Iterator<Item = &rumoca_core::VarName> {
        self.var_to_idx.keys().skip(mark)
    }

    /// Find the representative (root) of a variable's set with path compression.
    fn find_idx(&mut self, mut idx: usize) -> usize {
        // Find root
        let mut root = idx;
        while self.parent[root] != root {
            root = self.parent[root];
        }
        // Path compression
        while self.parent[idx] != root {
            let next = self.parent[idx];
            self.parent[idx] = root;
            idx = next;
        }
        root
    }

    /// Find the root rumoca_core::VarName for a variable.
    #[cfg(test)]
    fn find(&mut self, var: &rumoca_core::VarName) -> rumoca_core::VarName {
        let idx = self.get_or_insert_idx(var);
        let root_idx = self.find_idx(idx);
        self.var_to_idx
            .get_index(root_idx)
            .map(|(name, _)| name.clone())
            .unwrap()
    }

    /// Union two variables into the same set using union-by-rank.
    fn union(&mut self, a: &rumoca_core::VarName, b: &rumoca_core::VarName) {
        let idx_a = self.get_or_insert_idx(a);
        let idx_b = self.get_or_insert_idx(b);
        let root_a = self.find_idx(idx_a);
        let root_b = self.find_idx(idx_b);

        if root_a != root_b {
            // Union by rank
            if self.rank[root_a] < self.rank[root_b] {
                self.parent[root_a] = root_b;
            } else if self.rank[root_a] > self.rank[root_b] {
                self.parent[root_b] = root_a;
            } else {
                self.parent[root_b] = root_a;
                self.rank[root_a] += 1;
            }
        }
    }

    /// Get all connection sets.
    fn get_sets(&mut self) -> IndexMap<rumoca_core::VarName, Vec<rumoca_core::VarName>> {
        let mut sets: IndexMap<rumoca_core::VarName, Vec<rumoca_core::VarName>> =
            IndexMap::default();

        // Group variables by their root index
        // idx iterates 0..n where n = parent.len() = var_to_idx.len(), so
        // get_index(idx) is always in-bounds. find_idx(idx) returns an index
        // within [0, n) by the union-find path-compression invariant.
        let n = self.parent.len();
        debug_assert_eq!(
            n,
            self.var_to_idx.len(),
            "parent and var_to_idx must be co-sized"
        );
        for idx in 0..n {
            let root_idx = self.find_idx(idx);
            debug_assert!(root_idx < n, "find_idx must stay within bounds");
            let var = self
                .var_to_idx
                .get_index(idx)
                .expect("index within var_to_idx bounds")
                .0
                .clone();
            let root = self
                .var_to_idx
                .get_index(root_idx)
                .expect("root index within var_to_idx bounds")
                .0
                .clone();
            sets.entry(root).or_default().push(var);
        }

        sets
    }
}

/// Validate all connections before processing.
///
/// Checks for:
/// - CONN-001/CONN-003: Flow/non-flow prefix consistency (homogeneity)
/// - CONN-002: Type compatibility (Real vs Integer vs Boolean)
/// - CONN-008: Array dimension compatibility
///
/// For connector-level connections (non-primitive paths), validation is
/// performed on the expanded sub-variables during connection set building.
fn validate_connections(
    connections: &[&ast::InstanceConnection],
    flat: &flat::Model,
    type_roots: &IndexMap<TypeId, TypeId>,
    prefix_children: &FxHashMap<String, Vec<rumoca_core::VarName>>,
    var_index: &ConnectionVarIndex,
    connector_quantity_policy: crate::ConnectorQuantityPolicy,
    connector_quantity_warnings: &mut Vec<crate::ConnectorQuantityWarning>,
) -> Result<(), FlattenError> {
    for conn in connections {
        let path_a = conn.a.to_flat_string();
        let path_b = conn.b.to_flat_string();
        let var_a = rumoca_core::VarName::new(&path_a);
        let var_b = rumoca_core::VarName::new(&path_b);
        let span = conn.span;

        // Only validate primitive-to-primitive connections directly
        // Connector-level connections are validated when expanded to sub-variables
        let a_is_primitive = is_primitive_flat_var(flat, &var_a);
        let b_is_primitive = is_primitive_flat_var(flat, &var_b);
        let a_subscript_prim = !a_is_primitive && is_subscripted_variable(&var_a, flat);
        let b_subscript_prim = !b_is_primitive && is_subscripted_variable(&var_b, flat);

        if (a_is_primitive || a_subscript_prim) && (b_is_primitive || b_subscript_prim) {
            // Validate flow prefix consistency (CONN-001/CONN-003)
            validate_flow_consistency(flat, &var_a, &var_b, span)?;

            // Validate type compatibility (CONN-002)
            validate_type_compatibility(flat, type_roots, &var_a, &var_b, span)?;

            // Validate array dimension compatibility (CONN-008)
            validate_dimension_compatibility(flat, &var_a, &var_b, span)?;
            validate_quantity_compatibility(
                flat,
                &var_a,
                &var_b,
                span,
                connector_quantity_policy,
                connector_quantity_warnings,
            )?;
            continue;
        }

        // Connector-level connection: validate matched primitive members after expansion.
        let subs_a = find_sub_variables_indexed(&path_a, prefix_children, var_index);
        let subs_b = find_sub_variables_indexed(&path_b, prefix_children, var_index);
        // MLS §9.3: a primitive connector cannot match a connector with named elements.
        if (a_is_primitive || a_subscript_prim) && !subs_b.is_empty()
            || (b_is_primitive || b_subscript_prim) && !subs_a.is_empty()
        {
            return Err(FlattenError::incompatible_connectors(path_a, path_b, span));
        }
        if !subs_a.is_empty() && !subs_b.is_empty() {
            let mut ctx = ExpandedValidationCtx {
                path_a: &path_a,
                path_b: &path_b,
                flat,
                type_roots,
                span,
                var_index,
                connector_quantity_policy,
                connector_quantity_warnings,
            };
            validate_expanded_connector_connection(&subs_a, &subs_b, &mut ctx)?;
        }
    }
    Ok(())
}

#[derive(Debug, Clone)]
struct ValidationVarInfo {
    flow: bool,
    type_id: TypeId,
    dims: Vec<i64>,
    quantity: Option<String>,
    unit: Option<String>,
    source_span: Span,
}

struct ExpandedValidationCtx<'a> {
    path_a: &'a str,
    path_b: &'a str,
    flat: &'a flat::Model,
    type_roots: &'a IndexMap<TypeId, TypeId>,
    span: Span,
    var_index: &'a ConnectionVarIndex,
    connector_quantity_policy: crate::ConnectorQuantityPolicy,
    connector_quantity_warnings: &'a mut Vec<crate::ConnectorQuantityWarning>,
}

fn get_validation_var_info(
    flat: &flat::Model,
    var: &rumoca_core::VarName,
) -> Option<ValidationVarInfo> {
    if let Some(v) = flat.variables.get(var) {
        return Some(ValidationVarInfo {
            flow: v.flow,
            type_id: v.type_id,
            dims: v.dims.clone(),
            quantity: v.quantity.clone(),
            unit: v.unit.clone(),
            source_span: v.source_span,
        });
    }

    // Subscripted references (e.g., "x[1]") select from an array declaration.
    let (base_name, _, _) = declared_array_element(var, flat)?;
    let base_var = flat.variables.get(&base_name)?;

    Some(ValidationVarInfo {
        flow: base_var.flow,
        type_id: base_var.type_id,
        // MLS §10.5: indexing a subset of dimensions preserves the remaining
        // dimensions (e.g., `A[1]` of `A[2,3]` denotes `Real[3]`). One shared
        // resolution keeps CONN-008 validation and the generated equations'
        // scalar counts from drifting apart.
        dims: connection_endpoint_dims(flat, var)?,
        quantity: base_var.quantity.clone(),
        unit: base_var.unit.clone(),
        source_span: base_var.source_span,
    })
}

/// Validate that connected variables have consistent flow prefixes.
///
/// Per CONN-001 (Homogeneity) and CONN-003 (Flow-to-flow):
/// Both must be flow or both must be non-flow.
fn validate_flow_consistency(
    flat: &flat::Model,
    var_a: &rumoca_core::VarName,
    var_b: &rumoca_core::VarName,
    span: Span,
) -> Result<(), FlattenError> {
    let Some(info_a) = get_validation_var_info(flat, var_a) else {
        return Ok(());
    };
    let Some(info_b) = get_validation_var_info(flat, var_b) else {
        return Ok(());
    };
    let is_flow_a = info_a.flow;
    let is_flow_b = info_b.flow;

    if is_flow_a != is_flow_b {
        return Err(FlattenError::incompatible_connectors(
            format!(
                "{} ({})",
                var_a.as_str(),
                if is_flow_a { "flow" } else { "non-flow" }
            ),
            format!(
                "{} ({})",
                var_b.as_str(),
                if is_flow_b { "flow" } else { "non-flow" }
            ),
            span,
        ));
    }
    Ok(())
}

/// Validate that connected variables agree on the quantity attribute.
///
/// Per CONN-005 (MLS §9.2): variables with non-empty quantity attributes
/// must match.
fn validate_quantity_compatibility(
    flat: &flat::Model,
    var_a: &rumoca_core::VarName,
    var_b: &rumoca_core::VarName,
    span: Span,
    connector_quantity_policy: crate::ConnectorQuantityPolicy,
    connector_quantity_warnings: &mut Vec<crate::ConnectorQuantityWarning>,
) -> Result<(), FlattenError> {
    let (Some(info_a), Some(info_b)) = (
        get_validation_var_info(flat, var_a),
        get_validation_var_info(flat, var_b),
    ) else {
        return Ok(());
    };
    let (Some(qa), Some(qb)) = (info_a.quantity, info_b.quantity) else {
        return Ok(());
    };
    if qa.is_empty() || qb.is_empty() || qa == qb {
        return Ok(());
    }
    match connector_quantity_policy {
        crate::ConnectorQuantityPolicy::Strict => Err(FlattenError::incompatible_connectors(
            format!("{} (quantity: {qa})", var_a.as_str()),
            format!("{} (quantity: {qb})", var_b.as_str()),
            span,
        )),
        crate::ConnectorQuantityPolicy::Warn => {
            connector_quantity_warnings.push(crate::ConnectorQuantityWarning {
                variable_a: var_a.as_str().to_string(),
                variable_b: var_b.as_str().to_string(),
                quantity_a: qa,
                quantity_b: qb,
                unit_a: info_a.unit,
                unit_b: info_b.unit,
                connection_span: span,
                declaration_span_a: info_a.source_span,
                declaration_span_b: info_b.source_span,
            });
            Ok(())
        }
    }
}

/// Validate that connected variables have compatible types.
///
/// Per CONN-002 (Type matching): Matched primitive components must have
/// the same primitive types (Real, Integer, Boolean, String).
fn validate_type_compatibility(
    flat: &flat::Model,
    type_roots: &IndexMap<TypeId, TypeId>,
    var_a: &rumoca_core::VarName,
    var_b: &rumoca_core::VarName,
    span: Span,
) -> Result<(), FlattenError> {
    let type_a =
        get_validation_var_info(flat, var_a).map(|v| canonical_type_id(v.type_id, type_roots));
    let type_b =
        get_validation_var_info(flat, var_b).map(|v| canonical_type_id(v.type_id, type_roots));

    // Only check if both types are known and different
    if let (Some(ta), Some(tb)) = (type_a, type_b)
        && !ta.is_unknown()
        && !tb.is_unknown()
        && ta != tb
    {
        return Err(FlattenError::incompatible_connectors(
            format!("{} (type_id: {:?})", var_a.as_str(), ta),
            format!("{} (type_id: {:?})", var_b.as_str(), tb),
            span,
        ));
    }
    Ok(())
}

fn canonical_type_id(type_id: TypeId, type_roots: &IndexMap<TypeId, TypeId>) -> TypeId {
    // identity: a type with no recorded root in the union-find map is its own root.
    type_roots.get(&type_id).copied().unwrap_or(type_id)
}

/// Validate that connected variables have compatible array dimensions.
///
/// Per CONN-008 (MLS §9.2): Array dimensions must match for connection.
/// Per SPEC_0007: dimension evaluation happens in typecheck before flatten.
///
/// Empty dimensions `[]` indicates a scalar variable (0-dimensional).
/// Scalars must connect to scalars; arrays must connect to same-dimension arrays.
fn validate_dimension_compatibility(
    flat: &flat::Model,
    var_a: &rumoca_core::VarName,
    var_b: &rumoca_core::VarName,
    span: Span,
) -> Result<(), FlattenError> {
    let Some(info_a) = get_validation_var_info(flat, var_a) else {
        return Ok(());
    };
    let Some(info_b) = get_validation_var_info(flat, var_b) else {
        return Ok(());
    };
    let dims_a = &info_a.dims;
    let dims_b = &info_b.dims;

    if dims_a != dims_b {
        return Err(FlattenError::incompatible_connectors(
            format!("{} (dims: {:?})", var_a.as_str(), dims_a),
            format!("{} (dims: {:?})", var_b.as_str(), dims_b),
            span,
        ));
    }
    Ok(())
}

fn validate_expanded_connector_connection(
    subs_a: &[rumoca_core::VarName],
    subs_b: &[rumoca_core::VarName],
    ctx: &mut ExpandedValidationCtx<'_>,
) -> Result<(), FlattenError> {
    let unmatched = member_matching::unmatched_connector_members(
        (ctx.path_a, subs_a),
        (ctx.path_b, subs_b),
        ctx.var_index,
    );
    if !unmatched.is_empty() {
        return Err(unmatched.into_error(ctx.path_a, ctx.path_b, ctx.span));
    }
    let sub_match_index = ConnectionSubMatchIndex::new(ctx.path_b, subs_b, ctx.var_index);

    for sub_a in subs_a {
        let Some((suffix_a, indices_a)) = extract_suffix(sub_a.as_str(), ctx.path_a) else {
            continue;
        };
        let normalized_indices_a = strip_explicit_path_indices(&indices_a, ctx.path_a);

        let Some(var_b_match) =
            find_matching_var_b_indexed(&suffix_a, &normalized_indices_a, &sub_match_index)
        else {
            continue;
        };

        validate_flow_consistency(ctx.flat, sub_a, &var_b_match, ctx.span)?;
        validate_type_compatibility(ctx.flat, ctx.type_roots, sub_a, &var_b_match, ctx.span)?;
        validate_dimension_compatibility(ctx.flat, sub_a, &var_b_match, ctx.span)?;
        validate_quantity_compatibility(
            ctx.flat,
            sub_a,
            &var_b_match,
            ctx.span,
            ctx.connector_quantity_policy,
            ctx.connector_quantity_warnings,
        )?;
    }
    Ok(())
}

fn count_expanded_connector_matches(
    source_path: &str,
    source_members: &[rumoca_core::VarName],
    target_path: &str,
    target_members: &[rumoca_core::VarName],
    var_index: &ConnectionVarIndex,
) -> usize {
    let target_index = ConnectionSubMatchIndex::new(target_path, target_members, var_index);
    source_members
        .iter()
        .filter(|member| {
            let Some((suffix, indices)) = extract_suffix(member.as_str(), source_path) else {
                return false;
            };
            let indices = strip_explicit_path_indices(&indices, source_path);
            find_matching_var_b_indexed(&suffix, &indices, &target_index).is_some()
        })
        .count()
}

/// Reject the unsupported part of MLS §9.1.3 before connection-set building.
///
/// Identically declared expandable connectors need no augmentation and can use
/// the normal connector expansion below. If either side is expandable and any
/// existing member is absent on the peer, connecting only the intersection
/// would silently change the model. Full member-union augmentation belongs
/// before connection-set construction; until that elaboration exists, fail
/// explicitly at this boundary.
fn reject_expandable_connector_augmentation(
    connections: &[&ast::InstanceConnection],
    flat: &flat::Model,
    endpoint_index: &ConnectionEndpointIndex,
    prefix_children: &FxHashMap<String, Vec<rumoca_core::VarName>>,
    var_index: &ConnectionVarIndex,
) -> Result<(), FlattenError> {
    for conn in connections {
        let path_a = conn.a.to_flat_string();
        let path_b = conn.b.to_flat_string();
        let subs_a = find_sub_variables_indexed(&path_a, prefix_children, var_index);
        let subs_b = find_sub_variables_indexed(&path_b, prefix_children, var_index);
        if subs_a.is_empty() || subs_b.is_empty() {
            if endpoint_index.needs_expandable_augmentation(&conn.a)
                || endpoint_index.needs_expandable_augmentation(&conn.b)
            {
                return Err(FlattenError::unsupported_expandable_connector_augmentation(
                    path_a, path_b, conn.span,
                ));
            }
            continue;
        }

        let is_expandable = |members: &[rumoca_core::VarName]| {
            members.iter().any(|name| {
                flat.variables
                    .get(name)
                    .is_some_and(|var| var.from_expandable_connector)
            })
        };
        if !is_expandable(&subs_a) && !is_expandable(&subs_b) {
            continue;
        }

        let matched_a =
            count_expanded_connector_matches(&path_a, &subs_a, &path_b, &subs_b, var_index);
        let matched_b =
            count_expanded_connector_matches(&path_b, &subs_b, &path_a, &subs_a, var_index);
        if matched_a != subs_a.len() || matched_b != subs_b.len() {
            return Err(FlattenError::unsupported_expandable_connector_augmentation(
                path_a, path_b, conn.span,
            ));
        }
    }
    Ok(())
}

/// Find all primitive sub-variables under a connector path.
///
/// For example, if `prefix` is "r1.n" and the flat model has "r1.n.v" and "r1.n.i",
/// this returns those two variables.
///
/// This function also handles array connector expansion (MLS §10.1):
/// - For prefix "resistor.p" with flat vars "resistor[1].p.v", "resistor[2].p.v", etc.,
///   the function matches by allowing optional array indices after each path segment.
fn find_sub_variables_indexed(
    prefix: &str,
    prefix_children: &FxHashMap<String, Vec<rumoca_core::VarName>>,
    var_index: &ConnectionVarIndex,
) -> Vec<rumoca_core::VarName> {
    // First try O(1) prefix index lookup
    if let Some(children) = prefix_children.get(prefix) {
        return children.clone();
    }

    // If no exact matches, try matching with array index expansion (O(n) fallback)
    // through precomputed normalized-prefix candidates.
    find_sub_variables_with_array_expansion_indexed(prefix, var_index)
}

/// Find variables that match a path pattern exactly (with array expansion).
///
/// Unlike `find_sub_variables`, this finds variables that ARE the pattern with array expansion,
/// not sub-variables of the pattern. Used for output-to-output connections like
/// `connect(voltageSensor.v, v)` where `voltageSensor.v` maps to `voltageSensor[i].v`.
///
/// For path "voltageSensor.v", finds `voltageSensor[1].v`, `voltageSensor[2].v`, etc.
fn find_exact_match_with_array_expansion(
    path: &str,
    var_index: &ConnectionVarIndex,
) -> Vec<rumoca_core::VarName> {
    let segments = path_segments_of(path);
    if segments.is_empty() {
        return Vec::new();
    }
    let normalized_path = normalized_base_key_from_segments(&segments);
    let Some(candidates) = var_index.exact_candidates(&normalized_path) else {
        return Vec::new();
    };

    candidates
        .iter()
        .filter(|name| {
            var_index
                .parsed_parts(name)
                .is_some_and(|parts| matches_exactly_with_array_indices_cached(parts, &segments))
        })
        .cloned()
        .collect()
}

fn matches_exactly_with_array_indices_cached(name_parts: &[String], segments: &[&str]) -> bool {
    if segments.is_empty() {
        return false;
    }

    if name_parts.len() != segments.len() {
        return false;
    }

    for (i, segment) in segments.iter().enumerate() {
        if !compare_path_part(name_parts[i].as_str(), segment) {
            return false;
        }
    }

    true
}

fn find_sub_variables_with_array_expansion_indexed(
    prefix: &str,
    var_index: &ConnectionVarIndex,
) -> Vec<rumoca_core::VarName> {
    let segments = path_segments_of(prefix);
    if segments.is_empty() {
        return Vec::new();
    }
    let normalized_prefix = normalized_base_key_from_segments(&segments);
    let Some(candidates) = var_index.subvar_candidates(&normalized_prefix) else {
        return Vec::new();
    };

    candidates
        .iter()
        .filter(|name| {
            var_index
                .parsed_parts(name)
                .is_some_and(|parts| matches_with_array_indices_cached(parts, &segments))
        })
        .cloned()
        .collect()
}

fn matches_with_array_indices_cached(name_parts: &[String], segments: &[&str]) -> bool {
    if segments.is_empty() {
        return false;
    }

    if name_parts.len() <= segments.len() {
        return false;
    }

    for (i, segment) in segments.iter().enumerate() {
        if i >= name_parts.len() {
            return false;
        }

        if !compare_path_part_with_mode(name_parts[i].as_str(), segment, true) {
            return false;
        }
    }

    true
}

/// Find matching variable in B given suffix and array indices from A.
///
/// For array connector connections, we need to match elements by their indices:
/// - A: "resistor[1].p.v" with prefix "resistor.p" -> suffix "v", indices "[1]"
/// - B: prefix "plug_p.pin" -> look for "plug_p.pin[1].v"
///
/// `normalized_indices_a` must already have path-level explicit indices removed
/// (e.g. "[1][2]" from path `s[1].n` becomes "[2]").
fn find_matching_var_b_indexed(
    suffix: &str,
    normalized_indices_a: &str,
    sub_match_index: &ConnectionSubMatchIndex,
) -> Option<rumoca_core::VarName> {
    sub_match_index.find_match(suffix, normalized_indices_a)
}

fn is_primitive_flat_var(flat: &flat::Model, var: &rumoca_core::VarName) -> bool {
    flat.variables
        .get(var)
        .is_some_and(|info| info.is_primitive)
}

/// Connect array output variables.
///
/// Handles the case where one side is an expanded array component pattern and
/// the other side is an array variable. For example:
/// - `connect(voltageSensor.v, v)` where `voltageSensor[i].v` maps to `v[i]`
///
/// This generates connection equations for array-to-array output connections.
fn connect_array_output_variables(
    ctx: &ArrayConnCtx,
    flat: &flat::Model,
    var_index: &ConnectionVarIndex,
    flow_pairs: &mut Vec<(rumoca_core::VarName, rumoca_core::VarName)>,
    potential_uf: &mut UnionFind,
    stream_uf: &mut UnionFind,
    structural_pairs: &mut StructuralPairs,
) -> Result<(), FlattenError> {
    // Case 0: Neither side is primitive - both expand to array element variables
    // E.g., connect(positiveThreshold.y, timerPositive.u) where both are on array components
    // Expands to positiveThreshold[i].y = timerPositive[i].u
    if !ctx.a_is_primitive && !ctx.b_is_primitive {
        let mut expanded_a = find_exact_match_with_array_expansion(ctx.path_a, var_index);
        let mut expanded_b = find_exact_match_with_array_expansion(ctx.path_b, var_index);
        if !expanded_a.is_empty() && expanded_a.len() == expanded_b.len() {
            expanded_a.sort_by(|a, b| compare_path_index_order(a.as_str(), b.as_str()));
            expanded_b.sort_by(|a, b| compare_path_index_order(a.as_str(), b.as_str()));
            for (va, vb) in expanded_a.iter().zip(expanded_b.iter()) {
                connect_primitive_vars(
                    va,
                    vb,
                    flat,
                    flow_pairs,
                    potential_uf,
                    stream_uf,
                    structural_pairs,
                )?;
            }
            return Ok(());
        }
    }

    // Case 1: A is an array variable, B expands to multiple scalar variables
    // E.g., connect(v, voltageSensor.v) - connects v[i] to voltageSensor[i].v
    if ctx.a_is_primitive {
        let expanded_b = find_exact_match_with_array_expansion(ctx.path_b, var_index);
        if !expanded_b.is_empty() {
            connect_array_to_expanded(
                ctx.var_a,
                &expanded_b,
                flat,
                flow_pairs,
                potential_uf,
                stream_uf,
            );
            return Ok(());
        }
    }

    // Case 2: B is an array variable, A expands to multiple scalar variables
    // E.g., connect(voltageSensor.v, v) - connects voltageSensor[i].v to v[i]
    if ctx.b_is_primitive {
        let expanded_a = find_exact_match_with_array_expansion(ctx.path_a, var_index);
        if !expanded_a.is_empty() {
            connect_array_to_expanded(
                ctx.var_b,
                &expanded_a,
                flat,
                flow_pairs,
                potential_uf,
                stream_uf,
            );
            return Ok(());
        }
    }

    // Case 3: One side is a primitive output, the other is an array element reference
    // E.g., connect(inertialDelaySensitive[1].y, y[1]) where both are outputs
    // Only handle if the array variable is an output to avoid double-counting equations
    // (inputs don't need explicit connection equations as they're not unknowns)
    if let Some(set) = connect_output_to_array_element(ctx, flat) {
        let is_flow = set.iter().all(|v| is_flow_variable(flat, v));
        let is_stream = set.iter().all(|v| is_stream_variable(flat, v));
        if is_flow {
            for pair in set.windows(2) {
                flow_pairs.push((pair[0].clone(), pair[1].clone()));
            }
        } else if is_stream {
            for var in &set {
                stream_uf.union(&set[0], var);
            }
        } else {
            for var in &set {
                potential_uf.union(&set[0], var);
            }
        }
    }
    Ok(())
}

/// Handle connection between a primitive output and an array element reference (MLS §9.2).
///
/// For connections like `connect(comp.y, arr[1])` where:
/// - `comp.y` is a primitive scalar output variable
/// - `arr[1]` is element 1 of array output variable `arr`
///
/// Per MLS §9.2, connection equations create equality constraints between connected
/// variables. This function handles the case where one side is a primitive and the
/// other is an array element reference (e.g., from a for-loop expanded connection).
///
/// Only handles connections where the array variable is an OUTPUT, since input
/// array connections don't need explicit equations (inputs aren't unknowns per MLS §4.4.2.2).
///
/// Returns the connection set if this pattern matches, None otherwise.
fn connect_output_to_array_element(
    ctx: &ArrayConnCtx,
    flat: &flat::Model,
) -> Option<Vec<rumoca_core::VarName>> {
    let a_array_info = parse_array_element_ref(ctx.path_a, flat);
    let b_array_info = parse_array_element_ref(ctx.path_b, flat);

    // Helper to check if base is an output array
    let is_output_array = |base: &rumoca_core::VarName| -> bool {
        flat.variables
            .get(base)
            .is_some_and(|v| matches!(v.causality, rumoca_core::Causality::Output(_)))
    };

    match (
        ctx.a_is_primitive,
        ctx.b_is_primitive,
        a_array_info,
        b_array_info,
    ) {
        // A is primitive, B is array[idx] where array is output
        (true, false, _, Some((base_b, idx_b))) if is_output_array(&base_b) => {
            let subscripted_b =
                rumoca_core::VarName::new(format!("{}[{}]", base_b.as_str(), idx_b));
            Some(vec![ctx.var_a.clone(), subscripted_b])
        }
        // B is primitive, A is array[idx] where array is output
        (false, true, Some((base_a, idx_a)), _) if is_output_array(&base_a) => {
            let subscripted_a =
                rumoca_core::VarName::new(format!("{}[{}]", base_a.as_str(), idx_a));
            Some(vec![subscripted_a, ctx.var_b.clone()])
        }
        // Both are array element references for output arrays
        (false, false, Some((base_a, idx_a)), Some((base_b, idx_b)))
            if is_output_array(&base_a) || is_output_array(&base_b) =>
        {
            let subscripted_a =
                rumoca_core::VarName::new(format!("{}[{}]", base_a.as_str(), idx_a));
            let subscripted_b =
                rumoca_core::VarName::new(format!("{}[{}]", base_b.as_str(), idx_b));
            Some(vec![subscripted_a, subscripted_b])
        }
        _ => None,
    }
}

/// Parse an array element reference like `x[1]` to extract base name and index.
///
/// Returns Some((base_var_name, index)) if path ends with [n] and the base is
/// an array variable in the flat model.
fn parse_array_element_ref(path: &str, flat: &flat::Model) -> Option<(rumoca_core::VarName, i64)> {
    let parts = path_segments_of(path);
    let last = parts.last()?;
    let idx_group = extract_array_index(last)?;
    let idx = parse_single_index_group_value(&idx_group)?;

    let mut base_parts: Vec<String> = parts[..parts.len() - 1]
        .iter()
        .map(std::string::ToString::to_string)
        .collect();
    base_parts.push(strip_array_index(last).to_string());
    let base_var = rumoca_core::VarName::new(base_parts.join("."));

    let var = flat.variables.get(&base_var)?;
    if var.dims.is_empty() {
        return None; // Not an array
    }

    Some((base_var, idx))
}

/// Extract the base array path from a subscripted path.
///
/// Connect an array variable to a set of expanded scalar variables.
///
/// For array variable `v` with dims=[3] and expanded vars [voltageSensor[1].v, voltageSensor[2].v, voltageSensor[3].v],
/// this creates connections representing:
/// - v[1] = voltageSensor[1].v
/// - v[2] = voltageSensor[2].v
/// - v[3] = voltageSensor[3].v
///
/// Since the array variable is a single variable with multiple scalars, we create
/// synthetic subscripted variable names for the connection sets.
fn connect_array_to_expanded(
    array_var: &rumoca_core::VarName,
    expanded_vars: &[rumoca_core::VarName],
    flat: &flat::Model,
    flow_pairs: &mut Vec<(rumoca_core::VarName, rumoca_core::VarName)>,
    potential_uf: &mut UnionFind,
    stream_uf: &mut UnionFind,
) {
    // Create synthetic subscripted variable names for the array
    // The array var "v" with expanded vars ["voltageSensor[1].v", "voltageSensor[2].v", "voltageSensor[3].v"]
    // creates connections: "v[1]" - "voltageSensor[1].v", etc.
    for expanded_var in expanded_vars {
        // Extract the index from the expanded variable name
        // e.g., "voltageSensor[1].v" -> extract "[1]"
        let Some(idx_str) = first_array_index_group(expanded_var.as_str()) else {
            continue;
        };

        // Create synthetic subscripted name: "v" + "[1]" -> "v[1]"
        let subscripted_name =
            rumoca_core::VarName::new(format!("{}{}", array_var.as_str(), idx_str));

        // Determine flow/non-flow based on the array variable
        let is_flow = is_flow_variable(flat, array_var);
        let is_stream = is_stream_variable(flat, array_var);

        if is_flow {
            flow_pairs.push((subscripted_name, expanded_var.clone()));
        } else if is_stream {
            stream_uf.union(&subscripted_name, expanded_var);
        } else {
            potential_uf.union(&subscripted_name, expanded_var);
        }
    }
}

/// Connect a single sub-variable from connector A to matching sub-variable in connector B.
///
/// This helper reduces nesting in `build_connection_sets` by extracting the
/// inner loop logic for matching and connecting sub-variables.
///
/// Handles array connector expansion (MLS §10.1):
/// - For "resistor[1].p.v" with prefix "resistor.p", extracts suffix "v" and indices "[1]"
/// - Finds matching "plug_p.pin[1].v" in B's sub-variables
fn connect_sub_variable(
    sub_a: &rumoca_core::VarName,
    path_a: &str,
    path_b: &str,
    sub_match_index: &ConnectionSubMatchIndex,
    ctx: &mut ConnectionBuildCtx<'_>,
) -> Result<bool, FlattenError> {
    let Some((suffix_a, indices_a)) = extract_suffix(sub_a.as_str(), path_a) else {
        return Ok(false);
    };
    let normalized_indices_a = strip_explicit_path_indices(&indices_a, path_a);

    // Find matching variable in B with same suffix and array indices
    let Some(var_b_match) =
        find_matching_var_b_indexed(&suffix_a, &normalized_indices_a, sub_match_index)
    else {
        return Ok(false);
    };
    let conn_a = scalarize_collapsed_connector_element(sub_a, path_a, ctx.flat);
    let mut conn_b = scalarize_collapsed_connector_element(&var_b_match, path_b, ctx.flat);

    // When B is an indexless collapsed connector-array member (e.g. `plugs_n.pin.i`)
    // matched against an indexed A sub-variable (e.g. `plug_p.pin[2].i`), preserve
    // element pairing by applying A's trailing element indices to B.
    //
    // This keeps per-element connection sets separate for array connect() expansions.
    let path_a_has_index = path_has_explicit_index(path_a);
    let path_b_has_index = path_has_explicit_index(path_b);
    let a_missing_last_seg_index = missing_index_on_last_prefix_segment(sub_a.as_str(), path_a);
    if !indices_a.is_empty() && !path_b_has_index {
        let b_dims = ctx
            .flat
            .variables
            .get(&conn_b)
            .map(|v| v.dims.clone())
            .unwrap_or_default();
        let dims_len = b_dims.len();
        let scalar_size = scalar_size_from_dims(&b_dims);

        // Some flattened connector-array members arrive with missing dims.
        // If A carries an index only on the last connector segment relative to
        // its prefix, project one trailing element index from A.
        //
        // Guardrails:
        // - Only project for actual multi-element arrays (scalar_size > 1).
        // - Validate projected indices are in-range for B's dimensions.
        // This prevents invalid projections like `starpoints.pin[2]` onto `pin[1]`.
        let projected_dims_len = if dims_len > 0 {
            if scalar_size > 1 { dims_len } else { 0 }
        } else if !path_a_has_index && a_missing_last_seg_index {
            1
        } else {
            0
        };
        if projected_dims_len > 0
            && let Some(idx_suffix) = select_indices_for_dims(&indices_a, projected_dims_len)
        {
            let projected_dims = if dims_len >= projected_dims_len {
                &b_dims[dims_len - projected_dims_len..]
            } else {
                &b_dims[..]
            };
            let index_in_bounds = projected_dims.is_empty()
                || projected_indices_within_dims(&idx_suffix, projected_dims);
            let idx_already_present = path_segments_of(conn_b.as_str())
                .iter()
                .filter_map(|part| extract_array_index(part))
                .any(|idx| idx == idx_suffix);
            if index_in_bounds && !idx_already_present {
                conn_b = rumoca_core::VarName::new(format!("{}{}", conn_b.as_str(), idx_suffix));
            }
        }
    }

    // MLS §9.3 pairing rules. A structural pair generates nothing (and, like
    // the pre-match skip it replaces, reports "unmatched" so the reverse
    // expansion direction is still attempted); a pair MLS forbids is rejected.
    if classify_connection_member_pair(ctx.flat, &conn_a, &conn_b)? == MemberPairing::NoEquation {
        ctx.structural_pairs.record(conn_a, conn_b);
        return Ok(false);
    }

    // Connect matching sub-variables based on flow/non-flow type
    if is_flow_variable(ctx.flat, &conn_a) {
        ctx.flow_pairs.push((conn_a, conn_b));
    } else if is_stream_variable(ctx.flat, &conn_a) && is_stream_variable(ctx.flat, &conn_b) {
        // MLS §15.2 stream connectors are handled separately from flow/potential sets.
        ctx.stream_uf.union(&conn_a, &conn_b);
    } else {
        // Both sides agree on the stream prefix: a one-sided `stream` was
        // rejected above, so this branch can only be a potential pair.
        ctx.potential_uf.union(&conn_a, &conn_b);
    }
    Ok(true)
}

/// The two read-only member lookups a connection resolves its sides through.
#[derive(Clone, Copy)]
struct MemberLookup<'a> {
    var_index: &'a ConnectionVarIndex,
    prefix_children: &'a FxHashMap<String, Vec<rumoca_core::VarName>>,
}

/// Process a single connection and update the connection structures.
fn process_connection(
    conn: &ast::InstanceConnection,
    flat: &flat::Model,
    lookup: &MemberLookup<'_>,
    flow_pairs: &mut Vec<(rumoca_core::VarName, rumoca_core::VarName)>,
    potential_uf: &mut UnionFind,
    stream_uf: &mut UnionFind,
    structural_pairs: &mut StructuralPairs,
) -> Result<(), FlattenError> {
    let MemberLookup {
        var_index,
        prefix_children,
    } = *lookup;
    let path_a = conn.a.to_flat_string();
    let path_b = conn.b.to_flat_string();
    let var_a = rumoca_core::VarName::new(&path_a);
    let var_b = rumoca_core::VarName::new(&path_b);

    let a_is_primitive = is_primitive_flat_var(flat, &var_a);
    let b_is_primitive = is_primitive_flat_var(flat, &var_b);

    if a_is_primitive && b_is_primitive {
        return connect_primitive_vars(
            &var_a,
            &var_b,
            flat,
            flow_pairs,
            potential_uf,
            stream_uf,
            structural_pairs,
        );
    }

    // Handle subscripted references to array variables: e.g., "comp.v[1]" where
    // flat.variables has "comp.v" as array[1]. The subscript comes from instantiation
    // resolving array dimension parameters. Treat as primitive since it refers to a
    // known variable's element.
    let a_subscript_prim = !a_is_primitive && is_subscripted_variable(&var_a, flat);
    let b_subscript_prim = !b_is_primitive && is_subscripted_variable(&var_b, flat);
    if (a_is_primitive || a_subscript_prim) && (b_is_primitive || b_subscript_prim) {
        return connect_primitive_vars(
            &var_a,
            &var_b,
            flat,
            flow_pairs,
            potential_uf,
            stream_uf,
            structural_pairs,
        );
    }

    // At least one is a connector - try expansion
    let subs_a = find_sub_variables_indexed(&path_a, prefix_children, var_index);
    let subs_b = find_sub_variables_indexed(&path_b, prefix_children, var_index);

    if !subs_a.is_empty() && !subs_b.is_empty() {
        let mut ctx = ConnectionBuildCtx {
            flat,
            var_index,
            flow_pairs,
            potential_uf,
            stream_uf,
            structural_pairs,
        };
        return expand_connector_connection(&subs_a, &path_a, &path_b, &subs_b, &mut ctx);
    }

    let ctx = ArrayConnCtx {
        path_a: &path_a,
        path_b: &path_b,
        var_a: &var_a,
        var_b: &var_b,
        a_is_primitive,
        b_is_primitive,
    };
    connect_array_output_variables(
        &ctx,
        flat,
        var_index,
        flow_pairs,
        potential_uf,
        stream_uf,
        structural_pairs,
    )
}

/// Connect two primitive variables directly based on flow type.
///
/// MLS §9.3 pairing rules are decided by [`classify_connection_member_pair`]
/// first: a structural pair generates nothing, and a pair MLS forbids is
/// rejected here rather than dropped.
fn connect_primitive_vars(
    var_a: &rumoca_core::VarName,
    var_b: &rumoca_core::VarName,
    flat: &flat::Model,
    flow_pairs: &mut Vec<(rumoca_core::VarName, rumoca_core::VarName)>,
    potential_uf: &mut UnionFind,
    stream_uf: &mut UnionFind,
    structural_pairs: &mut StructuralPairs,
) -> Result<(), FlattenError> {
    if classify_connection_member_pair(flat, var_a, var_b)? == MemberPairing::NoEquation {
        structural_pairs.record(var_a.clone(), var_b.clone());
        return Ok(());
    }

    let is_flow_a = is_flow_variable(flat, var_a);
    let is_flow_b = is_flow_variable(flat, var_b);

    if is_flow_a && is_flow_b {
        flow_pairs.push((var_a.clone(), var_b.clone()));
    } else if is_stream_variable(flat, var_a) && is_stream_variable(flat, var_b) {
        stream_uf.union(var_a, var_b);
    } else if !is_flow_a && !is_flow_b {
        // Both sides agree on the stream prefix here: `classify_connection_member_pair`
        // has already rejected a one-sided `stream`, and a two-sided one took
        // the branch above.
        potential_uf.union(var_a, var_b);
    }
    // Mismatched flow/non-flow is caught by validation
    Ok(())
}

/// Expand a connector connection to its sub-variables.
fn expand_connector_connection(
    subs_a: &[rumoca_core::VarName],
    path_a: &str,
    path_b: &str,
    subs_b: &[rumoca_core::VarName],
    ctx: &mut ConnectionBuildCtx<'_>,
) -> Result<(), FlattenError> {
    let sub_match_index = ConnectionSubMatchIndex::new(path_b, subs_b, ctx.var_index);
    let mut matched = 0usize;
    for sub_a in subs_a {
        if connect_sub_variable(sub_a, path_a, path_b, &sub_match_index, ctx)? {
            matched += 1;
        }
    }
    if matched != 0 {
        return Ok(());
    }

    // Connector arrays can be represented asymmetrically: one side may retain
    // an indexless array member (`heat.port.T`, dims=[N]) while the other is
    // expanded into connector elements (`pipe.ports[1].T`, ...). Matching from
    // the expanded side supplies the element index needed to project the
    // collapsed member, so retry in the opposite direction when the first
    // representation produced no pairs.
    let reverse_match_index = ConnectionSubMatchIndex::new(path_a, subs_a, ctx.var_index);
    for sub_b in subs_b {
        connect_sub_variable(sub_b, path_b, path_a, &reverse_match_index, ctx)?;
    }
    Ok(())
}

/// Build connection sets from individual connections.
///
/// Uses union-find to group connected variables transitively.
/// Separates flow and non-flow variables into different sets.
///
/// **Key**: Flow connection sets are built per hierarchical level (MLS §9.2).
/// When a boundary connector participates in both internal and external
/// connections, each level generates its own flow sum equation. This ensures
/// correct equation counts for hierarchical connector pass-through.
///
/// Flow connection sets are computed per-scope (hierarchy level where connect
/// was declared) because each scope generates its own flow conservation
/// equations. This is needed since we don't do alias elimination — intermediate
/// connector variables need their own flow sum equations at each level.
///
/// Potential (equality) connection sets use a global union-find since
/// N-1 equality equations give the same count whether split or merged.
///
/// Stream connection sets are computed per-scope for the same reason as the
/// flow sets: MLS §15.2 weights an inside connector with `max(-m_flow, 0)` and
/// an outside connector with `max(+m_flow, 0)`, and that role is only defined
/// relative to the level that declares the `connect` (MLS §9.1.2).
fn build_connection_sets(
    connections: &[&ast::InstanceConnection],
    flat: &flat::Model,
    prefix_children: &FxHashMap<String, Vec<rumoca_core::VarName>>,
    var_index: &ConnectionVarIndex,
) -> Result<
    (
        Vec<ConnectionSet>,
        Vec<StreamConnectionSet>,
        StructuralPairs,
    ),
    FlattenError,
> {
    let mut potential_uf = UnionFind::new();
    let mut result = Vec::new();
    let mut stream_sets: Vec<StreamConnectionSet> = Vec::new();

    // SPEC_0008: every generated connection equation carries real provenance.
    // Track direct connect() spans first; scalarized array members that do not
    // appear as direct endpoints use their owning flat variable span.
    let mut var_first_span: FxHashMap<rumoca_core::VarName, rumoca_core::Span> =
        FxHashMap::default();
    let record_var_span = |map: &mut FxHashMap<rumoca_core::VarName, rumoca_core::Span>,
                           var: rumoca_core::VarName,
                           span: rumoca_core::Span| {
        map.entry(var).or_insert(span);
    };
    for conn in connections {
        record_var_span(
            &mut var_first_span,
            rumoca_core::VarName::new(conn.a.to_flat_string()),
            conn.span,
        );
        record_var_span(
            &mut var_first_span,
            rumoca_core::VarName::new(conn.b.to_flat_string()),
            conn.span,
        );
    }

    // Group connections by scope (hierarchy level where connect was declared).
    let mut connections_by_scope: IndexMap<&str, Vec<&ast::InstanceConnection>> =
        IndexMap::default();
    for conn in connections {
        connections_by_scope
            .entry(&conn.scope)
            .or_default()
            .push(conn);
    }

    // Process each scope separately for flow and stream pairs, globally for
    // potential variables.
    let mut structural_pairs = StructuralPairs::default();
    let lookup = MemberLookup {
        var_index,
        prefix_children,
    };
    for (scope, scope_conns) in &connections_by_scope {
        let mut flow_pairs: Vec<(rumoca_core::VarName, rumoca_core::VarName)> = Vec::new();
        let mut stream_uf = UnionFind::new();
        for conn in scope_conns {
            let marks = (flow_pairs.len(), potential_uf.len(), stream_uf.len());
            process_connection(
                conn,
                flat,
                &lookup,
                &mut flow_pairs,
                &mut potential_uf,
                &mut stream_uf,
                &mut structural_pairs,
            )?;
            structural_pairs.attribute(conn.span);
            let members = flow_pairs[marks.0..]
                .iter()
                .flat_map(|(a, b)| [a, b])
                .chain(potential_uf.vars_since(marks.1))
                .chain(stream_uf.vars_since(marks.2));
            record_member_spans(&mut var_first_span, members, conn.span);
        }

        let mut scope_uf = UnionFind::new();
        for (a, b) in flow_pairs {
            scope_uf.union(&a, &b);
        }
        for (_root, vars) in scope_uf.get_sets() {
            if vars.len() >= 2 {
                let span = representative_connection_span(&vars, &var_first_span, flat)?;
                result.push(ConnectionSet {
                    variables: vars,
                    kind: ConnectionKind::Flow,
                    scope: (*scope).to_string(),
                    span,
                });
            }
        }

        for (_root, vars) in stream_uf.get_sets() {
            // A semantic stream set must retain real connect provenance even
            // though equations are emitted only for its outside endpoints.
            representative_connection_span(&vars, &var_first_span, flat)?;
            stream_sets.push(StreamConnectionSet {
                variables: vars,
                scope: (*scope).to_string(),
            });
        }
    }

    // Extract potential connection sets (global — equality equations count
    // is the same whether merged or split: N-1 for N variables either way)
    for (_root, vars) in potential_uf.get_sets() {
        if vars.len() >= 2 {
            let span = representative_connection_span(&vars, &var_first_span, flat)?;
            result.push(ConnectionSet {
                variables: vars,
                kind: ConnectionKind::Potential,
                scope: String::new(),
                span,
            });
        }
    }

    Ok((result, stream_sets, structural_pairs))
}

/// The members a `connect` paired (e.g. `a.f` of `connect(a, b)`) take its
/// span unless an earlier `connect` gave them one, so their set's equations
/// point at a `connect` rather than at a member declaration inside the
/// connector class.
fn record_member_spans<'a>(
    var_first_span: &mut FxHashMap<rumoca_core::VarName, rumoca_core::Span>,
    members: impl Iterator<Item = &'a rumoca_core::VarName>,
    span: rumoca_core::Span,
) {
    for var in members {
        var_first_span.entry(var.clone()).or_insert(span);
    }
}

fn representative_connection_span(
    vars: &[rumoca_core::VarName],
    var_first_span: &FxHashMap<rumoca_core::VarName, rumoca_core::Span>,
    flat: &flat::Model,
) -> Result<rumoca_core::Span, FlattenError> {
    vars.iter()
        .filter_map(|var| {
            var_first_span
                .get(var)
                .copied()
                .filter(|span| !span.is_dummy())
                .or_else(|| flat_variable_source_span(flat, var))
        })
        .min_by_key(|span| (span.source.0, span.start.0, span.end.0))
        .ok_or_else(|| {
            FlattenError::missing_source_context(format!(
                "connection set `{}` has no source span",
                vars.iter()
                    .map(rumoca_core::VarName::as_str)
                    .collect::<Vec<_>>()
                    .join(", ")
            ))
        })
}

fn flat_variable_source_span(
    flat: &flat::Model,
    var: &rumoca_core::VarName,
) -> Option<rumoca_core::Span> {
    flat.variables
        .get(var)
        .map(|variable| variable.source_span)
        .or_else(|| {
            subscripted_base_var(var, flat)
                .and_then(|base| flat.variables.get(&base))
                .map(|variable| variable.source_span)
        })
        .filter(|span| !span.is_dummy())
}

fn require_connection_provenance(
    span: Span,
    context: &'static str,
) -> Result<ProvenanceSpan, FlattenError> {
    span.require_provenance(context)
        .map_err(|err| FlattenError::missing_source_context(err.to_string()))
}

fn require_flat_variable_provenance(
    flat: &flat::Model,
    var: &rumoca_core::VarName,
    context: &'static str,
) -> Result<ProvenanceSpan, FlattenError> {
    let span = flat_variable_source_span(flat, var).ok_or_else(|| {
        FlattenError::missing_source_context(format!(
            "{context} for `{}` has no source span",
            var.as_str()
        ))
    })?;
    require_connection_provenance(span, context)
}

/// Create a component reference expression for a variable name.
fn var_to_expr(var_name: &rumoca_core::VarName, span: ProvenanceSpan) -> rumoca_core::Expression {
    rumoca_core::Expression::VarRef {
        name: var_name.clone().into(),
        subscripts: Vec::new(),
        span: span.span(),
    }
}

/// Materialize one connection-set member as a Flat expression.
///
/// Connection sets are keyed by rendered path, so a member that is one element
/// of a declared array connector arrives as `base[i]`. Emitting that key as a
/// reference *name* would name a coordinate no Flat declaration owns — every
/// consumer that resolves references against the declared variable set rejects
/// it (`ED008` at the Flat/DAE boundary). Resolving the element back to its
/// declaration keeps the reference on the declared coordinate and moves the
/// selection into structured subscripts, and lets the member carry the exact
/// occurrence identity the declaration already proved.
fn connection_member_expr(
    flat: &flat::Model,
    var_name: &rumoca_core::VarName,
    span: ProvenanceSpan,
) -> rumoca_core::Expression {
    if flat.variables.contains_key(var_name) {
        return var_to_expr(var_name, span);
    }
    let Some((base, declaration, indices)) = declared_array_element(var_name, flat) else {
        return var_to_expr(var_name, span);
    };
    let name = match declaration.component_ref.clone() {
        Some(component_ref) => {
            rumoca_core::Reference::with_component_reference(base.as_str(), component_ref)
        }
        None => rumoca_core::Reference::from_var_name(base),
    };
    rumoca_core::Expression::VarRef {
        name: name.with_instance_id(declaration.instance_id),
        subscripts: indices
            .into_iter()
            .map(|value| rumoca_core::Subscript::generated_index_with_provenance(value, span))
            .collect(),
        span: span.span(),
    }
}

/// Create a residual expression: lhs - rhs (for equation lhs = rhs).
fn create_equality_residual(
    lhs: rumoca_core::Expression,
    rhs: rumoca_core::Expression,
    span: ProvenanceSpan,
) -> rumoca_core::Expression {
    rumoca_core::Expression::Binary {
        op: rumoca_core::OpBinary::Sub,
        lhs: Box::new(lhs),
        rhs: Box::new(rhs),
        span: span.span(),
    }
}

/// Create a sum expression: a + b + c + ...
fn create_sum(
    exprs: Vec<rumoca_core::Expression>,
    span: ProvenanceSpan,
) -> rumoca_core::Expression {
    if exprs.is_empty() {
        return rumoca_core::Expression::Literal {
            value: rumoca_core::Literal::Integer(0),
            span: span.span(),
        };
    }

    // SAFETY: is_empty() check above guarantees at least one element
    let mut iter = exprs.into_iter();
    let mut result = iter.next().unwrap();

    for expr in iter {
        result = rumoca_core::Expression::Binary {
            op: rumoca_core::OpBinary::Add,
            lhs: Box::new(result),
            rhs: Box::new(expr),
            span: span.span(),
        };
    }

    result
}

#[cfg(test)]
mod endpoint_subscript_tests;
#[cfg(test)]
mod family_view_tests;
#[cfg(test)]
mod scalar_count_tests;
#[cfg(test)]
mod stream_mixing_tests;
#[cfg(test)]
mod tests;
