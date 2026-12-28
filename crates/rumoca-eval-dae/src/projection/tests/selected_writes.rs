//! A loop that writes two computed cells per point visits only the points
//! that write the projected cell, with the original walk's exact result,
//! dependency order and fold edges.
use super::*;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Address {
    /// `y[2*i - 1] := u[2*i - 1] + u[2*i]; y[2*i] := u[2*i - 1] - u[2*i]`.
    Computed,
    /// The first address is `perm[i]`, whose read differs at every point.
    Permuted,
    /// `2*i` is `stride*i`, with the Integer input `stride` given the literal
    /// 2 at the call: exact only through the call-site integer profile.
    Strided,
    /// Both writes select `2*i - 1`, so the outer one wins and the even cells
    /// are never written.
    SameCell,
    /// The first address is `mod(2*i, w) + 1`: it wraps, so cell 1 is first
    /// written at the last point.
    Wrapped,
}

/// `function butterfly input Real u[w]; input Integer perm[w/2]; input
/// Integer stride; output Real y[w]; algorithm y := zeros(w); for i in 1:w/2
/// loop (two writes) end for;` called as `butterfly(u, {1, 3, 5, ...}, 2)`.
fn model(width: u32, address: Address) -> dae::Dae {
    let text = "function butterfly input Real u[:]; input Integer perm[:]; output Real y[size(u, 1)]; end butterfly;";
    let mut sources = SourceMap::new();
    let source = sources.add("selected_writes.mo", text);
    let at = provenance(source, 0, text.len());
    let half = width / 2;
    dae::Dae::construct(sources, |model| {
        let vector = model
            .types(|t| t.derived(dae::ValueType::array(dae::ScalarType::Real, [width]), at))?;
        let integer =
            model.types(|t| t.derived(dae::ValueType::scalar(dae::ScalarType::Integer), at))?;
        let permutation = model
            .types(|t| t.derived(dae::ValueType::array(dae::ScalarType::Integer, [half]), at))?;
        let domain = model.domains(|d| {
            d.structured(
                StructuredIndexDomain {
                    binders: vec![StructuredIndexBinder {
                        provenance: rumoca_core::IndexBinderProvenance::Generated,
                        id: 0,
                        display_name: "i".into(),
                        lower: 1,
                        upper: i64::from(half),
                        step: 1,
                    }],
                },
                at,
            )
        })?;
        let binder = model.domains(|d| d.binder(domain, 0, at))?;
        let (butterfly, ()) = model.function(
            dae::FunctionSignature::new(
                VarName::new("butterfly"),
                [vector, permutation, integer],
                [vector],
                at,
            ),
            |model, reservation| {
                let input =
                    model.functions(|f| f.parameter(&reservation, VarName::new("u"), 0, at))?;
                let perm =
                    model.functions(|f| f.parameter(&reservation, VarName::new("perm"), 1, at))?;
                let stride = model
                    .functions(|f| f.parameter(&reservation, VarName::new("stride"), 2, at))?;
                let y = model.functions(|f| f.output(&reservation, VarName::new("y"), 0, at))?;
                let mut initial = model.functions(|f| f.begin(reservation, at))?;
                let zeros = model.expressions(|e| {
                    let zero = e.at(at).literal(dae::DaeLiteral::Real(0.0))?;
                    e.at(at).array(vec![zero; width as usize])
                })?;
                model.functions(|f| f.assign(&mut initial, y, zeros, at))?;
                let mut iteration = model.functions(|f| f.begin_loop(initial, domain, [y], at))?;
                let old = model.functions(|f| f.read(iteration.body(), y, at))?;
                let body = Body {
                    input,
                    perm,
                    stride,
                    old,
                    binder,
                    width,
                    at,
                };
                let update = model.expressions(|e| body.update(e, address))?;
                model.functions(|f| f.assign_loop(&mut iteration, y, update, at))?;
                let completed = model.functions(|f| f.finish_loop(iteration, at))?;
                model.functions(|f| f.define(completed, at))
            },
        )?;
        let u =
            model.variables(|v| v.algebraic(VarName::new("u"), vector, at, Default::default()))?;
        model.expressions(|e| {
            let input = e.at(at).coordinate(dae::CoordinateInput::Algebraic(u))?;
            let mut odd = Vec::new();
            for cell in 0..i64::from(half) {
                odd.push(e.at(at).literal(dae::DaeLiteral::Integer(2 * cell + 1))?);
            }
            let perm = e.at(at).array(odd)?;
            let stride = e.at(at).literal(dae::DaeLiteral::Integer(2))?;
            e.at(at).call(butterfly, 0, [input, perm, stride])?;
            Ok(())
        })
    })
    .unwrap()
}

/// The loop body's operands: two writes of `old` per point.
struct Body<'dae> {
    input: dae::FunctionParameterId<'dae>,
    perm: dae::FunctionParameterId<'dae>,
    stride: dae::FunctionParameterId<'dae>,
    old: dae::ExprId<'dae>,
    binder: dae::DomainBinderId<'dae>,
    width: u32,
    at: dae::DaeProvenance,
}

impl<'dae> Body<'dae> {
    fn cell(&self, expression: dae::ExprId<'dae>) -> [dae::Subscript<'dae>; 1] {
        [dae::Subscript::Index {
            expression,
            provenance: self.at,
        }]
    }

    fn update(
        &self,
        e: &mut dae::Expressions<'_, 'dae>,
        address: Address,
    ) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
        let at = self.at;
        let u = e.at(at).function_parameter(self.input)?;
        let i = e.at(at).binder(self.binder)?;
        let [one, two] = integer_literals(e, at, [1, 2])?;
        let factor = match address {
            Address::Strided => e.at(at).function_parameter(self.stride)?,
            Address::Computed | Address::Permuted | Address::SameCell | Address::Wrapped => two,
        };
        let twice = e.at(at).binary(dae::BinaryOperator::Multiply, factor, i)?;
        let odd = e.at(at).binary(dae::BinaryOperator::Subtract, twice, one)?;
        let first = self.first_address(e, address, i, odd, twice)?;
        let a = e.at(at).index(u, self.cell(odd))?;
        let b = e.at(at).index(u, self.cell(twice))?;
        let sum = e.at(at).binary(dae::BinaryOperator::Add, a, b)?;
        let difference = e.at(at).binary(dae::BinaryOperator::Subtract, a, b)?;
        let written = e.at(at).array_update(self.old, sum, self.cell(first))?;
        let second = if address == Address::SameCell {
            odd
        } else {
            twice
        };
        e.at(at)
            .array_update(written, difference, self.cell(second))
    }

    fn first_address(
        &self,
        e: &mut dae::Expressions<'_, 'dae>,
        address: Address,
        i: dae::ExprId<'dae>,
        odd: dae::ExprId<'dae>,
        twice: dae::ExprId<'dae>,
    ) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
        let at = self.at;
        match address {
            Address::Computed | Address::Strided | Address::SameCell => Ok(odd),
            Address::Wrapped => {
                let [one, width] = integer_literals(e, at, [1, i64::from(self.width)])?;
                let wrapped = e.at(at).builtin(dae::PureBuiltin::Mod, [twice, width])?;
                e.at(at).binary(dae::BinaryOperator::Add, wrapped, one)
            }
            Address::Permuted => {
                let perm = e.at(at).function_parameter(self.perm)?;
                e.at(at).index(perm, self.cell(i))
            }
        }
    }
}

fn project<'dae>(
    view: dae::DaeView<'dae>,
    scalar: usize,
    cache: &mut ScalarCoordinateProjectionCache<'dae>,
) -> Vec<(u32, usize)> {
    let root = view.expression_id(view.expression_count() - 1).unwrap();
    let mut values = Vec::new();
    for_each_scalar_coordinate_cached(view, root, scalar, None, cache, |coordinate, scalar| {
        let dae::CoordinateView::Algebraic(variable) = coordinate else {
            panic!("algebraic fixture");
        };
        values.push((variable.index(), scalar));
    })
    .unwrap();
    values
}

/// Project every output cell with the selected-write walk and with the
/// original walk; returns the fold point passes and selected-write folds.
fn compare(width: u32, address: Address) -> (usize, usize) {
    let mut counts = (0, 0);
    model(width, address).inspect(|view| {
        let mut optimized = ScalarCoordinateProjectionCache::default();
        let mut reference = ScalarCoordinateProjectionCache {
            uncached_indexed_write_folds: true,
            ..Default::default()
        };
        for scalar in 0..width as usize {
            let expected = project(view, scalar, &mut reference);
            assert_eq!(project(view, scalar, &mut optimized), expected);
            // Cell 2k and 2k+1 read u[2k] and u[2k+1], in that order.
            let pair = scalar / 2 * 2;
            if matches!(address, Address::Computed | Address::Strided) {
                assert_eq!(expected, [(0, pair), (0, pair + 1)]);
            }
            assert_eq!(optimized.function_results, reference.function_results);
            assert_eq!(optimized.completed_folds, reference.completed_folds);
            assert_eq!(
                optimized.fold_edges, reference.fold_edges,
                "exact source graph edge order"
            );
        }
        assert_eq!(reference.selected_write_folds, 0);
        counts = (optimized.fold_point_walks, optimized.selected_write_folds);
    });
    counts
}

#[test]
fn two_computed_writes_per_point_match_the_original_walk() {
    let (_, selected) = compare(8, Address::Computed);
    assert!(selected > 0);
}

/// Two writes to one cell at one point, a wrapping address, and a cell first
/// written at the last point.
#[test]
fn overlapping_wrapping_and_late_writes_match_the_original_walk() {
    for address in [Address::SameCell, Address::Wrapped] {
        let (_, selected) = compare(8, address);
        assert!(selected > 0);
    }
}

/// Without exact function-body addresses every cell would read all of `u`.
#[test]
fn an_address_proven_from_a_call_site_integer_selects_its_cells() {
    let (_, selected) = compare(8, Address::Strided);
    assert!(selected > 0);
}

#[test]
fn an_address_that_reads_a_different_scalar_at_each_point_walks_every_point() {
    let (_, selected) = compare(8, Address::Permuted);
    assert_eq!(selected, 0);
}

#[test]
fn wide_literal_addresses_share_one_profile_without_an_unresolved_walk() {
    model(192, Address::Permuted).inspect(|view| {
        let mut cache = ScalarCoordinateProjectionCache::default();
        for scalar in [190, 0, 53, 191] {
            let pair = scalar / 2 * 2;
            assert_eq!(
                project(view, scalar, &mut cache),
                [(0, pair), (0, pair + 1)]
            );
        }
        assert_eq!(cache.function_results.len(), 4);
        let mut keys = cache.function_results.keys();
        let first = &keys.next().unwrap().integers;
        assert_eq!(first.len(), 97);
        assert!(keys.all(|key| Arc::ptr_eq(first, &key.integers)));
    });
}

/// Each cell is written at one point, so doubling the width doubles the
/// passes. The original walk visits every point for every cell (4×).
#[test]
fn point_passes_grow_linearly_with_the_written_width() {
    let (narrow, _) = compare(64, Address::Computed);
    let (wide, _) = compare(128, Address::Computed);
    assert!(wide < 3 * narrow, "{narrow} → {wide} passes");
}
