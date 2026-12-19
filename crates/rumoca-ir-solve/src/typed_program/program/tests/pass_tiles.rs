//! SOLVE-C104 for tiled loops: windows that stride by at least their extent,
//! guards against an affine form of a capture, folds nested in a pass, and
//! early exits that intervals decide.

use super::*;
use crate::IndependentPasses;

fn domain(binders: &[(&str, i64, i64)]) -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: binders
            .iter()
            .enumerate()
            .map(|(id, (name, lower, upper))| StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id,
                display_name: (*name).to_string(),
                lower: *lower,
                upper: *upper,
                step: 1,
            })
            .collect(),
    }
}

fn integer() -> SolveValueType {
    SolveValueType::scalar(SolveScalarType::integer(profile()))
}

fn vector(length: u32) -> SolveValueType {
    SolveValueType::tensor(SolveScalarType::real(profile()), vec![length]).unwrap()
}

fn int<'r>(
    region: &mut TypedProgramBuilder<'r>,
    value: i64,
) -> Result<ProgramRegister<'r>, SolveProgramConstructionError> {
    region.constant(SolveValue::integer(profile(), value).unwrap(), span(40))
}

/// `(x - 1) * width + 1`: where tile `x` of `width` starts.
fn tile_start<'r>(
    region: &mut TypedProgramBuilder<'r>,
    x: ProgramRegister<'r>,
    width: ProgramRegister<'r>,
) -> Result<ProgramRegister<'r>, SolveProgramConstructionError> {
    let one = int(region, 1)?;
    let before = region.binary(SolveBinaryOperator::Subtract, x, one, span(41))?;
    let offset = region.binary(SolveBinaryOperator::Multiply, before, width, span(42))?;
    region.binary(SolveBinaryOperator::Add, offset, one, span(43))
}

fn window(start: ProgramRegister<'_>, extent: u32) -> [ProgramTensorViewAxis<'_>; 1] {
    [ProgramTensorViewAxis::Window { start, extent }]
}

/// The Integer captures of a [`tile_fold`]: `k` and `unknown` come from input
/// slots, `two` is the constant 2, so its interval is that one value.
struct Captures<'r> {
    k: ProgramRegister<'r>,
    two: ProgramRegister<'r>,
    unknown: ProgramRegister<'r>,
}

/// A fold over `j` in `2..=passes` carrying a real vector of `length`, whose
/// pass is `body(region, y, captures, j)` returning the vector stored back.
fn tile_fold(
    passes: i64,
    length: u32,
    body: impl for<'r> FnOnce(
        &mut TypedProgramBuilder<'r>,
        ProgramRegister<'r>,
        &Captures<'r>,
        ProgramRegister<'r>,
    ) -> Result<ProgramRegister<'r>, SolveProgramConstructionError>,
) -> TypedProgram {
    let arithmetic = profile();
    TypedProgram::construct(arithmetic, |builder| {
        let input = SolveStorageClass::Input;
        let read_only = SolveSlotAccess::ReadOnly;
        let y = builder.declare_slot(vector(length), input, read_only, span(0))?;
        let k = builder.declare_slot(integer(), input, read_only, span(1))?;
        let unknown = builder.declare_slot(integer(), input, read_only, span(2))?;
        let y = builder.load(y, span(3))?;
        let k = builder.load(k, span(4))?;
        let unknown = builder.load(unknown, span(5))?;
        let two = int(builder, 2)?;
        builder.fold(
            domain(&[("j", 2, passes)]),
            &[y],
            &[k, two, unknown],
            span(6),
            |region, carried, captures, binders, outputs| {
                let y = region.load(carried[0], span(7))?;
                let captures = Captures {
                    k: region.load(captures[0], span(8))?,
                    two: region.load(captures[1], span(9))?,
                    unknown: region.load(captures[2], span(10))?,
                };
                let j = region.load(binders[0], span(11))?;
                let next = body(region, y, &captures, j)?;
                region.store(outputs[0], next, span(12))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

fn passes(program: &TypedProgram) -> Option<IndependentPasses> {
    let fold = program
        .operations()
        .iter()
        .position(|operation| matches!(operation.operation(), SolveOperation::Fold { .. }))
        .unwrap();
    program.independent_passes(fold)
}

/// `y[tile j] := 2 * y[tile j]` for tiles of `extent` starting every
/// `stride` (a literal, or the captured 2 when `None`).
fn scale_tiles(stride: Option<i64>, extent: u32) -> TypedProgram {
    tile_fold(3, 8, |region, y, captures, j| {
        let stride = match stride {
            Some(stride) => int(region, stride)?,
            None => captures.two,
        };
        let start = tile_start(region, j, stride)?;
        let own = region.project_view(y, &window(start, extent), span(20))?;
        let doubled = region.binary(SolveBinaryOperator::Add, own, own, span(21))?;
        region.update_view(y, doubled, &window(start, extent), span(22))
    })
}

#[test]
fn a_tile_striding_by_at_least_its_extent_is_independent() {
    assert!(passes(&scale_tiles(Some(2), 2)).is_some());
    assert!(passes(&scale_tiles(Some(3), 2)).is_some());
    // Tiles of 3 every 2 share an element with the next pass's tile.
    assert_eq!(passes(&scale_tiles(Some(2), 3)), None);
    assert_eq!(passes(&scale_tiles(Some(1), 2)), None);
}

#[test]
fn a_tile_width_known_from_its_interval_strides_like_a_literal() {
    // The captured width is the constant 2: its interval is that one value.
    assert!(passes(&scale_tiles(None, 2)).is_some());
    // A width from an input could be 1, so the tiles may overlap.
    let unknown = tile_fold(3, 8, |region, y, captures, j| {
        let start = tile_start(region, j, captures.unknown)?;
        let own = region.project_view(y, &window(start, 2), span(20))?;
        region.update_view(y, own, &window(start, 2), span(21))
    });
    assert_eq!(passes(&unknown), None);
}

/// How the trailing pass `j` of a tiled elimination is guarded against the
/// pivot tile `k`.
#[derive(Clone, Copy, Debug)]
enum Guard {
    /// `j >= k + 1`.
    AtLeastNext,
    /// `k + 1 <= j`.
    NextAtMost,
    /// `j > k`, combined as `if j > k then j <= 3 else false`.
    AfterAndBound,
    /// `j >= k`: pass `k` writes the pivot tile.
    AtLeast,
}

/// `if guard then y[tile j] := y[tile j] - y[tile k]`, tiles of 2 every 2,
/// with the pivot tile read `pivot_extent` wide.
fn eliminate_tiles(guard: Guard, pivot_extent: u32) -> TypedProgram {
    use SolveCompareOperator as C;
    tile_fold(3, 8, |region, y, captures, j| {
        let k = captures.k;
        let one = int(region, 1)?;
        let next = region.binary(SolveBinaryOperator::Add, k, one, span(20))?;
        let taken = match guard {
            Guard::AtLeastNext => region.compare(C::GreaterEqual, j, next, span(21))?,
            Guard::NextAtMost => region.compare(C::LessEqual, next, j, span(21))?,
            Guard::AtLeast => region.compare(C::GreaterEqual, j, k, span(21))?,
            Guard::AfterAndBound => {
                let after = region.compare(C::Greater, j, k, span(21))?;
                let three = int(region, 3)?;
                let bound = region.compare(C::LessEqual, j, three, span(22))?;
                let no = region.constant(SolveValue::boolean(false), span(23))?;
                region.select(after, bound, no, span(24))?
            }
        };
        let types = vec![vector(8)];
        let next = region.conditional(
            taken,
            &[y, j, k, captures.two],
            types,
            span(25),
            |arm, inputs, outputs| {
                let y = arm.load(inputs[0], span(26))?;
                let j = arm.load(inputs[1], span(27))?;
                let k = arm.load(inputs[2], span(28))?;
                let two = arm.load(inputs[3], span(29))?;
                let own_start = tile_start(arm, j, two)?;
                let pivot_start = tile_start(arm, k, two)?;
                let own = arm.project_view(y, &window(own_start, 2), span(30))?;
                let pivot = arm.project_view(y, &window(pivot_start, pivot_extent), span(31))?;
                let pivot = if pivot_extent == 2 {
                    pivot
                } else {
                    let first = int(arm, 1)?;
                    arm.project_view(pivot, &window(first, 2), span(32))?
                };
                let next = arm.binary(SolveBinaryOperator::Subtract, own, pivot, span(33))?;
                let next = arm.update_view(y, next, &window(own_start, 2), span(34))?;
                arm.store(outputs[0], next, span(35))
            },
            |arm, inputs, outputs| {
                let y = arm.load(inputs[0], span(36))?;
                arm.store(outputs[0], y, span(37))
            },
        )?;
        Ok(next[0])
    })
}

#[test]
fn a_tile_after_the_pivot_never_writes_the_pivot_tile_every_pass_reads() {
    for guard in [Guard::AtLeastNext, Guard::NextAtMost, Guard::AfterAndBound] {
        assert!(passes(&eliminate_tiles(guard, 2)).is_some(), "{guard:?}");
    }
    assert_eq!(passes(&eliminate_tiles(Guard::AtLeast, 2)), None);
    // A pivot read 3 wide reaches into tile k + 1, which pass k + 1 writes.
    assert_eq!(passes(&eliminate_tiles(Guard::AtLeastNext, 3)), None);
}

/// A fold over `i` in `1..=4` carrying `y` (4 x 4) and capturing the Integer
/// `k`, whose pass runs a nested fold over `j` in `1..=4` that writes
/// `y[row, column] := y[row, column] - y[k, column]` for the `(row, column)`
/// `at(i, j)` picks. With `entered_after_k`, the nested fold runs only while
/// `i > k`.
fn nested(
    entered_after_k: bool,
    at: for<'r> fn(ProgramRegister<'r>, ProgramRegister<'r>) -> [ProgramRegister<'r>; 2],
) -> TypedProgram {
    let arithmetic = profile();
    let matrix = SolveValueType::tensor(SolveScalarType::real(arithmetic), vec![4, 4]).unwrap();
    TypedProgram::construct(arithmetic, |builder| {
        let input = SolveStorageClass::Input;
        let read_only = SolveSlotAccess::ReadOnly;
        let y = builder.declare_slot(matrix.clone(), input, read_only, span(0))?;
        let k = builder.declare_slot(integer(), input, read_only, span(1))?;
        let y = builder.load(y, span(2))?;
        let k = builder.load(k, span(3))?;
        builder.fold(
            domain(&[("i", 1, 4)]),
            &[y],
            &[k],
            span(4),
            |outer, carried, captures, binders, outputs| {
                let y = outer.load(carried[0], span(5))?;
                let k = outer.load(captures[0], span(6))?;
                let i = outer.load(binders[0], span(7))?;
                let after = outer.compare(SolveCompareOperator::Greater, i, k, span(8))?;
                let next = inner_fold(outer, entered_after_k, [y, after, i, k], at)?;
                outer.store(outputs[0], next[0], span(21))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

/// [`nested`]'s inner fold over `j`, carrying `y` and capturing `[after, i,
/// k]`, run while `after` holds when `entered_after_k`.
fn inner_fold<'r>(
    outer: &mut TypedProgramBuilder<'r>,
    entered_after_k: bool,
    [y, after, i, k]: [ProgramRegister<'r>; 4],
    at: for<'a> fn(ProgramRegister<'a>, ProgramRegister<'a>) -> [ProgramRegister<'a>; 2],
) -> Result<Vec<ProgramRegister<'r>>, SolveProgramConstructionError> {
    if !entered_after_k {
        return outer.fold(
            domain(&[("j", 1, 4)]),
            &[y],
            &[after, i, k],
            span(18),
            |inner, carried, captures, binders, outputs| {
                nested_pass(inner, (carried, captures, binders, outputs), at)
            },
        );
    }
    outer.fold_while(
        domain(&[("j", 1, 4)]),
        &[y],
        &[after, i, k],
        span(18),
        |test, _, captures, _, outputs| {
            let after = test.load(captures[0], span(19))?;
            test.store(outputs[0], after, span(20))
        },
        |inner, carried, captures, binders, outputs| {
            nested_pass(inner, (carried, captures, binders, outputs), at)
        },
    )
}

type Slots<'s, 'r> = (
    &'s [ProgramSlot<'r>],
    &'s [ProgramSlot<'r>],
    &'s [ProgramSlot<'r>],
    &'s [ProgramSlot<'r>],
);

/// The pass of [`nested`]'s inner fold.
fn nested_pass<'r>(
    inner: &mut TypedProgramBuilder<'r>,
    (carried, captures, binders, outputs): Slots<'_, 'r>,
    at: for<'a> fn(ProgramRegister<'a>, ProgramRegister<'a>) -> [ProgramRegister<'a>; 2],
) -> Result<(), SolveProgramConstructionError> {
    let y = inner.load(carried[0], span(9))?;
    let i = inner.load(captures[1], span(10))?;
    let k = inner.load(captures[2], span(11))?;
    let j = inner.load(binders[0], span(12))?;
    let [row, column] = at(i, j);
    let own = inner.project_element_dynamic(y, &[row, column], span(13))?;
    let pivot = inner.project_element_dynamic(y, &[k, column], span(14))?;
    let next = inner.binary(SolveBinaryOperator::Subtract, own, pivot, span(15))?;
    let next = inner.update_element(y, next, &[row, column], span(16))?;
    inner.store(outputs[0], next, span(17))
}

fn outer_fold(program: &TypedProgram) -> Option<IndependentPasses> {
    passes(program)
}

#[test]
fn a_nested_loop_entered_only_after_the_pivot_row_is_independent() {
    // Every pass i > k writes row i along j and reads row k.
    let program = nested(true, |i, j| [i, j]);
    assert!(outer_fold(&program).is_some());
    // Without the test, pass k writes row k, which every pass reads.
    assert_eq!(outer_fold(&nested(false, |i, j| [i, j])), None);
    // Writing row j, any pass may write any row.
    assert_eq!(outer_fold(&nested(true, |_, j| [j, j])), None);
}

/// A fold over `i` in `1..=4` writing `y[i] := 2 * y[i]` that runs while
/// `i <= bound`, the bound the constant `Some(n)` or an input.
fn bounded(bound: Option<i64>) -> TypedProgram {
    let arithmetic = profile();
    TypedProgram::construct(arithmetic, |builder| {
        let input = SolveStorageClass::Input;
        let read_only = SolveSlotAccess::ReadOnly;
        let y = builder.declare_slot(vector(4), input, read_only, span(0))?;
        let n = builder.declare_slot(integer(), input, read_only, span(1))?;
        let y = builder.load(y, span(2))?;
        let n = match bound {
            Some(bound) => int(builder, bound)?,
            None => builder.load(n, span(3))?,
        };
        builder.fold_while(
            domain(&[("i", 1, 4)]),
            &[y],
            &[n],
            span(4),
            |test, _, captures, binders, outputs| {
                let n = test.load(captures[0], span(5))?;
                let i = test.load(binders[0], span(6))?;
                let more = test.compare(SolveCompareOperator::LessEqual, i, n, span(7))?;
                test.store(outputs[0], more, span(8))
            },
            |region, carried, _, binders, outputs| {
                let y = region.load(carried[0], span(9))?;
                let i = region.load(binders[0], span(10))?;
                let own = region.project_element_dynamic(y, &[i], span(11))?;
                let doubled = region.binary(SolveBinaryOperator::Add, own, own, span(12))?;
                let next = region.update_element(y, doubled, &[i], span(13))?;
                region.store(outputs[0], next, span(14))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn an_early_exit_its_intervals_decide_is_an_invariant_guard() {
    // i <= 4 holds on every pass of 1..=4, so the test is the same each time.
    assert!(passes(&bounded(Some(4))).is_some());
    // i <= 2 holds for some passes only.
    assert_eq!(passes(&bounded(Some(2))), None);
    assert_eq!(passes(&bounded(None)), None);
}
