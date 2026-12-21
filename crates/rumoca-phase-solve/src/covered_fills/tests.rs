use std::num::NonZeroU64;

use rumoca_core::{
    IndexBinderProvenance, SourceId, Span, StructuredIndexBinder, StructuredIndexDomain,
};
use rumoca_ir_solve::{
    ProgramRegister, ProgramSlot, ProgramTensorViewAxis, SolveArithmeticProfile,
    SolveBinaryOperator as Binary, SolveProgramConstructionError as Error, SolvePureCallIdentity,
    SolvePureCallOutput, SolveReductionOperator, SolveScalarType, SolveValue, SolveValueType,
    TypedProgramBuilder,
};

use super::*;

const PROFILE: SolveArithmeticProfile = SolveArithmeticProfile::BINARY64;
const ROWS: u32 = 6;
const COLUMNS: u32 = 4;

/// How the reader reads one product.
#[derive(Clone, Copy, Default)]
enum Shape {
    #[default]
    Element,
    /// Under a branch on the column.
    Guarded,
    /// Through a view of its row.
    RowView,
}

/// One way to build the producer `multiply` and its reader `sum_rows`.
#[derive(Clone, Copy, Default)]
struct Case {
    shape: Shape,
    /// The producer fills Real zeros directly instead of widening Integers.
    real_fill: bool,
    /// The reader's rows are bounded by its second Integer input instead.
    other_bound: bool,
    /// The producer's column fold skips the last column.
    partial_columns: bool,
    /// The producer reads the carried element it replaces.
    reads_carry: bool,
    /// The reader also sums the whole matrix.
    whole_read: bool,
    /// The reader reads the row after its own.
    next_row: bool,
    /// The producer passes one row fewer than the reader reads.
    fewer_rows: bool,
    /// The producer also returns the filled matrix.
    escapes: bool,
}

fn at() -> Span {
    Span::from_offsets(SourceId::from_source_name("covered.mo"), 1, 2)
}

fn domain(upper: u32) -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: IndexBinderProvenance::Generated,
            id: 0,
            display_name: "index".into(),
            lower: 1,
            upper: i64::from(upper),
            step: 1,
        }],
    }
}

fn integer(value: i64) -> SolveValue {
    SolveValue::integer(PROFILE, value).unwrap()
}

/// `binder <= bound` for a fold whose bound is the capture `bound`.
fn row_in_bound<'p>(
    b: &mut TypedProgramBuilder<'p>,
    captures: &[ProgramSlot<'p>],
    bound: usize,
    binders: &[ProgramSlot<'p>],
    out: &[ProgramSlot<'p>],
) -> Result<(), Error> {
    let row = b.load(binders[0], at())?;
    let bound = b.load(captures[bound], at())?;
    let inside = b.compare(Compare::LessEqual, row, bound, at())?;
    b.store(out[0], inside, at())
}

/// `sums[row] = sum(products[row, :])` for `row <= bound`.
fn sum_rows<'p>(
    b: &mut TypedProgramBuilder<'p>,
    inputs: &[ProgramSlot<'p>],
    outputs: &[ProgramSlot<'p>],
    case: Case,
) -> Result<(), Error> {
    let products = b.load(inputs[0], at())?;
    let active = b.load(inputs[1], at())?;
    let other = b.load(inputs[2], at())?;
    let zero = b.constant(SolveValue::real(PROFILE, 0.0), at())?;
    let sums = b.fill(zero, vec![ROWS], at())?;
    let bound = if case.other_bound { other } else { active };
    let sums = b.fold_while(
        domain(ROWS),
        &[sums],
        &[products, bound],
        at(),
        |b, _, captures, binders, out| row_in_bound(b, captures, 1, binders, out),
        |b, carried, captures, binders, out| {
            let sums = b.load(carried[0], at())?;
            let products = b.load(captures[0], at())?;
            let row = b.load(binders[0], at())?;
            let read = if case.next_row {
                let one = b.constant(integer(1), at())?;
                b.binary(Binary::Add, row, one, at())?
            } else {
                row
            };
            let zero = b.constant(SolveValue::real(PROFILE, 0.0), at())?;
            let total = b.fold(
                domain(COLUMNS),
                &[zero],
                &[products, read],
                at(),
                |b, carried, captures, binders, out| {
                    let total = b.load(carried[0], at())?;
                    let products = b.load(captures[0], at())?;
                    let row = b.load(captures[1], at())?;
                    let column = b.load(binders[0], at())?;
                    let entry = read_product(b, products, row, column, case.shape)?;
                    let total = b.binary(Binary::Add, total, entry, at())?;
                    b.store(out[0], total, at())
                },
            )?;
            let sums = b.update_element(sums, total[0], &[row], at())?;
            b.store(out[0], sums, at())
        },
    )?;
    let result = if case.whole_read {
        let all = b.reduce(SolveReductionOperator::Sum, products, at())?;
        b.scale(sums[0], all, at())?
    } else {
        sums[0]
    };
    b.store(outputs[0], result, at())
}

fn read_product<'p>(
    b: &mut TypedProgramBuilder<'p>,
    products: ProgramRegister<'p>,
    row: ProgramRegister<'p>,
    column: ProgramRegister<'p>,
    shape: Shape,
) -> Result<ProgramRegister<'p>, Error> {
    match shape {
        Shape::Element => b.project_element_dynamic(products, &[row, column], at()),
        Shape::RowView => {
            let axes = [
                ProgramTensorViewAxis::Index(row),
                ProgramTensorViewAxis::Span {
                    origin: 0,
                    extent: COLUMNS,
                },
            ];
            let view = b.project_view(products, &axes, at())?;
            b.project_element_dynamic(view, &[column], at())
        }
        Shape::Guarded => {
            let one = b.constant(integer(1), at())?;
            let later = b.compare(Compare::Greater, column, one, at())?;
            let real = SolveValueType::scalar(SolveScalarType::real(PROFILE));
            let read = b.conditional(
                later,
                &[products, row, column],
                vec![real],
                at(),
                |b, captures, out| {
                    let products = b.load(captures[0], at())?;
                    let row = b.load(captures[1], at())?;
                    let column = b.load(captures[2], at())?;
                    let entry = b.project_element_dynamic(products, &[row, column], at())?;
                    b.store(out[0], entry, at())
                },
                |b, _, out| {
                    let zero = b.constant(SolveValue::real(PROFILE, 0.0), at())?;
                    b.store(out[0], zero, at())
                },
            )?;
            Ok(read[0])
        }
    }
}

/// `products[row, column] = a[row, column] * x[column]` for `row <= active`,
/// then the rows' sums.
fn multiply<'p>(
    b: &mut TypedProgramBuilder<'p>,
    inputs: &[ProgramSlot<'p>],
    outputs: &[ProgramSlot<'p>],
    reader: rumoca_ir_solve::SolvePureCallOwnerId,
    case: Case,
) -> Result<(), Error> {
    let a = b.load(inputs[0], at())?;
    let x = b.load(inputs[1], at())?;
    let active = b.load(inputs[2], at())?;
    let start = if case.real_fill {
        let zero = b.constant(SolveValue::real(PROFILE, 0.0), at())?;
        b.fill(zero, vec![ROWS, COLUMNS], at())?
    } else {
        let zero = b.constant(integer(0), at())?;
        let zeros = b.fill(zero, vec![ROWS, COLUMNS], at())?;
        b.convert(Conversion::IntegerToReal, zeros, at())?
    };
    let rows = if case.fewer_rows { ROWS - 1 } else { ROWS };
    let products = b.fold_while(
        domain(rows),
        &[start],
        &[a, x, active],
        at(),
        |b, _, captures, binders, out| row_in_bound(b, captures, 2, binders, out),
        |b, carried, captures, binders, out| {
            let products = b.load(carried[0], at())?;
            let a = b.load(captures[0], at())?;
            let x = b.load(captures[1], at())?;
            let active = b.load(captures[2], at())?;
            let row = b.load(binders[0], at())?;
            let inside = b.compare(Compare::LessEqual, row, active, at())?;
            let columns = if case.partial_columns {
                COLUMNS - 1
            } else {
                COLUMNS
            };
            let products = b.fold_while(
                domain(columns),
                &[products],
                &[a, x, row, inside],
                at(),
                |b, _, captures, _, out| {
                    let inside = b.load(captures[3], at())?;
                    b.store(out[0], inside, at())
                },
                |b, carried, captures, binders, out| {
                    write_product(b, carried, captures, binders, out, case)
                },
            )?;
            b.store(out[0], products[0], at())
        },
    )?;
    let sums = call(b, reader, products[0], active)?;
    b.store(outputs[0], sums, at())?;
    let escaped = if case.escapes { start } else { a };
    b.store(outputs[1], escaped, at())
}

fn write_product<'p>(
    b: &mut TypedProgramBuilder<'p>,
    carried: &[ProgramSlot<'p>],
    captures: &[ProgramSlot<'p>],
    binders: &[ProgramSlot<'p>],
    out: &[ProgramSlot<'p>],
    case: Case,
) -> Result<(), Error> {
    let products = b.load(carried[0], at())?;
    let a = b.load(captures[0], at())?;
    let x = b.load(captures[1], at())?;
    let row = b.load(captures[2], at())?;
    let column = b.load(binders[0], at())?;
    let entry = b.project_element_dynamic(a, &[row, column], at())?;
    let weight = b.project_element_dynamic(x, &[column], at())?;
    let mut value = b.binary(Binary::Multiply, entry, weight, at())?;
    if case.reads_carry {
        let old = b.project_element_dynamic(products, &[row, column], at())?;
        value = b.binary(Binary::Add, value, old, at())?;
    }
    let products = b.update_element(products, value, &[row, column], at())?;
    b.store(out[0], products, at())
}

fn call<'p>(
    b: &mut TypedProgramBuilder<'p>,
    reader: rumoca_ir_solve::SolvePureCallOwnerId,
    products: ProgramRegister<'p>,
    active: ProgramRegister<'p>,
) -> Result<ProgramRegister<'p>, Error> {
    let other = b.constant(integer(i64::from(ROWS)), at())?;
    Ok(b.call(reader, &[products, active, other], at())?[0])
}

fn table(case: Case) -> SolvePureCallTable {
    let real = SolveScalarType::real(PROFILE);
    let index = SolveValueType::scalar(SolveScalarType::integer(PROFILE));
    let matrix = SolveValueType::tensor(real, vec![ROWS, COLUMNS]).unwrap();
    let vector = SolveValueType::tensor(real, vec![COLUMNS]).unwrap();
    let sums = SolveValueType::tensor(real, vec![ROWS]).unwrap();
    let identity = |id| SolvePureCallIdentity::issued(NonZeroU64::new(id).unwrap());
    SolvePureCallTable::construct(PROFILE, |table| {
        let reader = table.add_owner(
            identity(1),
            vec![matrix.clone(), index.clone(), index.clone()],
            vec![SolvePureCallOutput::result(sums.clone())],
            at(),
            |b, inputs, outputs| sum_rows(b, inputs, outputs, case),
        )?;
        table.add_owner(
            identity(2),
            vec![matrix.clone(), vector, index],
            vec![
                SolvePureCallOutput::result(sums),
                SolvePureCallOutput::result(matrix),
            ],
            at(),
            |b, inputs, outputs| multiply(b, inputs, outputs, reader, case),
        )?;
        Ok(())
    })
    .unwrap()
}

/// The producer's operations the plan omits.
fn omitted(case: Case) -> Vec<&'static str> {
    let table = table(case);
    let plans = PreparedCoveredFills::for_table(&table);
    let body = table.owners()[1].body();
    let names = (0..body.operations().len())
        .filter(|&index| plans.covers(body, index))
        .map(|index| match body.operations()[index].operation() {
            Op::Fill { .. } => "fill",
            Op::Convert { .. } => "convert",
            _ => "other",
        })
        .collect();
    let bound = plans.for_body(body, false);
    assert!(
        (0..body.operations().len())
            .all(|index| bound.covers(body, index) == plans.covers(body, index)),
        "a specialized body is proved from the same callee facts"
    );
    let directional = plans.for_body(body, true);
    assert!(
        (0..body.operations().len()).all(|index| !directional.covers(body, index)),
        "a directional body's calls enter directional callees"
    );
    let reader = table.owners()[0].body();
    assert!(
        (0..reader.operations().len()).all(|index| !plans.covers(reader, index)),
        "the reader's own fill of its sums is read by its row update"
    );
    names
}

#[test]
fn a_fill_every_read_finds_overwritten_is_omitted() {
    assert_eq!(omitted(Case::default()), ["fill", "convert"]);
    assert_eq!(
        omitted(Case {
            real_fill: true,
            ..Case::default()
        }),
        ["fill"]
    );
    for shape in [Shape::Guarded, Shape::RowView] {
        assert_eq!(
            omitted(Case {
                shape,
                ..Case::default()
            }),
            ["fill", "convert"]
        );
        assert!(
            omitted(Case {
                shape,
                next_row: true,
                ..Case::default()
            })
            .is_empty()
        );
    }
}

#[test]
fn a_fill_some_read_can_observe_is_kept() {
    let kept = [
        Case {
            other_bound: true,
            ..Case::default()
        },
        Case {
            partial_columns: true,
            ..Case::default()
        },
        Case {
            reads_carry: true,
            ..Case::default()
        },
        Case {
            whole_read: true,
            ..Case::default()
        },
        Case {
            next_row: true,
            ..Case::default()
        },
        Case {
            escapes: true,
            ..Case::default()
        },
        Case {
            fewer_rows: true,
            ..Case::default()
        },
    ];
    for case in kept {
        assert!(omitted(case).is_empty());
    }
}

#[test]
fn a_reader_reads_a_row_prefix_only_through_its_own_row() {
    let reads = |case| {
        let table = table(case);
        row_prefix_reads(table.owners()[0].body())
    };
    let prefix = Some(RowPrefix {
        bound: 1,
        rows: i64::from(ROWS),
    });
    assert_eq!(reads(Case::default()), [prefix, None, None]);
    let other = Some(RowPrefix {
        bound: 2,
        rows: i64::from(ROWS),
    });
    assert_eq!(
        reads(Case {
            other_bound: true,
            ..Case::default()
        }),
        [other, None, None]
    );
    for case in [
        Case {
            whole_read: true,
            ..Case::default()
        },
        Case {
            next_row: true,
            ..Case::default()
        },
    ] {
        assert_eq!(reads(case), [None, None, None]);
    }
}
