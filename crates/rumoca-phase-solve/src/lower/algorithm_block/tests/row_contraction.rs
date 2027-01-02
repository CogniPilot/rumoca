use super::*;
use rumoca_eval_solve::{TypedValue, eval_algorithm_method};
use rumoca_ir_galec::ast::RowContraction;
use rumoca_ir_solve::{SolveOperation, SolveRowContraction, SolveValueKind, TypedProgram};

const ALGORITHM: &str = r#"
block Product
    input Real A[2, 3];
    input Real B[3, 4];
    output Real P[2, 4];
protected
    constant Real period;
public
    function InitializeConstants
    protected
    algorithm
        block.period := 1.0e-2;
    end InitializeConstants;
    function InitializeTunableParameters
    protected
    algorithm
    end InitializeTunableParameters;
    function InitializeDependentParameters
    protected
    algorithm
    end InitializeDependentParameters;
    function InitializeInputs
    protected
    algorithm
        block.A := {{0.0, 0.0, 0.0}, {0.0, 0.0, 0.0}};
        block.B := {{0.0, 0.0, 0.0, 0.0}, {0.0, 0.0, 0.0, 0.0}, {0.0, 0.0, 0.0, 0.0}};
    end InitializeInputs;
    function InitializeStatesAndOutputs
    protected
    algorithm
        block.P := {{0.0, 0.0, 0.0, 0.0}, {0.0, 0.0, 0.0, 0.0}};
    end InitializeStatesAndOutputs;
    function DoStep
    protected
        Real work[4];
        Real left[2, 3];
        Real right[3, 4];
    algorithm
        left := block.A;
        right := block.B;
        work := {0.0, 0.0, 0.0, 0.0};
        for i in 1:2 loop
            for j in 1:4 loop
                work[j] := 0.0;
                for k in 1:3 loop
                    work[j] := work[j] + (left[i, k] * right[k, j]);
                end for;
            end for;
            for j in 1:4 loop
                block.P[i, j] := work[j];
            end for;
        end for;
    end DoStep;
end Product;
"#;

fn parsed() -> Block {
    rumoca_phase_parse_galec::parse(ALGORITHM, "product.alg")
        .expect("valid plain Algorithm Code")
        .block()
        .clone()
}

fn row_loop(block: &mut Block) -> &mut Box<ForLoop> {
    let Statement::For(rows) = &mut block.do_step.statements[3].node else {
        panic!("row loop")
    };
    let Statement::For(columns) = &mut rows.body[0].node else {
        panic!("column loop")
    };
    columns
}

fn annotate(block: &mut Block) {
    let columns = row_loop(block);
    let Statement::For(terms) = &mut columns.body[1].node else {
        panic!("reduction")
    };
    let Statement::Assignment {
        value: Expression::Binary { rhs, .. },
        ..
    } = &mut terms.body[0].node
    else {
        panic!("accumulation")
    };
    let Expression::Paren(product) = rhs.as_ref() else {
        panic!("parsed product parentheses")
    };
    *rhs = product.clone();
    let Expression::Binary {
        lhs: coefficient,
        rhs: source,
        ..
    } = rhs.as_ref()
    else {
        panic!("product")
    };
    let Expression::Ref(Reference::Local(source)) = source.as_ref() else {
        panic!("right matrix")
    };
    let witness = RowContraction::new(
        Name::ident("work"),
        4,
        terms.iterator.clone().unwrap(),
        3,
        coefficient.as_ref().clone(),
        source.clone(),
    );
    **columns = columns.as_ref().clone().with_row_contraction(witness);
}

fn find_row(program: &TypedProgram) -> Option<&SolveRowContraction> {
    program.operations().iter().find_map(|operation| {
        operation
            .row_contraction()
            .or_else(|| match operation.operation() {
                SolveOperation::Fold { transition, .. } => find_row(transition.body()),
                _ => None,
            })
    })
}

fn lower(block: Block) -> RefinedAlgorithmBlock {
    let package =
        AlgorithmCodePackage::construct(block, vec![None; 4], "period").expect("checked package");
    lower_algorithm_block(&package, binary32()).expect("checked Solve block")
}

fn tensor(values: &[f32], shape: Vec<u32>) -> TypedValue {
    TypedValue::construct(
        SolveValueType::tensor(SolveScalarType::real(binary32()), shape).unwrap(),
        values
            .iter()
            .map(|v| SolveValueKind::Real32(v.to_bits()))
            .collect(),
    )
    .unwrap()
}

fn startup(
    block: &SolveAlgorithmBlock,
    left: &[f32; 6],
    right: &[f32; 12],
) -> Vec<Option<TypedValue>> {
    let mut slots = vec![None; block.slots().len()];
    slots[0] = Some(tensor(left, vec![2, 3]));
    slots[1] = Some(tensor(right, vec![3, 4]));
    eval_algorithm_method(block, SolveBlockMethodKind::InitializeConstants, &mut slots).unwrap();
    eval_algorithm_method(
        block,
        SolveBlockMethodKind::InitializeStatesAndOutputs,
        &mut slots,
    )
    .unwrap();
    slots
}

fn step(
    block: &SolveAlgorithmBlock,
    left: &[f32; 6],
    right: &[f32; 12],
) -> Vec<Option<TypedValue>> {
    let mut slots = startup(block, left, right);
    eval_algorithm_method(block, SolveBlockMethodKind::DoStep, &mut slots).unwrap();
    slots
}

#[test]
fn only_the_source_attestation_retains_the_checked_row() {
    let plain = parsed();
    let mut attested = plain.clone();
    annotate(&mut attested);
    let ordinary = lower(plain);
    let refined = lower(attested);
    assert!(find_row(ordinary.do_step().program()).is_none());
    let row = find_row(refined.do_step().program()).expect("checked row");
    assert_eq!((row.columns(), row.terms()), (4, 3));
    assert_ne!(row.left(), row.right());
    let cases = [
        ([16777216.0, 1.0, -16777216.0, 1.0, 2.0, 3.0], [1.0; 12]),
        ([-0.0; 6], [1.0; 12]),
        ([f32::INFINITY; 6], [0.0; 12]),
    ];
    for (a, b) in cases {
        assert_eq!(step(&refined, &a, &b), step(&ordinary, &a, &b));
    }
}

#[test]
fn a_stale_witness_on_a_changed_seed_uses_the_fold() {
    let mut block = parsed();
    annotate(&mut block);
    let Statement::Assignment { value, .. } = &mut row_loop(&mut block).body[0].node else {
        panic!("seed")
    };
    *value = Expression::Real(-0.0);
    let changed = lower(block);
    assert!(find_row(changed.do_step().program()).is_none());
    let result = step(&changed, &[-0.0; 6], &[1.0; 12]);
    assert_eq!(result[2], Some(tensor(&[-0.0; 8], vec![2, 4])));
}

#[test]
fn retaining_the_row_preserves_a_faulting_operand_access() {
    let mut plain = parsed();
    let Statement::For(rows) = &mut plain.do_step.statements[3].node else {
        panic!("row loop")
    };
    rows.stop = Expression::Integer(3);
    rows.body.truncate(1);
    let mut attested = plain.clone();
    annotate(&mut attested);
    let ordinary = lower(plain);
    let refined = lower(attested);
    assert!(find_row(refined.do_step().program()).is_some());
    let mut ordinary_slots = startup(&ordinary, &[1.0; 6], &[1.0; 12]);
    let mut refined_slots = ordinary_slots.clone();
    let ordinary_fault =
        eval_algorithm_method(&ordinary, SolveBlockMethodKind::DoStep, &mut ordinary_slots)
            .unwrap_err();
    let refined_fault =
        eval_algorithm_method(&refined, SolveBlockMethodKind::DoStep, &mut refined_slots)
            .unwrap_err();
    assert_eq!(ordinary_fault.to_string(), refined_fault.to_string());
    assert_eq!(ordinary_slots, refined_slots);
}
