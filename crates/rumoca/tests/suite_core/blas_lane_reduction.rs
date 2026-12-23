//! The native BLAS reduction forms each product `A[row, k]*x[k]` where its
//! four lanes or its tail read it. It agrees bit for bit with the earlier
//! form, which reduced a matrix of products built first, for every public
//! entry: `multiply` with an active row prefix, `dot` with a tail,
//! `groupedDot` from positive zero, and `solveLD`, whose tail is not grouped.
//! The inputs span many decades, so a sum in any other order differs, as the
//! sequential sum shows.
use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae};

/// The reduction over a matrix of products, as `BLAS.sumProducts` was, and
/// the public entries that built that matrix.
const PRODUCTS_PATH: &str = r#"
function productSums
  input Real products[:, :];
  input Integer count;
  input Boolean startAtZero;
  input Boolean groupedTail = true;
  input Integer activeRows = size(products, 1);
  output Real sums[size(products, 1)];
protected
  Integer groups = div(count, 4);
  Integer prefix = 4*groups;
  Real lanes[4];
  Real total;
  Real tail;
  Integer offset;
algorithm
  sums := zeros(size(products, 1));
  for row in 1:size(products, 1) loop
    if row > activeRows then
      break;
    end if;
    lanes := zeros(4);
    for group in 1:div(size(products, 2), 4) loop
      if group > groups then
        break;
      end if;
      offset := 4*(group - 1);
      for lane in 1:4 loop
        lanes[lane] := if group == 1 and not startAtZero then products[row, lane]
          else lanes[lane] + products[row, offset + lane];
      end for;
    end for;
    total := (lanes[1] + lanes[3]) + (lanes[2] + lanes[4]);
    if prefix < count then
      tail := if groupedTail then products[row, prefix + 1] else total;
      for column in 1:size(products, 2) loop
        if column > count then
          break;
        end if;
        if column > (if groupedTail then prefix + 1 else prefix) then
          tail := tail + products[row, column];
        end if;
      end for;
      total := if groupedTail then total + tail else tail;
    end if;
    sums[row] := total;
  end for;
end productSums;

function productsMultiply
  input Real A[:, :];
  input Real x[size(A, 2)];
  input Integer activeRows;
  output Real y[size(A, 1)];
protected
  Real products[size(A, 1), size(A, 2)];
algorithm
  products := zeros(size(A, 1), size(A, 2));
  for row in 1:size(A, 1) loop
    if row > activeRows then
      break;
    end if;
    for column in 1:size(A, 2) loop
      products[row, column] := A[row, column]*x[column];
    end for;
  end for;
  y := productSums(products, size(A, 2), false, activeRows = activeRows);
end productsMultiply;

function productsDot
  input Real a[:];
  input Real b[size(a, 1)];
  input Integer count;
  output Real result;
protected
  Real sums[1];
algorithm
  sums := productSums({a .* b}, count, false);
  result := sums[1];
end productsDot;

function productsGroupedDot
  input Real a[:];
  input Real b[size(a, 1)];
  input Integer groups;
  input Boolean startAtZero;
  output Real result;
protected
  Real sums[1];
algorithm
  sums := productSums({a .* b}, 4*groups, startAtZero);
  result := sums[1];
end productsGroupedDot;

function productsSolveLD
  input Real factor[:];
  input Integer columns[size(factor, 1)];
  input Integer rowEnd[:];
  input Real inverseDiagonal[size(rowEnd, 1)];
  input Real rhs[size(rowEnd, 1)];
  output Real x[size(rhs, 1)];
protected
  Integer n = size(rhs, 1);
  Integer first;
  Integer count;
  Integer entry;
  Real products[1, size(rhs, 1)];
  Real totals[1];
  Real value;
algorithm
  x := BLAS.solveUpperUnit(factor, columns, rowEnd, rhs);
  x := x .* inverseDiagonal;
  for row in 1:n loop
    first := if row > 1 then rowEnd[row - 1] + 1 else 1;
    count := rowEnd[row] - first;
    if count == 1 then
      x[row] := x[row] - factor[first]*x[columns[first]];
    elseif count == 2 then
      value := factor[first]*x[columns[first]] + factor[first + 1]*x[columns[first + 1]];
      x[row] := x[row] - value;
    elseif count > 2 then
      products := zeros(1, n);
      for k in 1:n loop
        if k > count then
          break;
        end if;
        entry := first + k - 1;
        products[1, k] := factor[entry]*x[columns[entry]];
      end for;
      totals := productSums(products, count, false, false);
      x[row] := x[row] - totals[1];
    end if;
  end for;
end productsSolveLD;
"#;

/// Five rows of eleven columns (two groups and a tail of three), four of
/// them active, and a full packed lower factor of order seven, whose rows
/// reduce three to six entries.
const PROBE: &str = r#"
model LaneReductionProbe
  constant Integer rowEnd[7] = {div(r*(r + 1), 2) for r in 1:7};
  constant Integer columns[28] =
    {1, 1, 2, 1, 2, 3, 1, 2, 3, 4, 1, 2, 3, 4, 5, 1, 2, 3, 4, 5, 6, 1, 2, 3, 4, 5, 6, 7};
  Real clock(start = 0, fixed = true);
  Real A[5, 11] = {{(10.0^mod(3*i + 5*j, 13) - 6.0)*sin(clock + 0.3*i + 0.7*j)
    for j in 1:11} for i in 1:5};
  Real x[11] = {(10.0^mod(7*j, 11) + 1.0)*cos(2*clock + 0.5*j) for j in 1:11};
  Real factor[28] = {(10.0^mod(5*k, 9) - 3.0)*sin(clock + 0.11*k) for k in 1:28};
  Real inverseDiagonal[7] = {1.0/(1.5 + 0.25*r) for r in 1:7};
  Real rhs[7] = {(10.0^mod(4*r, 7) + 2.0)*cos(clock + 0.9*r) for r in 1:7};
  Real multiplied[5] = BLAS.multiply(A, x, 4);
  Real multipliedFromProducts[5] = productsMultiply(A, x, 4);
  Real sequential[5] = {sum(A[i, j]*x[j] for j in 1:11) for i in 1:5};
  Real dotted[2] = {BLAS.dot(A[1, :], x, 9), BLAS.dot(A[2, :], x)};
  Real dottedFromProducts[2] = {productsDot(A[1, :], x, 9), productsDot(A[2, :], x, 11)};
  Real grouped = BLAS.groupedDot(A[3, :], x, 2, true);
  Real groupedFromProducts = productsGroupedDot(A[3, :], x, 2, true);
  Real solved[7] = BLAS.solveLD(factor, columns, rowEnd, inverseDiagonal, rhs);
  Real solvedFromProducts[7] = productsSolveLD(factor, columns, rowEnd, inverseDiagonal, rhs);
equation
  der(clock) = 1;
end LaneReductionProbe;
"#;

fn source() -> String {
    let blas = include_str!("../../../../modelica/Rumoca/Benchmarks/MuJoCo/Native/BLAS.mo")
        .replace("within Rumoca.Benchmarks.MuJoCo.Native;", "");
    format!("{blas}\n{PRODUCTS_PATH}\n{PROBE}")
}

#[test]
fn lane_reduction_forms_its_products_bit_for_bit_as_a_products_matrix() {
    let compiled = Compiler::new()
        .model("LaneReductionProbe")
        .compile_str(&source(), "LaneReductionProbe.mo")
        .unwrap_or_else(|error| panic!("the probe compiles: {error:?}"));
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 2.0,
            ..Default::default()
        },
    )
    .expect("the probe simulates");
    let column = |name: &str| {
        let index = result.names.iter().position(|n| n == name);
        &result.data[index.unwrap_or_else(|| panic!("{name} in {:?}", result.names))]
    };
    let pairs = (1..=5)
        .map(|i| {
            (
                format!("multiplied[{i}]"),
                format!("multipliedFromProducts[{i}]"),
            )
        })
        .chain((1..=2).map(|i| (format!("dotted[{i}]"), format!("dottedFromProducts[{i}]"))))
        .chain([("grouped".to_owned(), "groupedFromProducts".to_owned())])
        .chain((1..=7).map(|i| (format!("solved[{i}]"), format!("solvedFromProducts[{i}]"))));
    for (fused, products) in pairs {
        for (sample, (a, b)) in column(&fused).iter().zip(column(&products)).enumerate() {
            assert_eq!(
                a.to_bits(),
                b.to_bits(),
                "{fused} = {a:e} and {products} = {b:e} at sample {sample}"
            );
        }
    }
    // The fifth row is past the active prefix, so it stays zero.
    assert!(
        column("multiplied[5]")
            .iter()
            .all(|value| value.to_bits() == 0)
    );
    // The inputs separate summation orders: the sequential sum differs.
    let reordered = (1..=4).any(|i| {
        column(&format!("multiplied[{i}]"))
            .iter()
            .zip(column(&format!("sequential[{i}]")))
            .any(|(a, b)| a.to_bits() != b.to_bits())
    });
    assert!(
        reordered,
        "the lane order and the sequential order agree on every sample"
    );
}
