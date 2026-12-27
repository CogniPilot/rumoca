//! Native Akima interpolation shared by table reads and nominal state selection.

use super::{
    ExternalTableData, TableLookupResult, TableRuntimeError, lookup_external_table,
    selected_table_column, table_col_index, table_row_value, table_row_x,
};

/// Local polynomial in ascending powers of `x - origin`.
#[derive(Clone, Copy)]
pub struct Interval {
    pub origin: f64,
    pub coefficients: [f64; 4],
}

impl Interval {
    fn slope(self, v: f64) -> f64 {
        let [_, c2, c1, c0] = self.coefficients;
        (3.0 * c0 * v + 2.0 * c1) * v + c2
    }

    fn evaluate(self, x: f64, preserve_slope: bool) -> TableLookupResult {
        let [y, c2, c1, c0] = self.coefficients;
        let v = x - self.origin;
        TableLookupResult {
            value: y + ((c0 * v + c1) * v + c2) * v,
            slope: if preserve_slope { self.slope(v) } else { 0.0 },
            curvature: if preserve_slope {
                6.0 * c0 * v + 2.0 * c1
            } else {
                0.0
            },
        }
    }

    fn tangent(origin: f64, y: f64, slope: f64) -> Self {
        Self {
            origin,
            coefficients: [y, slope, 0.0, 0.0],
        }
    }
}

/// A snapshot of one column with linear extrapolation at both ends.
/// Interior knots belong to the interval on their right. The last knot
/// belongs to the last cubic rather than the right extension.
pub struct Column {
    xs: Vec<f64>,
    ys: Vec<f64>,
    slopes: Vec<f64>,
}

impl Column {
    /// Only tables whose complete domain can be represented by these
    /// polynomials can be projected into a pure arithmetic program.
    pub fn snapshot(table_id: f64, column: f64, tables: &[ExternalTableData]) -> Option<Self> {
        let table = lookup_external_table(table_id, tables).ok()?;
        if table.smoothness != 2 || table.extrapolation != 2 || table.data.len() < 3 {
            return None;
        }
        let index = table_col_index(table, column).ok()?;
        let data_col =
            selected_table_column(&table.columns, table.id, index, table.data.first()?.len())
                .ok()?;
        let column = Self::read(table, data_col).ok()?;
        if column
            .xs
            .windows(2)
            .any(|pair| pair[1] - pair[0] <= f64::EPSILON)
            || !column.xs.iter().chain(&column.ys).all(|x| x.is_finite())
            || !column
                .intervals()
                .chain([column.left(), column.right()])
                .all(|interval| interval.coefficients.iter().all(|c| c.is_finite()))
        {
            return None;
        }
        Some(column)
    }

    fn read(table: &ExternalTableData, output_col: usize) -> Result<Self, TableRuntimeError> {
        let n = table.data.len();
        let mut xs = Vec::with_capacity(n);
        let mut ys = Vec::with_capacity(n);
        for row in 0..n {
            xs.push(table_row_x(table, row)?);
            ys.push(table_row_value(table, row, output_col)?);
        }
        let slopes = akima_knot_slopes(&xs, &ys);
        Ok(Self { xs, ys, slopes })
    }

    fn segment(&self, i: usize) -> Interval {
        let (c0, c1, c2) = akima_interval_coeffs(&self.xs, &self.ys, &self.slopes, i);
        Interval {
            origin: self.xs[i],
            coefficients: [self.ys[i], c2, c1, c0],
        }
    }

    pub fn intervals(&self) -> impl Iterator<Item = Interval> + '_ {
        (0..self.xs.len() - 1).map(|i| self.segment(i))
    }

    pub fn left(&self) -> Interval {
        Interval::tangent(self.xs[0], self.ys[0], self.slopes[0])
    }

    pub fn right(&self) -> Interval {
        let i = self.xs.len() - 1;
        let last = self.segment(i - 1);
        // Preserve the standard library's evaluation order at the last knot.
        let slope = last.slope(self.xs[i] - last.origin);
        Interval::tangent(self.xs[i], self.ys[i], slope)
    }
}

/// Evaluate a 1D table with `ContinuousDerivative` smoothness (the Akima cubic
/// Hermite spline), bit-matching ModelicaStandardTables.c `akimaSpline1DInit`
/// together with `CombiTable1D_getValue`/`getDerValue`.
///
/// The knot derivatives are Akima slopes computed from the surrounding secant
/// slopes. Two synthetic secants are fabricated beyond each end (extrapolating
/// the boundary secants with `3*d[2]-2*d[3]`, `2*d[2]-d[3]` on the left and the
/// mirror pair on the right) so the first and last knot derivatives are
/// defined. When the two secant differences around a knot both vanish, the
/// slope is their unweighted average, matching the exact divide-by-zero guard
/// in the C runtime. Inside an interval the value is the cubic Hermite
/// polynomial of the two knot values and the two Akima knot slopes, and the
/// returned slope is that cubic's analytic derivative so the solver Jacobian
/// stays consistent with the value.
///
/// Out-of-range abscissae follow the same rules as the C runtime: under
/// `LastTwoPoints` the boundary tangent is continued (a line through the
/// boundary knot with the Akima boundary slope), and under a holding mode the
/// boundary knot value is held with a zero slope.
pub(super) fn evaluate(
    table: &ExternalTableData,
    output_col: usize,
    x: f64,
    segment: usize,
    out_of_range: bool,
    preserve_slope: bool,
) -> Result<TableLookupResult, TableRuntimeError> {
    let column = Column::read(table, output_col)?;
    if out_of_range && preserve_slope {
        let tangent = if x < column.xs[0] {
            column.left()
        } else {
            column.right()
        };
        let [y, slope, ..] = tangent.coefficients;
        return Ok(TableLookupResult {
            value: y + slope * (x - tangent.origin),
            curvature: 0.0,
            slope,
        });
    }
    Ok(column.segment(segment).evaluate(x, preserve_slope))
}

/// The Akima first-order derivative at every knot of one table column.
///
/// Mirrors the divided-difference array of `akimaSpline1DInit`: the interior
/// entries hold the interval secant slopes and four fabricated entries
/// extrapolate them past each boundary, so the weighted Akima average is
/// defined at the first and last knots.
fn akima_knot_slopes(xs: &[f64], ys: &[f64]) -> Vec<f64> {
    let n = xs.len();
    // The caller guarantees at least three knots, so every fabricated boundary
    // secant references a genuine interior secant.
    let mut d = vec![0.0_f64; n + 3];
    for i in 0..n - 1 {
        d[i + 2] = (ys[i + 1] - ys[i]) / (xs[i + 1] - xs[i]);
    }
    d[0] = 3.0 * d[2] - 2.0 * d[3];
    d[1] = 2.0 * d[2] - d[3];
    d[n + 1] = 2.0 * d[n] - d[n - 1];
    d[n + 2] = 3.0 * d[n] - 2.0 * d[n - 1];

    let mut slopes = Vec::with_capacity(n);
    for j in 0..n {
        let right = (d[j + 3] - d[j + 2]).abs();
        let left = (d[j + 1] - d[j]).abs();
        let denom = right + left;
        let slope = if denom > 0.0 {
            let a = left / denom;
            (1.0 - a) * d[j + 1] + a * d[j + 2]
        } else {
            0.5 * d[j + 1] + 0.5 * d[j + 2]
        };
        slopes.push(slope);
    }
    slopes
}

/// The cubic Hermite coefficients `(c0, c1, c2)` of the interval starting at
/// knot `i`, expressed in the local coordinate `v = x - xs[i]` so that
/// `value = ys[i] + ((c0*v + c1)*v + c2)*v`. This reproduces the coefficient
/// arithmetic of `akimaSpline1DInit` exactly.
fn akima_interval_coeffs(xs: &[f64], ys: &[f64], slopes: &[f64], i: usize) -> (f64, f64, f64) {
    let dx = xs[i + 1] - xs[i];
    let secant = (ys[i + 1] - ys[i]) / dx;
    let c2 = slopes[i];
    let c2_next = slopes[i + 1];
    let c1 = (3.0 * secant - 2.0 * c2 - c2_next) / dx;
    let c0 = (c2 + c2_next - 2.0 * secant) / (dx * dx);
    (c0, c1, c2)
}
