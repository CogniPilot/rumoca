//! Deterministic, column-major fixtures shared by every participant.
//! Both coefficient sets use the same pattern and different diagonals.

use serde::Serialize;

#[derive(Clone, Copy, Debug, Serialize, PartialEq, Eq, PartialOrd, Ord)]
#[serde(rename_all = "snake_case")]
pub enum Family {
    DenseLu,
    SparseLu,
    ThinSvd,
}

#[derive(Clone, Copy, Debug, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum Pattern {
    Arrowhead,
    Dense,
    Grid,
    LongRange,
    Pivoted,
    PivotedBand,
    PivotedLongRange,
    RankDeficient,
    Rectangular,
    Scaled,
    Tridiagonal,
}

#[derive(Clone, Copy, Debug, Serialize)]
pub struct Case {
    pub family: Family,
    pub pattern: Pattern,
    pub rows: usize,
    pub columns: usize,
}

pub fn cases() -> Vec<Case> {
    let mut cases = Vec::new();
    let mut square = |family, pattern, sizes: &[usize]| {
        cases.extend(sizes.iter().map(|&n| Case {
            family,
            pattern,
            rows: n,
            columns: n,
        }));
    };
    square(
        Family::DenseLu,
        Pattern::Dense,
        &[1, 2, 4, 8, 16, 32, 64, 128, 256],
    );
    square(Family::DenseLu, Pattern::Pivoted, &[2, 7, 17, 65, 128]);
    square(Family::DenseLu, Pattern::Scaled, &[8, 32, 64]);
    square(
        Family::SparseLu,
        Pattern::Tridiagonal,
        &[7, 64, 513, 2048, 8192],
    );
    square(Family::SparseLu, Pattern::PivotedBand, &[7, 64, 513, 2048]);
    square(Family::SparseLu, Pattern::Arrowhead, &[64, 512, 2048]);
    square(Family::SparseLu, Pattern::Grid, &[64, 256, 1024]);
    square(Family::SparseLu, Pattern::LongRange, &[131, 513, 2048]);
    square(
        Family::SparseLu,
        Pattern::PivotedLongRange,
        &[131, 513, 2048],
    );
    square(Family::ThinSvd, Pattern::Dense, &[2, 4, 8, 16, 32, 64]);
    square(Family::ThinSvd, Pattern::RankDeficient, &[8, 32]);
    for (m, n) in [(8, 3), (32, 8), (96, 24)] {
        for (rows, columns) in [(m, n), (n, m)] {
            for pattern in [Pattern::Rectangular, Pattern::RankDeficient] {
                cases.push(Case {
                    family: Family::ThinSvd,
                    pattern,
                    rows,
                    columns,
                });
            }
        }
    }
    cases
}

pub struct Problem {
    pub case: Case,
    /// Canonical column order. Dense cases include every coordinate.
    pub coordinates: Vec<(usize, usize)>,
    pub samples: [Sample; 2],
    pub cutoff: f64,
}

pub struct Sample {
    pub coefficients: Vec<f64>,
    pub exact: Vec<f64>,
    pub rhs: Vec<f64>,
}

impl Case {
    fn column(self, j: usize) -> Vec<usize> {
        let n = self.rows;
        match self.pattern {
            Pattern::Tridiagonal => (j.saturating_sub(1)..=(j + 1).min(n - 1)).collect(),
            Pattern::PivotedBand => vec![(j + n - 1) % n, j, (j + 1) % n, (j + 2) % n],
            Pattern::Arrowhead if j > 0 => vec![0, j],
            Pattern::Grid => {
                let width = n.isqrt();
                assert_eq!(width * width, n);
                let mut rows = vec![j];
                if j >= width {
                    rows.push(j - width);
                }
                if j + width < n {
                    rows.push(j + width);
                }
                if !j.is_multiple_of(width) {
                    rows.push(j - 1);
                }
                if !(j + 1).is_multiple_of(width) {
                    rows.push(j + 1);
                }
                rows
            }
            Pattern::LongRange => vec![j, (j + 1) % n, (j + 2) % n, (37 * j + 7) % n],
            Pattern::PivotedLongRange => vec![(j + 1) % n, j, (j + n - 1) % n, (37 * j + 7) % n],
            _ => (0..n).collect(),
        }
    }

    pub fn make(self) -> Problem {
        let mut coordinates = Vec::new();
        for j in 0..self.columns {
            let mut rows = self.column(j);
            rows.sort_unstable();
            rows.dedup();
            coordinates.extend(rows.into_iter().map(|i| (i, j)));
        }
        let samples = [0, 1].map(|variant| self.sample(&coordinates, variant));
        let cutoff = f64::EPSILON * self.rows.max(self.columns) as f64 * 16.;
        Problem {
            case: self,
            coordinates,
            samples,
            cutoff,
        }
    }

    fn sample(self, coordinates: &[(usize, usize)], variant: usize) -> Sample {
        let coefficients = coordinates
            .iter()
            .map(|&(i, j)| self.entry(i, j, variant))
            .collect::<Vec<_>>();
        let mut exact = (0..self.columns)
            .map(|j| signed(j, 3, variant))
            .collect::<Vec<_>>();
        if self.family == Family::ThinSvd {
            // x = A^T w lies in the row space. It is the unique minimum-norm
            // solution even for dependent columns and underdetermined systems.
            exact.fill(0.);
            for (&(i, j), &a) in coordinates.iter().zip(&coefficients) {
                exact[j] += a * signed(i, 7, variant);
            }
        }
        let mut rhs = vec![0.; self.rows];
        for (&(i, j), &a) in coordinates.iter().zip(&coefficients) {
            rhs[i] += a * exact[j];
        }
        Sample {
            coefficients,
            exact,
            rhs,
        }
    }

    fn entry(self, i: usize, j: usize, variant: usize) -> f64 {
        let deficient = self.pattern == Pattern::RankDeficient;
        let wide = self.rows < self.columns;
        let i = if deficient && wide && i + 1 == self.rows {
            0
        } else {
            i
        };
        let j = if deficient && !wide && j + 1 == self.columns {
            0
        } else {
            j
        };
        let pivot = if matches!(
            self.pattern,
            Pattern::Pivoted | Pattern::PivotedBand | Pattern::PivotedLongRange
        ) {
            (j + 1) % self.rows
        } else {
            j
        };
        let width = match self.pattern {
            Pattern::Arrowhead if i == 0 => self.columns,
            _ if self.family == Family::SparseLu => 6,
            _ => self.rows.max(self.columns),
        };
        let v = if i == pivot {
            2. + 0.25 * variant as f64
        } else {
            signed(i, j, variant) / width as f64
        };
        if self.pattern == Pattern::Scaled {
            v * 2.0f64.powi((i % 13) as i32 - 6)
        } else {
            v
        }
    }
}

// Values are functions of the indices, independent of case or library order.
fn signed(i: usize, j: usize, variant: usize) -> f64 {
    let seed = (i as u64) << 32 | ((j as u64) << 1) | variant as u64;
    let bits = seed
        .wrapping_mul(6364136223846793005)
        .wrapping_add(1442695040888963407);
    ((bits >> 32) as i32 as f64) / 2147483648.
}
