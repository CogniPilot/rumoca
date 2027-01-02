// SPDX-License-Identifier: Apache-2.0
//! Conditional arithmetic evidence only for the static sharing graph of DoStep.
//! For every Real input cell finite with |x| <= 2^k, each node has magnitude
//! at most 2^e. Induct on the checked edges. Exact addition and subtraction
//! need one bit above the larger bound, multiplication adds exponents. The
//! endpoints are representable, so monotonic nearest-even rounding cannot
//! escape this interval. This excludes NaN, infinity, invalid operations and
//! overflow under Solve arithmetic. Gradual underflow and inexact results
//! remain possible. No claim about other methods, generated code, or whether
//! callers establish the premise. No guard or status write uses this evidence.

use super::*;
use std::fmt::Write;

fn limit(format: SolveRealFormat) -> u16 {
    match format {
        SolveRealFormat::Binary32 => 127,
        SolveRealFormat::Binary64 => 1023,
    }
}

fn propose(graph: &Graph, format: SolveRealFormat, input: u16) -> Option<Vec<u16>> {
    let mut bounds: Vec<u16> = Vec::new();
    for &(node, _) in &graph.nodes {
        let e = match node {
            Node::Input(..) => input,
            Node::Literal(bits) => {
                let x = format.issue(f64::from_bits(bits)).ok()?.abs();
                // Round up to a power of two, with 1 as a conservative floor.
                let bits = x.to_bits();
                let whole = u16::try_from(bits >> 52).ok()?;
                let fraction = u16::from(bits & ((1 << 52) - 1) != 0);
                (whole + fraction).saturating_sub(1023)
            }
            Node::Add(a, b) | Node::Sub(a, b) => {
                bounds.get(a)?.max(bounds.get(b)?).checked_add(1)?
            }
            Node::Mul(a, b) => bounds.get(a)?.checked_add(*bounds.get(b)?)?,
        };
        if e > limit(format) {
            return None;
        }
        bounds.push(e);
    }
    Some(bounds)
}

// Private, scoped acceptance. No receipt is part of serialized Solve IR.
struct Checked<'a> {
    graph: &'a Graph,
    exponents: &'a [u16],
    format: SolveRealFormat,
    input: u16,
}

fn check<'a>(
    graph: &'a Graph,
    format: SolveRealFormat,
    input: u16,
    exponents: &'a [u16],
) -> Option<Checked<'a>> {
    if input > limit(format)
        || graph.nodes.len() != exponents.len()
        || exponents.is_empty()
        || exponents.len() > NODE_LIMIT
    {
        return None;
    }
    for (i, (&(node, _), &e)) in graph.nodes.iter().zip(exponents).enumerate() {
        if e > limit(format) {
            return None;
        }
        let prior = exponents.get(..i)?;
        let valid = match node {
            Node::Input(..) => e == input,
            Node::Literal(bits) => {
                let x = format.issue(f64::from_bits(bits)).ok()?.abs();
                // Check the actual rounded literal against adjacent exact
                // binary64 powers, independently of the producer's bit scan.
                let upper = f64::from_bits((1023 + u64::from(e)) << 52);
                x.is_finite() && x <= upper && (e == 0 || x > upper * 0.5)
            }
            Node::Add(a, b) | Node::Sub(a, b) => {
                let (x, y) = (*prior.get(a)?, *prior.get(b)?);
                e > x && e > y && (e - 1 == x || e - 1 == y)
            }
            Node::Mul(a, b) => e.checked_sub(*prior.get(a)?)? == *prior.get(b)?,
        };
        if !valid {
            return None;
        }
    }
    Some(Checked {
        graph,
        exponents,
        format,
        input,
    })
}

impl Checked<'_> {
    fn record(&self, block: &RefinedAlgorithmBlock) -> Option<String> {
        let width = match self.format {
            SolveRealFormat::Binary32 => 32,
            SolveRealFormat::Binary64 => 64,
        };
        let mut text = format!(
            "rumoca.finite-step.v1 {width} {} {} {}\n",
            self.input,
            block.logical_program().digest().ok()?,
            block.digest().ok()?
        );
        for (&(node, span), e) in self.graph.nodes.iter().zip(self.exponents) {
            write!(text, "{} {} ", span.start.0, span.end.0).ok()?;
            match node {
                Node::Input(slot, cell) => writeln!(text, "input {slot} {cell} {e}"),
                Node::Literal(bits) => writeln!(text, "literal {bits:016x} {e}"),
                Node::Add(a, b) => writeln!(text, "add {a} {b} {e}"),
                Node::Sub(a, b) => writeln!(text, "sub {a} {b} {e}"),
                Node::Mul(a, b) => writeln!(text, "mul {a} {b} {e}"),
            }
            .ok()?;
        }
        Some(text)
    }
}

impl RefinedAlgorithmBlock {
    fn finite_graph(&self) -> Option<Graph> {
        self.fusion.as_ref()?;
        let block = self.source.block();
        let scope = block_scope(&self.source, self.arithmetic()).ok()?;
        let mut methods = Vec::new();
        for kind in SolveBlockMethodKind::ALL {
            let body = block.method(source_method(kind));
            let method = method_scope(&scope, Method::Interface(kind), body).ok()?;
            methods.push((method, body));
        }
        sharing_graph(block, &methods)
    }

    /// Conditional finiteness of the static DoStep arithmetic graph. The
    /// caller must establish that every input is finite with |x| <= 2^k.
    /// No evidence for unknown k, other schedules, or unproved ranges.
    /// The first line gives version, Real width, k, logical and deployed
    /// Solve digests. Following lines give source byte offsets, operation,
    /// operands and inclusive bound exponent in zero-based node order.
    /// Literals are source binary64 bits in hex, rounded in the target
    /// format. Input coordinates are zero-based slot and row-major offset.
    #[must_use]
    pub fn finite_step_certificate(&self, k: Option<u16>) -> Option<String> {
        let input = k?;
        let graph = self.finite_graph()?;
        let format = self.arithmetic().real_format();
        let bounds = propose(&graph, format, input)?;
        check(&graph, format, input, &bounds)?.record(self)
    }

    /// Recheck a report against this refinement and an independently
    /// supplied premise. Returns the checked report only on exact replay.
    #[must_use]
    pub fn replay_finite_step_certificate(&self, k: Option<u16>, report: &str) -> Option<String> {
        let input = k?;
        if report.len() > 32768 {
            return None;
        }
        let graph = self.finite_graph()?;
        let mut bounds = Vec::new();
        for line in report.lines().skip(1) {
            if bounds.len() >= graph.nodes.len() {
                return None;
            }
            bounds.push(line.rsplit_once(' ')?.1.parse::<u16>().ok()?);
        }
        let checked = check(&graph, self.arithmetic().real_format(), input, &bounds)?;
        let expected = checked.record(self)?;
        (expected == report).then_some(expected)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use SolveRealFormat::{Binary32, Binary64};

    fn graph(nodes: &[Node]) -> Graph {
        Graph {
            nodes: nodes.iter().map(|&n| (n, Span::DUMMY)).collect(),
            ..Graph::default()
        }
    }

    #[test]
    fn finite_rounding_and_dyadic_boundaries() {
        let g = graph(&[
            Node::Input(0, 0),
            Node::Literal((1.0_f64 + f64::EPSILON).to_bits()),
            Node::Literal(1), // least positive binary64 subnormal
            Node::Add(0, 1),
            Node::Sub(3, 2),
            Node::Mul(4, 0),
        ]);
        for (format, k, literal) in [(Binary32, 62, 0), (Binary64, 510, 1)] {
            let expected = [k, literal, 0, k + 1, k + 2, 2 * k + 2];
            assert_eq!(propose(&g, format, k).unwrap(), expected);
            assert!(check(&g, format, k, &expected).is_some());
            for i in 0..expected.len() {
                let mut bad = expected;
                bad[i] ^= 1;
                assert!(check(&g, format, k, &bad).is_none());
            }
            assert!(propose(&g, format, k + 1).is_none());
            assert!(
                check(
                    &g,
                    format,
                    k + 1,
                    &[k + 1, literal, 0, k + 2, k + 3, 2 * k + 4]
                )
                .is_none()
            );
        }
    }

    #[test]
    fn invalid_literals_and_edges_are_not_evidence() {
        for node in [
            Node::Literal(f64::NAN.to_bits()),
            Node::Literal(f64::INFINITY.to_bits()),
            Node::Literal(f64::MAX.to_bits()),
            Node::Mul(0, 0),
            Node::Add(1, 0),
        ] {
            let g = graph(&[node]);
            for format in [Binary32, Binary64] {
                assert!(propose(&g, format, 0).is_none());
                assert!(check(&g, format, 0, &[0]).is_none());
            }
        }
    }
}
