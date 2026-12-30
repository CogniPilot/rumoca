//! Native binary64 storage, arithmetic and validation. The portable shader
//! supplies stream timings in bytes regardless of scalar width.
use rumoca_lab::timing::probes::{Dispatch, reference};
use std::sync::OnceLock;

pub(super) fn cases() -> &'static [Dispatch] {
    static CASES: OnceLock<Vec<Dispatch>> = OnceLock::new();
    CASES.get_or_init(|| {
        let mut jobs = Vec::new();
        for case in rumoca_lab::timing::probes::cases() {
            // Vulkan's GLSL extended Sin and Exp instructions do not admit
            // double operands. Never report a widened single-precision result.
            if !case.entry.starts_with("point_")
                || matches!(case.row.kind.as_str(), "stream" | "sin" | "exp")
            {
                continue;
            }
            let mut job = case.clone();
            job.row.precision = 64;
            job.row.bytes = job.outputs as usize * 8;
            if job.row.kind == "add" {
                let mut chain = job.clone();
                chain.entry = "identify";
                chain.row.kind = "compute".into();
                chain.settings[4] = 0.5f32.to_bits();
                chain.settings[5] = 0.25f32.to_bits();
                jobs.push(chain);
            }
            jobs.push(job);
        }
        jobs
    })
}

pub(super) fn constants(case: &Dispatch) -> [f64; 4] {
    std::array::from_fn(|i| f64::from(f32::from_bits(case.settings[i + 4])))
}

fn value(index: usize, chain: bool) -> f64 {
    let i = index & 255;
    let x = i as f64 / 256.;
    if i == 0 || chain {
        x
    } else {
        // Exercise bits beyond a binary32 significand without moving a
        // reference value across any of the branch boundaries.
        x + 1. / 68_719_476_736.
    }
}

pub(super) fn input(case: &Dispatch) -> Vec<u8> {
    let chain = case.row.kind == "compute";
    (0..case.outputs as usize)
        .flat_map(|i| value(i, chain).to_le_bytes())
        .collect()
}

fn expected(case: &Dispatch) -> Option<[f64; 256]> {
    let [a, b, _, _] = constants(case);
    if case.row.kind == "compute" {
        return Some(reference(case.row.iterations)?.map(|x| f64::from(f32::from_le_bytes(x))));
    }
    let mut table = [0.; 256];
    for (i, expected) in table.iter_mut().enumerate() {
        let x = value(i, false);
        *expected = match case.row.kind.as_str() {
            "min" => x.min(0.5),
            "max" => x.max(0.5),
            "abs" => x.abs(),
            "compare" => f64::from(x < 0.5),
            "select" => {
                if x < 0.5 {
                    a
                } else {
                    b
                }
            }
            "not" => f64::from(x == 0.),
            "guarded_integer_equal" => {
                if x < 0.5 {
                    f64::from((x * 5.) as i32 == 1)
                } else {
                    b
                }
            }
            "add" => x + b,
            "multiply" => x * a,
            "divide" => x / a,
            "sqrt" => x.sqrt(),
            "fma" => x.mul_add(a, b),
            _ => return None,
        };
    }
    Some(table)
}

pub(super) fn validate(case: &Dispatch, bytes: &[u8]) -> Option<f64> {
    if bytes.len() != case.row.bytes {
        return None;
    }
    let table = expected(case)?;
    let mut error = 0f64;
    for (i, word) in bytes.as_chunks::<8>().0.iter().enumerate() {
        let y = f64::from_le_bytes(*word);
        if !y.is_finite() {
            return None;
        }
        error = error.max((y - table[i & 255]).abs());
    }
    (error <= 8. * f64::EPSILON).then_some(error)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn native_shapes_keep_scalar_solve_operations_and_single_step_chains() {
        for case in cases() {
            assert_eq!(case.row.precision, 64);
            assert_eq!(case.row.bytes, case.outputs as usize * 8);
            assert_eq!(case.row.iterations, 1);
            assert!(expected(case).is_some());
        }
        for kind in [
            "compute",
            "compare",
            "guarded_integer_equal",
            "select",
            "not",
        ] {
            let mut shapes = cases().iter().filter(|case| case.row.kind == kind);
            assert_eq!(shapes.next().unwrap().outputs, 1);
            assert!(shapes.any(|case| case.outputs >= 4096));
        }
    }

    #[test]
    fn widened_binary32_is_rejected_by_the_native_probe() {
        let row = cases()
            .iter()
            .find(|c| c.row.kind == "multiply" && c.outputs == 256)
            .unwrap();
        let values = expected(row).unwrap();
        assert_eq!(
            validate(row, values.map(f64::to_le_bytes).as_flattened()),
            Some(0.)
        );
        let rounded = values.map(|x| f64::from(x as f32).to_le_bytes());
        assert!(validate(row, rounded.as_flattened()).is_none());
        assert!(validate(row, &[]).is_none());
    }
}
