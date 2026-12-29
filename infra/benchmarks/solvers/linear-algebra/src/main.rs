//! Single-threaded comparisons of the production numerical workspaces.

mod dense;
mod measure;
mod problems;
mod report;
mod sparse;
mod svd;
#[cfg(test)]
mod tests;

use measure::{Runner, compare, runner};
use problems::{Family, Problem, cases};
use std::num::{NonZeroU32, NonZeroUsize};
use std::path::PathBuf;

// Faer's x86 kernels can leave the upper halves of vector registers
// live. Avoid penalizing subsequent scalar operations in any participant.
fn clear_registers() {
    #[cfg(target_arch = "x86_64")]
    if let Some(avx) = faer::traits::pulp::core_arch::x86::Avx::try_new() {
        avx._mm256_zeroupper();
    }
}

fn participants(p: &Problem) -> Vec<Runner<'_>> {
    match p.case.family {
        Family::DenseLu => vec![
            runner::<dense::Rumoca>(p),
            runner::<dense::Faer>(p),
            runner::<dense::Nalgebra>(p),
        ],
        Family::SparseLu => vec![runner::<sparse::Rumoca>(p), runner::<sparse::Faer>(p)],
        Family::ThinSvd => vec![
            runner::<svd::Rumoca>(p),
            runner::<svd::Faer>(p),
            runner::<svd::Nalgebra>(p),
        ],
    }
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let mut args = std::env::args().skip(1);
    let output = PathBuf::from(args.next().ok_or("missing report directory")?);
    let rounds = args
        .next()
        .ok_or("missing rounds")?
        .parse::<NonZeroUsize>()?
        .get();
    let repeats = args
        .next()
        .map(|s| s.parse::<NonZeroU32>())
        .transpose()?
        .map(NonZeroU32::get);
    if args.next().is_some() {
        return Err("unexpected argument".into());
    }
    let mut results = Vec::new();
    for case in cases() {
        eprintln!("Checking {case:?}");
        let p = case.make();
        results.extend(compare(&p, &mut participants(&p), rounds, repeats));
    }
    report::write(&output, rounds, repeats, &results)?;
    Ok(())
}
