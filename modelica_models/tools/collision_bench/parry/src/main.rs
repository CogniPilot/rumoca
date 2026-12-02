use parry3d_f64::math::{Pose, Vector};
use parry3d_f64::query::contact;
use parry3d_f64::shape::{Ball, Cuboid, Shape};
use std::env;
use std::hint::black_box;
use std::io::{self, BufRead, Write};
use std::time::Instant;

enum Target {
    Sphere(Ball),
    Box(Cuboid),
}

struct Case {
    sphere_pose: Pose,
    sphere: Ball,
    target_pose: Pose,
    target: Target,
}

impl Case {
    fn parse(row: &str) -> Result<Self, String> {
        let mut fields = row.split_whitespace();
        let kind = fields.next().ok_or("missing shape pair")?;
        let count = match kind {
            "sphere_sphere" => 8,
            "sphere_box" => 10,
            _ => return Err(format!("unknown shape pair {kind}")),
        };
        let values: Vec<f64> = fields
            .map(|s| s.parse().map_err(|_| format!("invalid number {s}")))
            .collect::<Result<_, _>>()?;
        if values.len() != count || !values.iter().all(|v| v.is_finite()) {
            return Err(format!("expected {count} finite numbers for {kind}"));
        }
        if values[3] < 0.0 || values[7..].iter().any(|v| *v < 0.0) {
            return Err("negative radius or half extent".into());
        }
        let target = match kind {
            "sphere_sphere" => Target::Sphere(Ball::new(values[7])),
            _ => Target::Box(Cuboid::new(Vector::new(values[7], values[8], values[9]))),
        };
        Ok(Self {
            sphere_pose: Pose::translation(values[0], values[1], values[2]),
            sphere: Ball::new(values[3]),
            target_pose: Pose::translation(values[4], values[5], values[6]),
            target,
        })
    }

    fn gap(&self) -> f64 {
        let shape: &dyn Shape = match &self.target {
            Target::Sphere(s) => s,
            Target::Box(b) => b,
        };
        // Request separated witnesses too, using the same single-contact query
        // for every case. Parry reports a negative distance inside contact.
        contact(
            &self.sphere_pose,
            &self.sphere,
            &self.target_pose,
            shape,
            f64::INFINITY,
        )
        .expect("Parry supports these two shape pairs")
        .expect("unlimited prediction includes all fixture cases")
        .dist
    }
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let mut args = env::args().skip(1);
    let repetitions: usize = args.next().as_deref().unwrap_or("1").parse()?;
    if repetitions == 0 || args.next().is_some() {
        return Err("usage: parry-collision-bench [positive-repetitions]".into());
    }
    let mut cases = Vec::new();
    for (i, row) in io::stdin().lock().lines().enumerate() {
        let row = row?;
        if !row.trim().is_empty() {
            cases.push(Case::parse(&row).map_err(|err| format!("line {}: {err}", i + 1))?);
        }
    }
    if cases.is_empty() {
        return Err("empty fixture".into());
    }
    let queries = repetitions
        .checked_mul(cases.len())
        .ok_or("query count overflow")?;
    let answers: Vec<_> = cases.iter().map(Case::gap).collect();
    if !answers.iter().all(|gap| gap.is_finite()) {
        return Err("non-finite Parry gap".into());
    }

    let mut checksum = 0.0;
    let start = Instant::now();
    for _ in 0..repetitions {
        for case in &cases {
            checksum += black_box(case).gap();
        }
    }
    black_box(checksum);
    let ns_per_query = start.elapsed().as_secs_f64() * 1e9 / queries as f64;

    let mut stdout = io::BufWriter::new(io::stdout().lock());
    for gap in answers {
        writeln!(stdout, "{gap:.17e}")?;
    }
    stdout.flush()?;
    eprintln!("queries={queries} ns_per_query={ns_per_query:.3} checksum={checksum:.17e}");
    Ok(())
}
