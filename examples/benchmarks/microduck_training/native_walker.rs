// SPDX-License-Identifier: Apache-2.0
//! Headless launcher for the native Modelica flat-walking trainer.

mod policy_artifacts;

use std::env;
use std::fs;
use std::path::Path;
use std::process::Command;
use std::time::Instant;

use policy_artifacts::{TrainingRow, save_policy};

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let args: Vec<String> = env::args().skip(1).collect();
    if let [command, input, output] = args.as_slice()
        && command == "export"
    {
        let csv = fs::read_to_string(input)?;
        let row = TrainingRow::read(&csv)?;
        let directory = Path::new(output);
        fs::create_dir(directory)?;
        save_policy(directory, &row)?;
        println!("Policy {}", directory.join("policy.onnx").display());
        return Ok(());
    }
    if !(3..=8).contains(&args.len()) {
        return Err(
            "usage: native_walker RUMOCA MSL OUTPUT [WORLDS [ROLLOUT_STEPS [UPDATES [EPOCHS [SEED]]]]]\n       native_walker export TRAINING_CSV OUTPUT"
                .into(),
        );
    }
    let mut settings = [2_u32, 8, 2, 2, 42];
    for (setting, value) in settings.iter_mut().zip(&args[3..]) {
        *setting = value.parse()?;
    }
    let [worlds, rollout_steps, updates, epochs, seed] = settings;
    if worlds == 0
        || rollout_steps < 2
        || updates == 0
        || epochs == 0
        || !(1..2_147_483_647).contains(&seed)
    {
        return Err("expected positive worlds, updates and epochs, at least two rollout steps, and a valid seed".into());
    }

    let compiler = fs::canonicalize(&args[0])?;
    let msl = fs::canonicalize(&args[1])?;
    let root = env::current_dir()?;
    let library = root.join("modelica");
    let benchmark = root.join("examples/benchmarks/microduck_training");
    if !benchmark.join("NativeWalker.mo").is_file() {
        return Err("run this launcher from the Rumoca repository root".into());
    }

    let output = Path::new(&args[2]);
    fs::create_dir(output)?;
    let output = output.canonicalize()?;
    let source = output.join("NativeWalkerRun.mo");
    fs::write(
        &source,
        format!(
            "model NativeWalkerRun\n  extends NativeWalker.Train(seed={seed}, worlds={worlds}, \
             rolloutSteps={rollout_steps}, updates={updates}, epochs={epochs});\nend NativeWalkerRun;\n"
        ),
    )?;

    let trace = output.join("training.csv");
    let started = Instant::now();
    let status = Command::new(compiler)
        .arg("--cache-dir")
        .arg(output.join("compiler-cache"))
        .arg("sim")
        .arg(source)
        .args(["--model", "NativeWalkerRun"])
        .arg("--source-root")
        .arg(library)
        .arg("--source-root")
        .arg(benchmark)
        .arg("--source-root")
        .arg(msl)
        .args(["--t-end", "0", "--output"])
        .arg(&trace)
        .env(
            "RAYON_NUM_THREADS",
            env::var("RAYON_NUM_THREADS").unwrap_or_else(|_| "2".into()),
        )
        .status()?;
    if !status.success() || !trace.is_file() {
        return Err(format!("Rumoca did not produce training outputs ({status})").into());
    }
    let elapsed = started.elapsed().as_secs_f64();
    let csv = fs::read_to_string(&trace)?;
    let row = TrainingRow::read(&csv)?;
    let transitions = row.whole("completedTransitions")?;
    let failures = row.whole("contactSolveFailures")?;
    let rewards = row.vector("meanReward", updates as usize)?;
    let losses = row.vector("meanLoss", updates as usize)?;
    save_policy(&output, &row)?;
    fs::write(
        output.join("run.json"),
        serde_json::to_vec_pretty(&serde_json::json!({
            "task": "native-flat-walker",
            "worlds": worlds,
            "rollout_steps": rollout_steps,
            "updates": updates,
            "epochs": epochs,
            "seed": seed,
            "control_transitions": transitions,
            "contact_solve_failures": failures,
            "mean_reward_by_update": rewards,
            "mean_loss_by_update": losses,
            "compile_and_train_wall_seconds": elapsed
        }))?,
    )?;
    println!("Policy {}", output.join("policy.onnx").display());
    Ok(())
}
