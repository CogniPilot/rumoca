// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::*;
use clap::Parser;

#[derive(Parser)]
struct Cli {
    #[command(flatten)]
    args: Args,
}

fn arguments() -> Vec<&'static str> {
    vec![
        "test",
        "--study",
        "study",
        "--compiler",
        "rumoca",
        "--output",
        "timing.json",
    ]
}

#[test]
fn timing_requires_nonzero_trials_and_complete_teacher() {
    for (key, value) in [
        ("--build-jobs", "0"),
        ("--repeats", "0"),
        ("--velocity2-physics", "dir"),
        ("--velocity2-learner", "dir"),
    ] {
        let mut args = arguments();
        args.extend([key, value]);
        assert!(Cli::try_parse_from(args).is_err());
    }
}

#[test]
fn benchmark_inventory_covers_both_scales_without_reference_engines() -> Result<()> {
    let temp = tempfile::tempdir()?;
    let groups: BTreeMap<String, BTreeMap<String, String>> = toml::from_str(inputs::INVENTORY)?;
    let counts = |keys: &[&str]| keys.iter().map(|k| groups[*k].len()).sum::<usize>();
    assert_eq!(
        counts(&["ppo-agibot", "ppo-binned", "ppo-agibot-run", "mlp"]),
        60
    );
    assert_eq!(counts(&["ppo-g1-run", "mlp"]), 8);
    assert_eq!(counts(&["ppo-microduck-run", "ppo-binned"]), 11);
    assert_eq!(counts(&["carry", "learner"]), 4);
    assert_eq!(counts(&["microduck"]), 1);
    assert_eq!(counts(&["velocity2-physics", "velocity2-learner"]), 15);
    let mut args = Cli::try_parse_from(arguments())?.args;
    args.study = temp.path().to_path_buf();
    args.robot = vec![Robot::Microduck];
    args.method = vec![Method::NablaPo];
    let stage = temp.path().join("modules/microduck");
    let fixture = temp
        .path()
        .join("examples/benchmarks/microduck_training/first_order");
    fs::create_dir_all(&fixture)?;
    fs::write(fixture.join("BamWalker.mo"), "")?;
    fs::create_dir_all(stage.join("Rumoca"))?;
    assert!(inputs::workloads(temp.path(), &args, temp.path()).is_err());
    fs::create_dir_all(stage.join("target"))?;
    fs::write(stage.join("target/target.toml"), "")?;
    let cases = inputs::workloads(temp.path(), &args, temp.path())?;
    assert_eq!(cases.len(), 2);
    assert!(
        cases
            .values()
            .all(|s| s.len() == 1 && s[0].model == "BamWalker")
    );
    fs::create_dir_all(stage.join("extra/target"))?;
    fs::write(stage.join("extra/target/target.toml"), "")?;
    assert!(inputs::workloads(temp.path(), &args, temp.path()).is_err());
    Ok(())
}

#[test]
fn every_declared_product_must_match_the_reference() -> Result<()> {
    let temp = tempfile::tempdir()?;
    let saved = temp.path().join("stage");
    let target = saved.join("target");
    let result = temp.path().join("0/generated");
    fs::create_dir_all(&target)?;
    fs::create_dir_all(&result)?;
    fs::create_dir_all(saved.join("generated"))?;
    fs::write(
        target.join("target.toml"),
        r#"
[[files]]
path = "{{ model_name }}.cu"
template = "base"
[[files]]
path = "header.cuh"
template = "base"
"#,
    )?;
    fs::write(target.join("base"), "")?;
    fs::write(saved.join("generated/M.cu"), "x")?;
    fs::write(saved.join("generated/header.cuh"), "y")?;
    let stages = [Stage {
        path: saved,
        model: "M".into(),
        source: "M.mo".into(),
        roots: vec![],
    }];
    fs::write(result.join("M.cu"), "x")?;
    assert!(check(&stages, temp.path(), None).is_err());
    fs::write(result.join("header.cuh"), "y")?;
    assert_eq!(check(&stages, temp.path(), None)?[0].sha256.len(), 2);
    fs::write(result.join("header.cuh"), "changed")?;
    assert!(check(&stages, temp.path(), None).is_err());
    Ok(())
}
