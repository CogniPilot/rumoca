// SPDX-License-Identifier: Apache-2.0
//! Native policy and run artifacts from one completed simulation output row.

use std::collections::HashMap;
use std::fmt::Write;
use std::fs;
use std::io;
use std::path::Path;

use rumoca_policy_onnx::{encode_actor, parameter_count};

const JOINTS: [&str; 15] = [
    "left_hip_yaw",
    "left_hip_roll",
    "left_hip_pitch",
    "left_knee",
    "left_ankle",
    "neck_pitch",
    "head_pitch",
    "head_yaw",
    "head_roll",
    "jaw",
    "right_hip_yaw",
    "right_hip_roll",
    "right_hip_pitch",
    "right_knee",
    "right_ankle",
];

pub struct TrainingRow {
    output: HashMap<String, String>,
}

impl TrainingRow {
    pub fn read(csv: &str) -> io::Result<Self> {
        let mut reader = csv::Reader::from_reader(csv.as_bytes());
        let header = reader.headers().map_err(io::Error::other)?.clone();
        let mut row = csv::StringRecord::new();
        let mut output = HashMap::new();
        while reader.read_record(&mut row).map_err(io::Error::other)? {
            output = header
                .iter()
                .zip(row.iter())
                .map(|(key, value)| (key.to_owned(), value.to_owned()))
                .collect();
        }
        if output.is_empty() {
            return Err(invalid("Missing simulator output row"));
        }
        Ok(Self { output })
    }

    pub fn real(&self, name: &str) -> io::Result<f64> {
        self.output
            .get(name)
            .and_then(|value| value.parse::<f64>().ok())
            .filter(|value| value.is_finite())
            .ok_or_else(|| invalid(format!("Missing or invalid Modelica output {name}")))
    }

    pub fn whole(&self, name: &str) -> io::Result<usize> {
        let value = self.real(name)?;
        if value < 0.0 || value >= usize::MAX as f64 || value.fract() != 0.0 {
            return Err(invalid(format!("Expected a nonnegative integer in {name}")));
        }
        Ok(value as usize)
    }

    pub fn vector(&self, name: &str, size: usize) -> io::Result<Vec<f64>> {
        (1..=size)
            .map(|i| self.real(&format!("{name}[{i}]")))
            .collect()
    }
}

fn invalid(message: impl Into<String>) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, message.into())
}

pub fn save_policy(output: &Path, result: &TrainingRow) -> io::Result<()> {
    let observations = result.whole("policyShape[1]")?;
    let actions = result.whole("policyShape[2]")?;
    let hidden = result.whole("policyShape[3]")?;
    let scale = result.real("policyActionScale")?;
    let period = result.real("policyControlPeriod")?;
    if actions != JOINTS.len()
        || observations != 9 + 3 * actions
        || hidden == 0
        || scale <= 0.0
        || !(scale as f32).is_finite()
        || period <= 0.0
    {
        return Err(invalid(
            "The exported actor does not match the MicroDuck observation and action contract",
        ));
    }
    let weight_count = parameter_count(observations, actions, hidden)
        .ok_or_else(|| invalid("Policy dimensions overflow the parameter count"))?;
    let weights = result.vector("weights", weight_count)?;
    if weights.iter().any(|&weight| !(weight as f32).is_finite()) {
        return Err(invalid(
            "A policy weight cannot be represented in the inference format",
        ));
    }

    let onnx = encode_actor(observations, actions, hidden, scale as f32, &weights)?;
    fs::write(output.join("policy.onnx"), onnx)?;

    let mut modelica = format!(
        "within;\npackage NativeWalkerPolicy \"Trained MicroDuck policy\"\n  \
         extends Rumoca.ReinforcementLearning.PPO.FrozenPolicy(\n    \
         observationCount={observations}, actionCount={actions}, hiddenCount={hidden},\n    weights={{\n",
    );
    for (i, weight) in weights.iter().enumerate() {
        writeln!(
            modelica,
            "      {weight:.17e}{}",
            if i + 1 == weights.len() { "" } else { "," }
        )
        .unwrap();
    }
    modelica.push_str("    });\nend NativeWalkerPolicy;\n");
    fs::write(output.join("NativeWalkerPolicy.mo"), modelica)?;

    let mut observation_order = [
        "command_forward_m_per_s",
        "command_left_m_per_s",
        "command_yaw_rad_per_s",
        "body_angular_velocity_x_rad_per_s",
        "body_angular_velocity_y_rad_per_s",
        "body_angular_velocity_z_rad_per_s",
        "projected_gravity_x",
        "projected_gravity_y",
        "projected_gravity_z",
    ]
    .map(str::to_owned)
    .to_vec();
    for suffix in [
        "position_relative_to_home_rad",
        "velocity_rad_per_s_times_0_05",
        "previous_action",
    ] {
        observation_order.extend(JOINTS.map(|joint| format!("{joint}_{suffix}")));
    }
    let metadata = serde_json::json!({
        "schema_version": 1,
        "task": "microduck-flat-walking",
        "algorithm": "ppo",
        "model": "policy.onnx",
        "dtype": "float32",
        "control_period_seconds": period,
        "input": {"name": "observation", "shape": ["batch", observations]},
        "output": {"name": "action", "shape": ["batch", actions]},
        "action_units": "normalized position target",
        "mean_action_range": [-scale, scale],
        "actuator_delay_ticks": 1,
        "observation_order": observation_order,
        "action_order": JOINTS,
        "observation_model": "RumPakStd.Entities.Humanoid.Microduck.FlatWalking.observe",
        "actuator_model": "RumPakStd.Entities.Humanoid.Microduck.ArticulatedMechanics.servoEffort"
    });
    fs::write(
        output.join("policy.json"),
        serde_json::to_vec_pretty(&metadata)?,
    )
}
