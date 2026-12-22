"""Record the pinned BAM actuator boundary and emit a Rumoca parity model."""

import argparse
import csv
import json
import os
from pathlib import Path
from unittest.mock import patch

os.environ["MUJOCO_GL"] = "disable"
os.environ.setdefault("WANDB_MODE", "disabled")

import numpy as np
import torch
from mjlab.scripts import train

from evaluate import FLAT_WALKING
from prepare_walk_probe import modelica


def array(tensor):
    return tensor.detach().cpu().numpy().copy()


def record_cases(env):
    robot = env.scene["robot"]
    (actuator,) = robot.actuators
    bam = actuator._bam_model
    if not (bam.stribeck and bam.load_dependent and bam.directional and bam.quadratic):
        raise ValueError("Expected the pinned directional quadratic BAM m6 model")
    names = (
        "kt", "R", "current_limit", "friction_base", "friction_stribeck", "dtheta_stribeck",
        "alpha", "friction_viscous", "load_friction_external", "load_friction_motor",
        "load_friction_external_stribeck", "load_friction_motor_stribeck",
        "load_friction_external_quad", "load_friction_motor_quad",
    )
    parameters = [array(bam.get_parameters()[name].value) for name in names]
    parameters[3:3] = [
        np.full(len(actuator._target_names), bam.actuator.error_gain),
        np.full(len(actuator._target_names), bam.actuator.max_pwm),
    ]
    fin = actuator.compute
    supply, inputs, expected = [], [], []
    calls = 0

    def capture(command):
        nonlocal calls
        calls += 1
        if calls not in (1, 4, 5, 8):
            return fin(command)
        worlds = slice(0, 4)
        dofs = actuator._dof_ids
        data = actuator._data
        bias = actuator._as_tensor(data.qfrc_bias)
        constraint = actuator._as_tensor(data.qfrc_constraint)
        own_dry_friction = actuator._dof_friction_force(bias.shape[-1])
        external = (-bias + constraint - own_dry_friction)[worlds, :][:, dofs]
        minimum_voltage = torch.full_like(actuator.vin_tensor, actuator.cfg.vin_min)
        firmware_kp = torch.full_like(actuator.vin_tensor, actuator._base_kp)
        supply.append(array(torch.cat((
            actuator.vin_tensor, minimum_voltage, actuator.vin_drop_gain, firmware_kp,
            actuator.kp_scale, actuator.kd_scale, actuator.friction_scale,
        ), dim=1)[worlds]))
        inputs.append(np.stack([
            array((command.position_target - command.pos)[worlds]), array(command.vel[worlds]),
            array(actuator._prev_motor_torque[worlds]),
            array(actuator._as_tensor(data.qfrc_actuator)[worlds, :][:, dofs]), array(external),
        ], axis=1))
        torque = fin(command)
        expected.append(np.stack([
            array(torque[worlds]), array(actuator._mjwarp_model.dof_frictionloss[worlds, :][:, dofs]),
            array(actuator._mjwarp_model.dof_damping[worlds, :][:, dofs]),
        ], axis=1))
        return torque

    actions = torch.linspace(-0.8, 0.8, env.action_manager.total_action_dim, device=env.device)
    with patch.object(actuator, "compute", capture), torch.inference_mode():
        env.step(actions.expand(env.num_envs, -1))
        env.step(-actions.expand(env.num_envs, -1))
    if len(expected) != 4:
        raise RuntimeError("The actuator did not supply the expected four reference snapshots")
    return np.column_stack(parameters), np.concatenate(supply), np.concatenate(inputs), np.concatenate(expected)


def write_probe(output, motors, supplies, inputs, expected):
    cases, joints = expected.shape[0], len(motors)
    motor_records = ",\n    ".join(f"A.Motor({', '.join(map(modelica, row))})" for row in motors)
    supply_records = ",\n    ".join(f"A.Supply({', '.join(map(modelica, row))})" for row in supplies)
    input_names = ("positionError", "velocity", "previousMotor", "previousApplied", "externalLoad")
    field_sources = "\n".join(
        f"  parameter Real {name}[cases,joints] = {modelica(inputs[:, i])};"
        for i, name in enumerate(input_names)
    )
    outputs = ("torque", "dryLimit", "damping")
    output_dir = output.resolve()
    output_dir.mkdir()
    (output_dir / "PollenBamProbe.mo").write_text(f"""model PollenBamProbe
  import A = RumPakStd.Entities.Humanoid.Microduck.BamServos;
  constant Integer cases = {cases};
  constant Integer joints = {joints};
  parameter A.Motor motors[joints] = {{
    {motor_records}}};
  parameter A.Supply supplies[cases] = {{
    {supply_records}}};
{field_sources}
  output Real torque[cases,joints];
  output Real dryLimit[cases,joints];
  output Real damping[cases,joints];
  Real clockState(start=0, fixed=true);
equation
  der(clockState) = 1;
  for i in 1:cases loop
    (torque[i,:],dryLimit[i,:],damping[i,:]) = A.evaluate(motors,supplies[i],
      positionError[i,:],velocity[i,:],previousMotor[i,:],previousApplied[i,:],externalLoad[i,:]);
  end for;
end PollenBamProbe;
""")
    reference = {name: expected[:, i].tolist() for i, name in enumerate(outputs)}
    (output_dir / "reference.json").write_text(json.dumps(reference, indent=2, allow_nan=False) + "\n")


def compare(output, csv_file):
    with csv_file.open() as stream:
        row = next(csv.DictReader(stream))
    reference = json.loads((output / "reference.json").read_text())
    errors = {}
    for name, values in reference.items():
        actual = np.array([
            [float(row[f"{name}[{i},{j}]"]) for j in range(1, len(joints) + 1)]
            for i, joints in enumerate(values, start=1)
        ])
        np.testing.assert_allclose(actual, values, atol=2e-6, rtol=2e-6)
        errors[name] = float(np.max(np.abs(actual - values)))
    (output / "parity.json").write_text(json.dumps(errors, indent=2) + "\n")
    print(json.dumps(errors))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("--compare", type=Path, help="check the first sample of the Rumoca CSV against the reference")
    args = parser.parse_args()
    if args.compare:
        compare(args.output, args.compare)
        return
    config = train.TrainConfig.from_task(FLAT_WALKING)
    config.env.scene.num_envs = 16
    config.env.seed = 42
    env = train.ManagerBasedRlEnv(cfg=config.env, device="cuda:0")
    try:
        env.reset()
        write_probe(args.output, *record_cases(env))
    finally:
        env.close()


if __name__ == "__main__":
    main()
