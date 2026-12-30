// SPDX-License-Identifier: Apache-2.0
within RumPakStd;
model TrainingTasks "Walking and box carrying tasks for Rumoca Lab"
  constant Rumoca.ReinforcementLearning.TrainingTask ppo(
    id="walker-ppo", kind="microduck-ppo",
    entity="RumPakStd.Entities.Microduck.Robot", name="MicroDuck",
    world="Flat ground", title="Walking", method="PPO", engine="Rumoca CUDA",
    description="14-motor flat walker. Track 0.25 m/s with the Modelica PPO actor and critic.",
    steps=8, dt=0.02, rewardScale=0.12);

  constant Rumoca.ReinforcementLearning.TrainingTask pollen(
    id="pollen", kind="pollen-ppo", reference=true,
    entity="RumPakStd.Entities.Microduck.Robot", name="MicroDuck",
    world="Flat ground", title="Walking", method="PPO", engine="Pollen · MuJoCo Warp",
    description="Official Pollen comparison. Track velocity and head pose with 15 motors.",
    steps=24, dt=0.02);

  constant Rumoca.ReinforcementLearning.TrainingTask walker(
    id="walker", kind="microduck-bam",
    entity="RumPakStd.Entities.Microduck.Robot", name="MicroDuck",
    world="Flat ground", title="Walking", method="∇PO", engine="Rumoca CUDA",
    description="Experimental 14-motor task. Track 0.25 m/s straight ahead for five seconds.",
    steps=8, dt=0.02, rewardScale=0.12);

  record BoxCarry "Shared level-ground carry task"
    extends Rumoca.ReinforcementLearning.TrainingTask(
      kind="carry", world="Moving Company", title="Box carry", method="∇PO", engine="Rumoca CUDA",
      description="Carry a 2 kg box on level ground. Track the reference motion through pickup and delivery.",
      steps=64, dt=0.02, rewardScale=0.14);
  end BoxCarry;

  constant BoxCarry g1(
    id="g1-carry", entity="RumPakStd.Entities.UnitreeG1.Plant", name="Unitree G1");
  constant BoxCarry agibot(
    id="agibot-carry", entity="RumPakStd.Entities.AgibotA3Ultra.Plant", name="AgiBot A3 Ultra");
end TrainingTasks;
