// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.UnitreeG1;
model Controls "G1 walking commands and committed contact telemetry"
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  parameter Control walk(id="stride", label="Forward / back", gesture="axis",
    key="KeyW", negativeKey="KeyS", alternate="PadLeftUp", negativeAlternate="PadLeftDown");
  parameter Control steer(id="turn", label="Turn left / right", gesture="axis", positiveLeft=true,
    key="KeyA", negativeKey="KeyD", alternate="PadLeftLeft", negativeAlternate="PadLeftRight");
  parameter Control fast(id="brisk", label="Walk faster", gesture="hold", key="ShiftLeft", alternate="PadA");
  parameter Control lower(id="crouch", label="Crouch", gesture="hold", key="KeyC", alternate="PadB");
  parameter Readout motion(outputName="speed", label="Speed", displayUnit="m/s", precision=2);
  parameter Readout traveled(outputName="distance", label="Distance", displayUnit="m", precision=1);
  parameter Readout footfalls(outputName="steps", label="Steps");
  parameter Readout height(outputName="pelvisHeight", label="Hip height", displayUnit="m", precision=2);
  parameter Readout stopped(outputName="blocked", label="Obstacle", annunciator=true, hideWhenZero=true);
  parameter Rumoca.Audio.Emitter footstep(clip="modelica://RumPakStd/Resources/Audio/Effects/robot-step.wav",
    drive="steps", mode="once", referenceDistance=1.5, maxDistance=15, curve=[0, 1, 0.30]);
end Controls;
