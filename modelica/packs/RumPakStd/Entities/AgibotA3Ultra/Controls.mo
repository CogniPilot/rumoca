// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.AgibotA3Ultra;
model Controls "Planar velocity commands and measured foot contacts"
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  parameter Control walk(id="stride", label="Forward / back", gesture="axis",
    key="KeyW", negativeKey="KeyS", alternate="PadLeftUp", negativeAlternate="PadLeftDown");
  parameter Control steer(id="turn", label="Turn left / right", gesture="axis", positiveLeft=true,
    key="KeyA", negativeKey="KeyD", alternate="PadLeftLeft", negativeAlternate="PadLeftRight");
  parameter Control fast(id="brisk", label="Walk faster", gesture="hold", key="ShiftLeft", alternate="PadA");
  parameter Readout motion(outputName="speed", label="Speed", displayUnit="m/s", precision=2);
  parameter Readout traveled(outputName="distance", label="Distance", displayUnit="m", precision=1);
  parameter Readout footfalls(outputName="steps", label="Steps");
  parameter Readout stopped(outputName="blocked", label="Obstacle", annunciator=true, hideWhenZero=true);
  parameter Rumoca.Audio.Emitter footstep(clip="modelica://RumPakStd/Resources/Audio/Effects/robot-step.wav",
    drive="steps", mode="once", referenceDistance=1.5, maxDistance=16, curve=[0, 0.88, 0.36]);
end Controls;
