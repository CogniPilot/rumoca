// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.AgibotA3Ultra;
model Controls "Planar velocity commands and measured foot contacts"
  extends RumPakStd.GUI.Walking;
  parameter Rumoca.Audio.Emitter footstep(clip="modelica://RumPakStd/Resources/Audio/Effects/robot-step.opus",
    drive="steps", mode="once", referenceDistance=1.5, maxDistance=16, curve=[0, 0.88, 0.36]);
end Controls;
