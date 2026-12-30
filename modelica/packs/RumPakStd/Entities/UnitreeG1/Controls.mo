// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.UnitreeG1;
model Controls "G1 walking commands and committed contact telemetry"
  extends RumPakStd.GUI.Walking;
  parameter Rumoca.GUI.Control lower(id="crouch",bank="Walking",label="Crouch",gesture="hold",key="KeyC",alternate="PadB");
  parameter Rumoca.GUI.Readout height(outputName="pelvisHeight",label="Hip height",displayUnit="m",precision=2);
  parameter Rumoca.Audio.Emitter footstep(clip="modelica://RumPakStd/Resources/Audio/Effects/robot-step.opus",
    drive="steps", mode="once", referenceDistance=1.5, maxDistance=15, curve=[0, 1, 0.30]);
end Controls;
