// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.HerringGull;
model Controls
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  parameter Control flap(id="effort",bank="Flight",label="Flap or glide",gesture="axis",key="KeyW",negativeKey="KeyS",inhibitedBy="patrol");
  parameter Control pitch(id="climb",bank="Flight",label="Climb or descend",gesture="axis",key="ArrowUp",negativeKey="ArrowDown",inhibitedBy="patrol");
  parameter Control roll(id="bank",bank="Flight",label="Bank",gesture="axis",key="KeyA",negativeKey="KeyD",positiveLeft=true,alternate="ArrowLeft",negativeAlternate="ArrowRight",inhibitedBy="patrol");
  parameter Control soaring(id="glide",bank="Flight",label="Glide only",activeLabel="Gliding",key="KeyG");
  parameter Control autoFly(id="patrol",bank="Flight",label="Patrol",activeLabel="Patrol",key="KeyP");
  parameter Readout altitude(outputName="height",label="Height",displayUnit="m",precision=1);
  parameter Readout airspeed(outputName="speed",label="Airspeed",displayUnit="m/s",precision=1);
  parameter Readout vertical(outputName="climbRate",label="Climb",bank="Flight",displayUnit="m/s",precision=1);
  parameter Readout watts(outputName="power",label="Effort",bank="Flight",displayUnit="W");
  parameter Readout angle(outputName="roll",label="Bank",bank="Flight",factor=57.295779513,displayUnit="°");
  parameter Readout wet(outputName="immersion",label="Immersion",bank="Flight",displayUnit="%",factor=100);
  parameter Readout portShoulder(outputName="system.portShoulder",label="Port shoulder",bank="Wings",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout portWrist(outputName="system.portWrist",label="Port wrist",bank="Wings",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout starboardShoulder(outputName="system.starboardShoulder",label="Starboard shoulder",bank="Wings",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout starboardWrist(outputName="system.starboardWrist",label="Starboard wrist",bank="Wings",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout shoulderSweep(outputName="system.shoulderSweep",label="Shoulder sweep",bank="Wings",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout wristSweep(outputName="system.wristSweep",label="Wrist sweep",bank="Wings",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout incidence(outputName="system.incidence",label="Differential incidence",bank="Wings",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout tailPitch(outputName="system.tailPitch",label="Tail incidence",bank="Tail",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout tailCant(outputName="system.tailCant",label="Tail cant",bank="Tail",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout tailSpread(outputName="system.tailSpread",label="Fan opening",bank="Tail",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout neckLift(outputName="system.neckLift",label="Neck elevation",bank="Head",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout headPitch(outputName="system.headPitch",label="Head pitch",bank="Head",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout headRoll(outputName="system.headRoll",label="Head roll",bank="Head",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout toeTuck(outputName="system.toeTuck",label="Toe tuck",bank="Feet",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout portFold(outputName="system.portFold",label="Port web fold",bank="Feet",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout starboardFold(outputName="system.starboardFold",label="Starboard web fold",bank="Feet",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout portHip(outputName="system.portHip",label="Port hip",bank="Feet",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout starboardHip(outputName="system.starboardHip",label="Starboard hip",bank="Feet",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout portAnkle(outputName="system.portAnkle",label="Port ankle",bank="Feet",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout starboardAnkle(outputName="system.starboardAnkle",label="Starboard ankle",bank="Feet",factor=57.295779513,displayUnit="°",precision=1);
  parameter Rumoca.Audio.Emitter airflow(clip="modelica://RumPakStd/Resources/Audio/Effects/mild-wind.opus",
    drive="speed",referenceDistance=2.4,maxDistance=21,curve=[0,.65,0;4,.75,.08;12,1,.23;19,1.22,.44]);
  parameter Rumoca.Audio.Emitter splash(clip="modelica://RumPakStd/Resources/Audio/Effects/hull-lapping.opus",
    drive="immersion",referenceDistance=2,maxDistance=14,curve=[0,1,0;.25,1.28,.22;1,1.38,.35]);
end Controls;
