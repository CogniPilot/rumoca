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
  parameter Rumoca.Audio.Emitter airflow(clip="modelica://RumPakStd/Resources/Audio/Effects/mild-wind.opus",
    drive="speed",referenceDistance=2.4,maxDistance=21,curve=[0,.65,0;4,.75,.08;12,1,.23;19,1.22,.44]);
  parameter Rumoca.Audio.Emitter splash(clip="modelica://RumPakStd/Resources/Audio/Effects/hull-lapping.opus",
    drive="immersion",referenceDistance=2,maxDistance=14,curve=[0,1,0;.25,1.28,.22;1,1.38,.35]);
end Controls;
