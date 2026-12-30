// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Microduck;
model Controls "Operate MicroDuck's head while its legs hold the standing pose"
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  parameter Control neck(id="neck",label="Raise or lower neck",gesture="axis",
    key="KeyW",negativeKey="KeyS");
  parameter Control pitch(id="pitch",label="Look up or down",gesture="axis",
    key="ArrowUp",negativeKey="ArrowDown",alternate="PadRightUp",negativeAlternate="PadRightDown");
  parameter Control yaw(id="turn",label="Look left or right",gesture="axis",positiveLeft=true,
    key="KeyA",negativeKey="KeyD",alternate="PadRightLeft",negativeAlternate="PadRightRight");
  parameter Control tilt(id="roll",label="Tilt head",gesture="axis",
    key="KeyQ",negativeKey="KeyE",positiveLeft=true);
  parameter Control open(id="bill",label="Open bill",gesture="hold",key="KeyB",alternate="PadA");
  parameter Readout charge(outputName="charge",label="Battery",displayUnit="%",factor=100,precision=1);
  parameter Readout movement(outputName="servoSpeed",label="Servo speed",displayUnit="rad/s",precision=2);
  parameter Readout neckAngle(outputName="neckAngle",label="Neck",displayUnit="°",factor=57.295779513);
  parameter Readout vertical(outputName="elevation",label="Pitch",displayUnit="°",factor=57.295779513);
  parameter Readout lateral(outputName="bearing",label="Yaw",displayUnit="°",factor=57.295779513);
  parameter Readout roll(outputName="tilt",label="Roll",displayUnit="°",factor=57.295779513);
  parameter Readout jaw(outputName="opening",label="Bill",displayUnit="°",factor=57.295779513);
  parameter Rumoca.Audio.Emitter servo(clip="modelica://RumPakStd/Resources/Audio/Effects/servo.opus",
    drive="servoSpeed",referenceDistance=.5,maxDistance=8,curve=[0,.7,0;.08,.7,0;.7,.94,.14;4,1.22,.25]);
end Controls;
