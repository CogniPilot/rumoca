within RumPakStd.Entities.Piccard;
model Controls "Pilot and monitor the survey submarine"
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  extends RumPakStd.GUI.SubmergedAudio;
  parameter Rumoca.Audio.Emitter drives(clip="modelica://RumPakStd/Resources/Audio/Effects/thruster.opus",
    drive="thrusterRPM",referenceDistance=4,maxDistance=44,
    curve=[0,.36,0;300,.4,.06;900,.6,.14;2100,.86,.26;4500,1.32,.43]);
  parameter Control forward(id="surge",label="Ahead or astern",bank="Pilot",gesture="axis",key="KeyW",negativeKey="KeyS",inhibitedBy="route");
  parameter Control left(id="sway",label="Port or starboard",bank="Pilot",gesture="axis",key="KeyA",negativeKey="KeyD",positiveLeft=true,inhibitedBy="route");
  parameter Control yaw(id="turn",label="Turn",bank="Pilot",gesture="axis",key="ArrowLeft",negativeKey="ArrowRight",positiveLeft=true,inhibitedBy="route");
  parameter Control lift(id="climb",label="Ascend or dive",bank="Pilot",gesture="axis",key="ArrowUp",negativeKey="ArrowDown",inhibitedBy="route");
  parameter Rumoca.GUI.Selector mode(id="mode",label="Control mode",bank="Pilot",key="KeyM",options={"Position hold","Auto level","Body rates","Assisted translation"});
  parameter Control route(id="route",label="Follow survey",activeLabel="Survey route",key="KeyP",bank="Pilot");
  parameter Control roll(id="bank",label="Bank",bank="Attitude",gesture="axis",key="KeyQ",negativeKey="KeyE");
  parameter Control pitch(id="pitch",label="Pitch",bank="Attitude",gesture="axis",key="KeyI",negativeKey="KeyK");
  parameter Control trim(id="trimManual",label="Manual ballast",activeLabel="Manual ballast",key="KeyB",bank="Ballast");
  parameter Control fill(id="fillLevel",label="Tank fill",bank="Ballast",gesture="ramp",key="KeyF",negativeKey="KeyR",neutral=.5,gain=.25);
  parameter Readout clearance(outputName="heightAboveTerrain",label="Bed clearance",displayUnit="m",precision=1,bank="Attitude");
  parameter Readout depth(outputName="depth",label="Depth",displayUnit="m",precision=1);
  parameter Readout speed(outputName="speed",label="Speed",displayUnit="m/s",precision=2);
  parameter Readout charge(outputName="charge",label="Battery",displayUnit="%",factor=100);
  parameter Readout rise(outputName="climbRate",label="Vertical speed",displayUnit="m/s",precision=2,bank="Pilot");
  parameter Readout gauge(outputName="pressure",label="Pressure",displayUnit="kPa",factor=.001,precision=1,bank="Pilot");
  parameter Readout volts(outputName="voltage",label="Voltage",displayUnit="V",precision=1,bank="Ballast");
  parameter Readout amps(outputName="currentDraw",label="Current",displayUnit="A",precision=1,bank="Ballast");
  parameter Readout motors(outputName="thrusterRPM",label="Thrusters",displayUnit="rpm",bank="Pilot");
  parameter Readout hit(outputName="contact",label="Contact",displayUnit="N",hideWhenZero=true);
  parameter Control lamps(id="lights",bank="Pilot",label="Survey lights",neutral=1,key="KeyZ");
  parameter Readout light(outputName="surveyPower",label="");
end Controls;
