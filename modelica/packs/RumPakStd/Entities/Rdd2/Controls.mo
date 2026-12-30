within RumPakStd.Entities.Rdd2;
model Controls "Manual RDD2 flight"
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  import Rumoca.GUI.Tachometer;
  parameter Control arm(bank="Flight", id="arm", label="Arm or disarm", activeLabel="Armed (E)", key="KeyE");
  parameter Control forward(bank="Flight", id="forward", label="Forward or back", gesture="axis", key="KeyW", negativeKey="KeyS", requiresInput="arm");
  parameter Control right(bank="Flight", id="right", label="Right or left", gesture="axis", key="KeyD", negativeKey="KeyA", requiresInput="arm");
  parameter Control climb(bank="Flight", id="climb", label="Climb or descend", gesture="axis", key="ArrowUp", negativeKey="ArrowDown", requiresInput="arm");
  parameter Control yaw(bank="Flight", id="yaw", label="Turn left or right", gesture="axis", key="ArrowLeft", negativeKey="ArrowRight",positiveLeft=true, requiresInput="arm");
  parameter Readout motors(outputName="arm", label="");
  parameter Readout height(outputName="height", label="Height", displayUnit="m", precision=1);
  parameter Readout speed(outputName="speed", label="Speed", displayUnit="m/s", precision=1);
  parameter Readout thrust(bank="Flight", outputName="thrust", label="Thrust", displayUnit="N", precision=1);
  parameter Readout battery(outputName="stateOfCharge", label="Battery", factor=100, displayUnit="%", precision=1);
  parameter Readout voltage(bank="Flight", outputName="batteryVoltage", label="Battery voltage", displayUnit="V", precision=1);
  parameter Readout signalStrength(bank="Flight", outputName="baseStationRssi", label="Base station RSSI", displayUnit="dBm", precision=0);
  parameter Readout waterContact(outputName="impactTime", label="", respawnDelay=1);
  parameter Rumoca.Audio.Emitter rotors(clip="modelica://RumPakStd/Resources/Audio/Effects/multirotor.wav",
    drive="thrust",gate="arm",muteAfter="impactTime",referenceDistance=5,maxDistance=94,
    curve=[0,.3,0;1,.33,.12;5,.5,.24;10,.71,.34;19.62,1,.5;40,1.43,.72]);
  parameter Tachometer shaft1(bank="Rotors", outputName="system.bladeAngle[1]", label="Front right", link=1, repeats=2);
  parameter Tachometer shaft2(bank="Rotors", outputName="system.bladeAngle[2]", label="Rear right", link=2, repeats=2);
  parameter Tachometer shaft3(bank="Rotors", outputName="system.bladeAngle[3]", label="Rear left", link=3, repeats=2);
  parameter Tachometer shaft4(bank="Rotors", outputName="system.bladeAngle[4]", label="Front left", link=4, repeats=2);
end Controls;
