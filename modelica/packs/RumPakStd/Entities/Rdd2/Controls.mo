within RumPakStd.Entities.Rdd2;
model Controls "Manual RDD2 flight"
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  import Rumoca.GUI.Tachometer;
  parameter Control arm(bank="Flight", id="arm", label="Arm or disarm", activeLabel="Armed",
    key="Shift+KeyC", alternate="PadStart");
  parameter Rumoca.GUI.Selector mode(bank="Flight", id="flightMode", label="Flight mode",
    key="KeyZ", alternate="PadUp", negativeAlternate="PadDown",
    options={"Position hold","Auto level","Acro"}, optional=true, showInTelemetry=true);
  parameter Rumoca.GUI.Transmitter acro(selector="flightMode", detent=2,
    axes={"yaw","climb","right","forward"}, labels={"Yaw / throttle","Roll / pitch"},
    positive={"KeyA","KeyW","ArrowRight","ArrowUp"},
    negative={"KeyD","KeyS","ArrowLeft","ArrowDown"});
  parameter Control cruise(bank="Flight", id="cruise", label="Fast flight and climb / descent (hold 3 s)", gesture="hold",
    key="ShiftLeft", alternate="ShiftRight", requiresInput="arm", optional=true);
  parameter Control forward(bank="Flight", id="forward", label="Forward or back / pitch", gesture="axis", shiftBoost=false, keyGain=0.5,
    key="KeyW", negativeKey="KeyS", alternate="PadRightUp", negativeAlternate="PadRightDown", requiresInput="arm");
  parameter Control right(bank="Flight", id="right", label="Strafe / roll", gesture="axis", shiftBoost=false, keyGain=0.5,
    key="KeyE", negativeKey="KeyQ", alternate="PadRightRight", negativeAlternate="PadRightLeft", requiresInput="arm");
  parameter Control climb(bank="Flight", id="climb", label="Climb or descend / throttle", gesture="axis", shiftBoost=false, keyGain=0.5,
    key="KeyR", negativeKey="KeyF", alternate="PadLeftUp", negativeAlternate="PadLeftDown", requiresInput="arm");
  parameter Control yaw(bank="Flight", id="yaw", label="Yaw left or right", gesture="axis", positiveLeft=true, keyGain=0.5,
    key="KeyA", negativeKey="KeyD", alternate="PadLeftLeft", negativeAlternate="PadLeftRight", requiresInput="arm");
  parameter Readout motors(outputName="arm", label="");
  parameter Readout height(outputName="height", label="Height", displayUnit="m", precision=1);
  parameter Readout speed(outputName="speed", label="Speed", displayUnit="m/s", precision=1);
  parameter Readout thrust(bank="Flight", outputName="thrust", label="Thrust", displayUnit="N", precision=1);
  parameter Readout battery(outputName="stateOfCharge", label="Battery", factor=100, displayUnit="%", precision=1);
  parameter Readout current(bank="Flight", outputName="batteryCurrent", label="Battery current", displayUnit="A", precision=1);
  parameter Readout voltage(bank="Flight", outputName="batteryVoltage", label="Battery voltage", displayUnit="V", precision=1);
  parameter Readout signalStrength(bank="Flight", outputName="baseStationRssi", label="Base station RSSI", displayUnit="dBm", precision=0);
  parameter Readout impact(outputName="impactTime", label="", respawnDelay=1);
  parameter Rumoca.GUI.Paths contacts(pointArray="system.probeTrace",layout="vectors",strips=13,knots=3,
    layer="collisionShapes",caption="Contact clearance",readings="system.clearanceMM",displayUnit="mm",
    names="Front right skid,Rear left skid,Front left skid,Rear right skid,Fuselage,Front right hub,Rear right hub,Rear left hub,Front left hub,Front right tip,Rear right tip,Rear left tip,Front left tip",
    color=6221055,alternate=8454130);
  parameter Rumoca.Audio.Emitter crash(clip="modelica://RumPakStd/Resources/Audio/Effects/crash.opus",
    drive="impactTime", mode="once", referenceDistance=10, maxDistance=140, curve=[0,1,0.84]);
  parameter Rumoca.Audio.Emitter rotors(clip="modelica://RumPakStd/Resources/Audio/Effects/multirotor.opus",
    drive="thrust",gate="arm",muteAfter="impactTime",referenceDistance=5,maxDistance=94,
    curve=[0,.3,0;1,.33,.12;5,.5,.24;10,.71,.34;19.62,1,.5;40,1.43,.72]);
  parameter Tachometer shaft1(bank="Rotors", outputName="system.bladeAngle[1]", label="Front right", link=1, repeats=2);
  parameter Tachometer shaft2(bank="Rotors", outputName="system.bladeAngle[2]", label="Rear right", link=2, repeats=2);
  parameter Tachometer shaft3(bank="Rotors", outputName="system.bladeAngle[3]", label="Rear left", link=3, repeats=2);
  parameter Tachometer shaft4(bank="Rotors", outputName="system.bladeAngle[4]", label="Front left", link=4, repeats=2);
end Controls;
