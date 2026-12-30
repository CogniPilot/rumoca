within RumPakStd.Entities.Cubs2;
model Controls "Sport Cub flight controls"
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  import Rumoca.GUI.Tachometer;
  parameter Control throttle(id="throttle", label="Throttle", gesture="ramp", key="KeyW", negativeKey="KeyS", gain=0.4);
  parameter Control roll(id="roll", label="Roll right or left", gesture="axis", key="ArrowRight", negativeKey="ArrowLeft");
  parameter Control pitch(id="pitch", label="Pitch up or down", gesture="axis", key="ArrowDown", negativeKey="ArrowUp");
  parameter Control yaw(id="yaw", label="Turn left or right", gesture="axis", key="KeyA", negativeKey="KeyD",positiveLeft=true);
  parameter Readout speed(outputName="airspeed", label="Airspeed", displayUnit="m/s", precision=1);
  parameter Readout height(outputName="height", label="Height", displayUnit="m", precision=1);
  parameter Readout power(outputName="throttle", label="Throttle", factor=100, displayUnit="%");
  parameter Rumoca.Audio.Emitter motor(clip="modelica://RumPakStd/Resources/Audio/Effects/propeller.opus",
    drive="throttle",referenceDistance=6,maxDistance=72,
    curve=[0,.35,0;.05,.4,.06;.25,.58,.22;.50,.82,.38;1,1.17,.58]);
  parameter Rumoca.Audio.Emitter airflow(clip="modelica://RumPakStd/Resources/Audio/Effects/airspeed.opus",
    drive="airspeed",referenceDistance=3,maxDistance=26,curve=[0,.5,0;4,.6,0;12,.85,.14;23,1.15,.34]);
  parameter Tachometer propeller(outputName="system.propellerAngle", label="Prop estimate", link=5, repeats=2);
end Controls;
