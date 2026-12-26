within RumPakStd.Entities.Cubs2;
model Controls "Sport Cub flight controls"
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  parameter Control throttle(id="throttle", label="Throttle", gesture="ramp", key="KeyW", negativeKey="KeyS", gain=0.4);
  parameter Control roll(id="roll", label="Roll right or left", gesture="axis", key="ArrowRight", negativeKey="ArrowLeft");
  parameter Control pitch(id="pitch", label="Pitch up or down", gesture="axis", key="ArrowDown", negativeKey="ArrowUp");
  parameter Control yaw(id="yaw", label="Turn left or right", gesture="axis", key="KeyA", negativeKey="KeyD");
  parameter Readout speed(outputName="airspeed", label="Airspeed", displayUnit="m/s", precision=1);
  parameter Readout height(outputName="height", label="Height", displayUnit="m", precision=1);
  parameter Readout power(outputName="throttle", label="Throttle", factor=100, displayUnit="%");
end Controls;
