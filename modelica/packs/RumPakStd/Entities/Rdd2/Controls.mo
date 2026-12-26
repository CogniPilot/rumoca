within RumPakStd.Entities.Rdd2;
model Controls "Manual RDD2 flight"
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  parameter Control arm(id="arm", label="Arm or disarm", activeLabel="Armed (E)", key="KeyE");
  parameter Control forward(id="forward", label="Forward or back", gesture="axis", key="KeyW", negativeKey="KeyS", requiresInput="arm");
  parameter Control right(id="right", label="Right or left", gesture="axis", key="KeyD", negativeKey="KeyA", requiresInput="arm");
  parameter Control climb(id="climb", label="Climb or descend", gesture="axis", key="ArrowUp", negativeKey="ArrowDown", requiresInput="arm");
  parameter Control yaw(id="yaw", label="Turn left or right", gesture="axis", key="ArrowLeft", negativeKey="ArrowRight", requiresInput="arm");
  parameter Readout motors(outputName="arm", label="");
  parameter Readout height(outputName="height", label="Height", displayUnit="m", precision=1);
  parameter Readout speed(outputName="speed", label="Speed", displayUnit="m/s", precision=1);
  parameter Readout thrust(outputName="thrust", label="Thrust", displayUnit="N", precision=1);
  parameter Readout battery(outputName="stateOfCharge", label="Battery", factor=100, displayUnit="%", precision=1);
  parameter Readout waterContact(outputName="impactTime", label="", respawnDelay=1);
end Controls;
