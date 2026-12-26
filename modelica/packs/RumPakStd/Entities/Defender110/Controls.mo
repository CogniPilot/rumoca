within RumPakStd.Entities.Defender110;
model Controls "Command and readout bindings for a Defender110 session"
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  parameter Control accelerator(id="drive", label="Accelerate", gesture="hold", key="KeyW", alternate="ArrowUp");
  parameter Control brakes(id="brake", label="Brake", gesture="hold", key="KeyS", alternate="ArrowDown");
  parameter Control wheel(id="steering", label="Steer", gesture="axis", key="KeyD", negativeKey="KeyA", alternate="ArrowRight", negativeAlternate="ArrowLeft");
  parameter Control boost(id="boost", label="Boost", gesture="hold", key="ShiftLeft", alternate="ShiftRight");
  parameter Control reverse(id="reverseRequest", label="Reverse", activeLabel="Reverse (R)", key="KeyR");
  parameter Readout speed(outputName="speed", label="Speed", displayUnit="km/h", factor=3.6, precision=1);
  parameter Readout engine(outputName="engineRPM", label="Engine", displayUnit="rpm");
  parameter Readout gear(outputName="gear", label="Gear");
end Controls;
