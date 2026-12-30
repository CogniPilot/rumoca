within RumPakStd.Entities.Defender110;
model Controls "Command and readout bindings for a Defender110 session"
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  parameter String lightEntity="Defender110",lightLabel="Lights",lightKey="KeyL";
  parameter String lightModes[5,2]={{"auto","Auto"},{"off","Off"},{"position","Position lights"},
    {"low","Dipped beam"},{"high","Main beam"}};
  parameter String beamColor="fff2d5";
  parameter String beamOrigins[2]={"LeftHeadlampOrigin","RightHeadlampOrigin"};
  parameter String lightMaterials[7,2]={{"Headlights","fff0d1"},{"DaytimeRunningLights","f1faff"},
    {"TailLights","e31b2c"},{"BrakeLights","ff1611"},{"ReverseLights","fff4e7"},
    {"LeftIndicators","ff9812"},{"RightIndicators","ff9812"}};
  parameter Control accelerator(id="drive", label="Accelerate", gesture="hold", key="KeyW", alternate="ArrowUp");
  parameter Control brakes(id="brake", label="Brake", gesture="hold", key="KeyS", alternate="ArrowDown");
  parameter Control wheel(id="steering", label="Steer", gesture="axis", key="KeyD", negativeKey="KeyA", alternate="ArrowRight", negativeAlternate="ArrowLeft");
  parameter Control boost(id="boost", label="Boost", gesture="hold", key="ShiftLeft", alternate="ShiftRight");
  parameter Control reverse(id="reverseRequest", label="Reverse", activeLabel="Reverse (R)", key="KeyR");
  parameter Readout speed(outputName="speed", label="Speed", displayUnit="km/h", factor=3.6, precision=1);
  parameter Readout engine(outputName="engineRPM", label="Engine", displayUnit="rpm");
  parameter Rumoca.GUI.OptionalReadout braking(outputName="braking", label="", fallback=0);
  parameter Readout gear(outputName="gear", label="Gear");
  parameter Rumoca.GUI.OptionalReadout tireSqueal(outputName="tireSqueal", label="", fallback=0);
  parameter Rumoca.GUI.OptionalReadout engineStarts(outputName="engineStarts", label="", fallback=0);
  parameter Rumoca.GUI.OptionalReadout suspensionBottomOuts(outputName="suspensionBottomOuts", label="", fallback=0);

  parameter Rumoca.Audio.Emitter engineNoise(clip="audio/engine-loop.opus", drive="engineRPM",
    referenceDistance=12, maxDistance=95,
    curve=[0, 0.05, 0; 600, 0.229008, 0; 850, 0.324427, 0.42; 2620, 1, 0.55; 6500, 2.480916, 0.66]);
  parameter Rumoca.Audio.Emitter roll(clip="audio/tire-roll.opus", drive="speed",
    referenceDistance=8, maxDistance=65,
    curve=[0, 0.75, 0; 2, 0.82, 0.02; 12, 1, 0.18; 32, 1.37, 0.39; 60, 1.7, 0.47]);
  parameter Rumoca.Audio.Emitter skid(clip="audio/tire-skid.opus", drive="tireSqueal",
    referenceDistance=10, maxDistance=75,
    curve=[0, 0.88, 0; 0.18, 0.91, 0.035; 0.55, 1, 0.19; 1, 1.08, 0.42]);
  parameter Rumoca.Audio.Emitter engineStart(clip="audio/engine-start.opus", drive="engineStarts", mode="once",
    referenceDistance=12, maxDistance=95,
    curve=[0, 1, 0; 1, 1, 0.64]);
  parameter Rumoca.Audio.Emitter impact(clip="audio/suspension-impact.opus", drive="suspensionBottomOuts", mode="once",
    referenceDistance=8, maxDistance=65,
    curve=[0, 1, 0; 1, 1, 0.75]);
end Controls;
