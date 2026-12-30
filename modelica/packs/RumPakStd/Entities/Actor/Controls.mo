within RumPakStd.Entities.Actor;
model Controls "Commands for a walking character"
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  parameter Control walk(id="stride", label="Forward / back", gesture="axis",
    key="KeyW", negativeKey="KeyS", alternate="ArrowUp", negativeAlternate="ArrowDown");
  parameter Control steer(id="turn", label="Turn left / right", gesture="axis",
    key="KeyA", negativeKey="KeyD",positiveLeft=true, alternate="ArrowLeft", negativeAlternate="ArrowRight");
  parameter Control jog(id="run", label="Run", gesture="hold", key="ShiftLeft", alternate="ShiftRight");
  parameter Readout motion(outputName="speed", label="Speed", displayUnit="m/s", precision=1);
  parameter Readout traveled(outputName="distance", label="Distance", displayUnit="m", precision=1);
  parameter Readout footfalls(outputName="steps", label="Steps");
  parameter Rumoca.Audio.Emitter footstep(clip="modelica://RumPakStd/Resources/Audio/Effects/shoe-step.opus",
    drive="steps",mode="once",referenceDistance=1.4,maxDistance=12,curve=[0,1,.28]);
end Controls;
