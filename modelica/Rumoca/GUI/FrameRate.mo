within Rumoca.GUI;
model FrameRate "Count presented frames and distinct displayed states over one reporting interval"
  input Real elapsedMs, previousTime, currentTime, displayedTime;
  input Real previousFrames, previousStates, previousSimulation;
  input Real present "One for submitted frames, zero for other clock ticks";
  input Real consecutive "One when there is a preceding presentation tick";
  input Real knownTime, knownDisplay;
  output Real frames, states, simulation, ready;
  output Real fps, stateRate, pace;
protected
  Real scale;
equation
  frames = previousFrames + present*consecutive;
  states = previousStates + noEvent(if currentTime>displayedTime then present*knownDisplay else 0);
  simulation = previousSimulation + knownTime*max(0,currentTime-previousTime);
  ready = noEvent(if elapsedMs>=1000 then 1 else 0);
  scale = 1000/max(1,elapsedMs);
  fps = frames*scale;
  stateRate = states*scale;
  pace = simulation*scale;
  annotation(Documentation(info="<html>
<p>Supply elapsed wall time in milliseconds. At 1000 ms the reporting flag becomes one. With
60 counted presentations and 30 distinct advances in that interval, fps is 60 and stateRate is
30. The pace uses accumulated forward simulation time.</p>
</html>"));
end FrameRate;
