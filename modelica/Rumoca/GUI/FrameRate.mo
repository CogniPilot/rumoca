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
end FrameRate;
