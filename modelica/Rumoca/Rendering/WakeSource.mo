within Rumoca.Rendering;
model WakeSource "Flux-bearing hull interval in the local wave field"
  input Real east,north,tide,heading,section[6];
  output Real startEast,startNorth,startUp,endEast,endNorth,endUp,strength;
equation
  startEast=east+section[1]*cos(heading)-section[2]*sin(heading);
  startNorth=north+section[1]*sin(heading)+section[2]*cos(heading);
  startUp=tide;
  endEast=east+section[5]*cos(heading)-section[2]*sin(heading);
  endNorth=north+section[5]*sin(heading)+section[2]*cos(heading);
  endUp=tide;
  strength=if noEvent(abs(section[3])>=.001) then section[3] else 0;
end WakeSource;
