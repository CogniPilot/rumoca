within Rumoca.Rendering;
model BoundWake "Local displacement field sampled in the horizontal frame of a moving hull"
  input Real column,row,side,centerEast,centerNorth,tide;
  input Real heading,forward,lateral,sources[14,6];
  output Real east,north,up,elevation;
  output Real heightCm "Signed displacement in centimetres";
protected
  Real x,y,extent;
equation
  // Keep the extremities of the active source intervals inside the untapered field.
  extent=max(8,max(max(-sources[1,1],-sources[8,1]),max(sources[7,5],sources[14,5]))/.3625);
  x=extent*(column/(side-1)-.5);
  y=extent*(row/(side-1)-.5);
  east=centerEast+x*cos(heading)-y*sin(heading);
  north=centerNorth+x*sin(heading)+y*cos(heading);
  elevation=Rumoca.Marine.Environment.BowWavePatch.potentialHead(x,y,{forward,lateral},sources,extent);
  up=tide+elevation;
  heightCm=100*elevation;
end BoundWake;
