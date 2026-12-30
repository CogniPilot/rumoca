within Rumoca.Rendering;
model SceneOffset "Position of another simulated scene object in world and viewer coordinates"
  input Real eyeEast, eyeNorth, eyeUp;
  input Real heading, pitch, bank "Viewer orientation in radians, heading clockwise from north";
  input Real pointEast, pointNorth, pointUp;
  output Real east, north, up;
  output Real distance, horizontal;
  output Real forward, left, vertical "Forward, left, up in the viewer frame";
  output Real facing;
protected
  Real along, across, above;
equation
  east=pointEast-eyeEast;
  north=pointNorth-eyeNorth;
  up=pointUp-eyeUp;
  horizontal=sqrt(east*east+north*north);
  distance=sqrt(horizontal*horizontal+up*up);
  along=sin(heading)*east+cos(heading)*north;
  across=sin(heading)*north-cos(heading)*east;
  forward=cos(pitch)*along+sin(pitch)*up;
  above=cos(pitch)*up-sin(pitch)*along;
  left=cos(bank)*across+sin(bank)*above;
  vertical=cos(bank)*above-sin(bank)*across;
  facing=forward/noEvent(max(distance,1e-8));
end SceneOffset;
