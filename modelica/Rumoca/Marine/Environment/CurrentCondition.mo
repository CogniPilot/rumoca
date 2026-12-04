within Rumoca.Marine.Environment;
model CurrentCondition "Runtime velocity boundary condition in east, north and up"
  input Real speed(min=0, unit="m/s");
  input Real bearing(unit="deg") "True heading toward which the water moves";
  output Real incident[3](each unit="m/s");
protected
  constant Real radiansPerDegree=0.017453292519943295;
  Real heading;
equation
  heading = radiansPerDegree*bearing;
  incident = {speed*sin(heading), speed*cos(heading), 0};
end CurrentCondition;
