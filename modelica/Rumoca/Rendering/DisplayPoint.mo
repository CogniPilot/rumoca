within Rumoca.Rendering;
model DisplayPoint "ENU point on the unrotated survey texture, origin top left"
  input Real east(unit="m"), north(unit="m"), centerEast(unit="m"), centerNorth(unit="m");
  input Real radius(min=1e-6,unit="m");
  output Real u, v;
equation
  u = 0.5 + (east - centerEast)/(2*radius);
  v = 0.5 - (north - centerNorth)/(2*radius);
end DisplayPoint;
