within Rumoca.Rendering;
model ViewDepth "Finite reversed perspective depth from near (1) to far (0)"
  input Real nearDistance(unit="m"), farDistance(unit="m");
  output Real slope "Coefficient of forward distance in homogeneous clip depth";
  output Real offset(unit="m") "Clip depth at the camera plane";
equation
  slope = -nearDistance / (farDistance - nearDistance);
  offset = -farDistance * slope;
end ViewDepth;
