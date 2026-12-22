within Rumoca.Marine.Environment;
model HullWindage "Horizontal aerodynamic drag on exposed hull and deckhouse"
  parameter Real dragArea[2](each min=0,each unit="m2") "Estimated Cd times frontal and side areas, excluding sails";
  parameter Real center[3](each unit="m") "Pressure center in forward, port, up coordinates";
  parameter Real airDensity(min=0,unit="kg/m3")=1.225;
  input Real wind[2](each unit="m/s") "Local air velocity east and north";
  input Real velocity[3](each unit="m/s") "Hull origin velocity over ground, ENU";
  input Real omega[3](each unit="rad/s") "Angular velocity, ENU";
  input Real attitude[3,3] "Body to ENU";
  input Real heading(unit="rad");
  input Real waterLevel(unit="m") "Water elevation relative to hull origin";
  output Real wrench[6] "ENU force [N] and moment about the hull origin [N.m]";
protected
  Real arm[3],pointVelocity[3],relativeAir[2],forward[2],port[2],exposed;
  Real force[3];
equation
  arm=attitude*center;
  pointVelocity=velocity+cross(omega,arm);
  relativeAir=wind-pointVelocity[1:2];
  forward={cos(heading),sin(heading)};
  port={-forward[2],forward[1]};
  // Approximate the exposed profile as a rectangle centered at the load point.
  exposed=noEvent(max(0,min(1,.5+.5*(arm[3]-waterLevel)/max(.01,center[3]))));
  force[1:2]=.5*airDensity*exposed*sqrt(relativeAir*relativeAir)*
    (dragArea[1]*(relativeAir*forward)*forward+dragArea[2]*(relativeAir*port)*port);
  force[3]=0;
  wrench=cat(1,force,cross(arm,force));
end HullWindage;
