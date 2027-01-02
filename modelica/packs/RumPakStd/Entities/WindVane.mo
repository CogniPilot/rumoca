within RumPakStd.Entities;
model WindVane "Free yaw of a balanced weather vane on a vertical bearing"
  parameter Real tailArm(unit="m",min=0)=.46 "Pivot to the tail pressure center";
  parameter Real dragArea(unit="m2",min=0)=.084 "Tail area times normal drag coefficient";
  parameter Real inertia(unit="kg.m2",min=Modelica.Constants.small)=.14;
  parameter Real bearingDamping(unit="N.m.s/rad",min=0)=.065;
  input Real windEast(unit="m/s")=0, windNorth(unit="m/s")=0;
  output Real tailAngle(unit="rad",start=0,fixed=true) "Downwind tail azimuth counterclockwise from east";
  output Real yawRate(unit="rad/s",start=0,fixed=true);
protected
  Real axial(unit="m/s"),normal(unit="m/s"),force[3](each unit="N");
equation
  axial=cos(tailAngle)*windEast+sin(tailAngle)*windNorth;
  normal=-sin(tailAngle)*windEast+cos(tailAngle)*windNorth-tailArm*yawRate;
  force=Rumoca.RigidBody.Aerodynamics.drag({axial,normal,0},{0,dragArea,0});
  der(tailAngle)=yawRate;
  inertia*der(yawRate)=tailArm*force[2]-bearingDamping*yawRate;
  annotation(Documentation(info="<html>
<p>Supply east and north wind components in m/s. The tail angle is measured counterclockwise
from east in radians and points downwind. With the default zero wind and zero initial yaw rate
the vane remains at rest.</p>
</html>"));
end WindVane;
