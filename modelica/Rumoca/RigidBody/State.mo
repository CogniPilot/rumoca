within Rumoca.RigidBody;
record State "Rigid-body state in world position and body velocity coordinates"
  Real worldPosition[3] "World position [m]";
  Real bodyVelocity[3] "Body-frame linear velocity [m/s]";
  Real attitude[4] "Unit quaternion {w,x,y,z}, body to world";
  Real bodyAngularVelocity[3] "Body-frame angular velocity [rad/s]";
  annotation(Documentation(info="<html>
<p>Position is in world metres, while linear and angular velocity are in body axes in m/s
and rad/s. A unit quaternion {1,0,0,0} aligns the two frames. Use
<a href=\"modelica://Rumoca.RigidBody.vectorField\">vectorField</a> to evaluate the time
derivatives without integrating the state.</p>
</html>"));
end State;
