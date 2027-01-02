within Rumoca.RigidBody;
package Aerodynamics "Apparent wind loads in a rigid body's drag axes"
  function drag "Linear and quadratic resistance, positive along the apparent wind"
    input Real air[3] "Air velocity relative to the pressure center [m/s]";
    input Real area[3] "Projected drag areas Cd A [m2]";
    input Real density=1.225;
    input Real linear[3]=zeros(3) "Linear drag coefficients [N s/m]";
    output Real force[3];
  algorithm
    force := (linear + .5*density*sqrt(air*air+1e-12)*area) .* air;
    annotation(Documentation(info="<html>
<p>Supply the apparent air velocity in m/s and the product of drag coefficient and
projected area in m² along each axis. The quadratic terms share the vector speed.
Linear resistance defaults to zero and density to 1.225 kg/m³.</p>
<p>For air velocity {2,0,0} m/s and areas {1,0,0} m², expect approximately {2.45,0,0} N.
Reversing the apparent wind reverses the force.</p>
</html>"));
  end drag;

  function baseLoad "Floating-base effort for a pressure center fixed to the torso"
    input Real wind[3],velocity[3] "World velocities [m/s]";
    input Real rotation[3,3] "Body to world";
    input Real omega[3] "Body angular velocity [rad/s]";
    input Real center[3],area[3] "Body pressure center [m] and projected drag areas [m2]";
    output Real effort[6] "World force [N], body torque [N m]";
  protected
    Real localForce[3];
  algorithm
    localForce := drag(transpose(rotation)*(wind-velocity)-cross(omega,center),area);
    effort := cat(1,rotation*localForce,cross(center,localForce));
    annotation(Documentation(info="<html>
<p>Provide wind and translational velocity in world axes, a body-to-world rotation, and
the angular velocity and centre offset in body axes. The velocity of the offset point
includes the cross product of angular velocity and offset. The first three entries are
world force in newtons. The last three are body torque in newton metres and vanish for
a zero offset.</p>
</html>"));
  end baseLoad;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.RigidBody.Aerodynamics.drag\">drag</a> when the air
velocity relative to the pressure centre is already known in the drag axes. Use
<a href=\"modelica://Rumoca.RigidBody.Aerodynamics.baseLoad\">baseLoad</a> when the body
is rotating and the pressure centre is offset from its origin. The latter returns
force in world axes and torque in body axes.</p>
</html>"));
end Aerodynamics;
