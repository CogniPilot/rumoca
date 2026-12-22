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
  end baseLoad;
end Aerodynamics;
