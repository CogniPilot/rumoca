within Rumoca.Tests;
model RollingContactTests "Tread contact on sloped ground matches the horizontal case rotated onto the slope"
  import Rumoca.Collision.rollingCylinderContact;
  constant Real tolerance = 1.0e-9;
  constant Real slope = .3 "dz/dx of the sloped plane";
  constant Real c = 1/sqrt(1+slope^2), s = slope/sqrt(1+slope^2);
  // Rotation about y that takes the horizontal plane's normal {0,0,1} to the slope normal {-s,0,c}.
  constant Real R[3,3] = [c,0,-s; 0,1,0; s,0,c];
  constant Real centre[3] = {.1,.2,.0145}, axis[3] = {.2,.9,.1}/sqrt(.86);
  constant Real velocity[3] = {.3,-.1,-.05}, spin[3] = {1,4,-2};
  Real arm[3], force[3], normal, armSlope[3], forceSlope[3], normalSlope;
equation
  (arm,force,normal) = rollingCylinderContact(centre,axis,velocity,spin,0,.015,.004,1500,7,1e-4,.035,.012,{0,0});
  (armSlope,forceSlope,normalSlope) = rollingCylinderContact(R*centre,R*axis,R*velocity,R*spin,
    0,.015,.004,1500,7,1e-4,.035,.012,{slope,0});
  assert(normal > 0, "the horizontal case is in contact");
  assert(abs(force[3] - normal) < tolerance, "on horizontal ground the normal load is the vertical force");
  assert(abs(normalSlope - normal) < tolerance, "the normal load is invariant under the rotation");
  assert(max(abs(armSlope - R*arm)) < tolerance, "the contact arm rotates with the wheel");
  assert(max(abs(forceSlope - R*force)) < tolerance, "the contact force rotates with the wheel");
end RollingContactTests;
