within Rumoca.MultiBodyLie;
package Contact "Smooth sphere contact against a horizontal surface (world z up)"
  import ContactLaw = Rumoca.Collision;
  // Ground contact for MultiBody bodies, written as plain Modelica math.
  //
  // Each body carries a list of contact spheres fixed in its frame_a. Against the ground
  // plane a capsule's end spheres and a box's corners preserve the minimum gap.
  // Forces are evaluated at the supplied samples. A face or edge contact can distribute
  // forces differently from a sampled contact.
  //
  // One GroundContactBody per body sums the contact force and torque of all its spheres in a
  // function and applies them through a single WorldForceAndTorque. The function first skips
  // spheres that are clear of the ground (the broad phase), then applies a smooth
  // Hunt-Crossley law with regularized Coulomb friction to the rest. Branches inside a
  // function do not create events. The force law can be differentiated within an active
  // branch, and the cutoff bounds the discarded tail of the regularization.

  model GroundContactBody "Ground contact of one rigid body: all its spheres, one force and torque at frame_a"
    parameter Integer n "Number of contact spheres";
    parameter Real centre[n, 3](each unit = "m") "Sphere centres in frame_a [m]";
    parameter Real radius[n](each unit = "m") "Sphere radii [m]";
    parameter Real k(unit = "N/m") = 1e5 "Contact stiffness per sphere [N/m]";
    parameter Real d(unit = "s/m") = 0.5 "Hunt-Crossley damping [s/m]";
    parameter Real mu = 0.8 "Friction coefficient";
    parameter Real eps(unit = "m") = 1e-4 "Penetration smoothing [m]";
    parameter Real v_eps(unit = "m/s") = 0.01 "Friction regularization speed [m/s]";
    input Real v0[3](each unit = "m/s") "Velocity of the frame_a origin, world frame [m/s]";
    input Real groundHeight(unit = "m") = 0 "World elevation of the contact plane";
    input Real additionalForce[3](each unit = "N") = zeros(3) "Additional contact force in world axes";
    input Real additionalMoment[3](each unit = "N.m") = zeros(3) "Additional contact moment about frame_a, in world axes";
    output Real worldSpheres[n,4](each unit = "m") "World sphere centres and radii";
    Interfaces.Frame_a frame_a;
    Forces.WorldForceAndTorque wrench(resolveInFrame = Types.ResolveInFrameB.world, animation = false);
    Real f[3](each unit = "N") "Total contact force, world frame [N]";
    Real tau[3](each unit = "N.m") "Total contact torque about the frame_a origin, world frame [N.m]";
    Real fz(unit = "N") "Total normal force [N]";
  equation
    connect(frame_a, wrench.frame_b);
    (f, tau) = groundWrench(frame_a.r_0, frame_a.R.T, frame_a.R.w, v0, centre, radius, k, d, mu, eps, v_eps, groundHeight);
    fz = f[3];
    wrench.force = f + additionalForce;
    wrench.torque = tau + additionalMoment;
    for sphere in 1:n loop
      worldSpheres[sphere,1:3] = frame_a.r_0 + transpose(frame_a.R.T)*centre[sphere,:];
      worldSpheres[sphere,4] = radius[sphere];
    end for;
  end GroundContactBody;

  function groundWrench "Contact force and torque of a body's spheres against a horizontal plane"
    input Real r0[3](each unit = "m") "frame_a origin, world [m]";
    input Real T[3, 3] "World-to-frame_a rotation";
    input Real w[3](each unit = "rad/s") "Angular velocity, resolved in frame_a [rad/s]";
    input Real v0[3](each unit = "m/s") "frame_a origin velocity, world [m/s]";
    input Real centre[:, 3](each unit = "m") "Sphere centres in frame_a [m]";
    input Real radius[size(centre, 1)](each unit = "m") "Sphere radii [m]";
    input Real k(unit = "N/m");
    input Real d(unit = "s/m");
    input Real mu;
    input Real eps(unit = "m");
    input Real v_eps(unit = "m/s");
    input Real groundHeight(unit = "m") = 0 "World elevation of the contact plane";
    output Real f[3](each unit = "N") "Force, world [N]";
    output Real tau[3](each unit = "N.m") "Torque about r0, world [N.m]";
  protected
    Real arm[3] "Sphere centre relative to r0, world [m]";
    Real lowest[3] "Lowest point of the sphere relative to r0, world [m]";
    Real v[3] "Velocity of the lowest point, world [m/s] (includes spin, so rolling has no slip)";
    Real heightAboveGround(unit="m");
    Real gap(unit="m");
    Real fn;
    Real vt;
    Real fi[3];
  algorithm
    f := zeros(3);
    tau := zeros(3);
    heightAboveGround := r0[3]-groundHeight;
    for i in 1:size(centre, 1) loop
      arm := transpose(T) * centre[i, :];
      lowest := arm - {0, 0, radius[i]};
      gap := heightAboveGround+lowest[3];
      if gap < ContactLaw.clearMargin * eps then
        v := v0 + cross(transpose(T) * w, lowest);
        fn := k * contactSoftplus(-gap, eps) * contactSoftplus(1 - d * v[3], ContactLaw.dampingSmoothing);
        vt := sqrt(v[1] ^ 2 + v[2] ^ 2 + v_eps ^ 2);
        fi := {-mu * fn * v[1] / vt, -mu * fn * v[2] / vt, fn};
        f := f + fi;
        tau := tau + cross(lowest, fi);
      end if;
    end for;
    annotation(Documentation(info="<html>
<p>Give the frame origin and its velocity in world coordinates. The rotation maps world
vectors to the body frame, where the angular velocity (rad/s) and sphere centres (m)
are defined. The returned force (N) and torque about the frame origin (N m) are both
in world coordinates.</p>
<p>Slip is evaluated at each sphere's lowest point and includes its spin. A rolling
sphere can therefore have zero slip even when its centre moves.</p>
</html>"));
  end groundWrench;

  function contactSoftplus = .Rumoca.Collision.contactSoftplus;
  annotation(Documentation(info="<html>
<p>Represent the underside of a body by spheres attached to its frame.
<a href=\"modelica://Rumoca.MultiBodyLie.Contact.GroundContactBody\">GroundContactBody</a>
connects to a mechanical frame. Use
<a href=\"modelica://Rumoca.MultiBodyLie.Contact.groundWrench\">groundWrench</a> to
compute the combined force and moment directly for prescribed motion.</p>
<p>The horizontal plane defaults to world z = 0 m. The placement and number of spheres
affect how the load is distributed.</p>
</html>"));
end Contact;
