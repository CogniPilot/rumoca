within Rumoca.LieGroups.SO3.Charts;
package EulerB321
  "Euler B321 chart with delta = {roll, pitch, yaw}, ordered so the Jacobian at zero is the identity; singular at pitch = +-pi/2"
  extends LieGroups.SO3.Charts.PartialChart(final symmetric = false);

  redeclare function to_Quat
    input Real delta[3] "{roll (phi), pitch (theta), yaw (psi)} [rad]";
    output Real q[4];
  algorithm
    q := LieGroups.SO3.EulerB321.to_Quat({delta[3], delta[2], delta[1]});
  end to_Quat;

  redeclare function from_Quat
    input Real q[4];
    output Real delta[3] "{roll (phi), pitch (theta), yaw (psi)} [rad]";
  protected
    Real euler[3] "{yaw, pitch, roll}";
  algorithm
    euler := LieGroups.SO3.EulerB321.from_Quat(LieGroups.SO3.Quat.normalize(q));
    delta := {euler[3], euler[2], euler[1]};
  end from_Quat;

  redeclare function to_Quat_jacobian
    input Real delta[3] "{roll, pitch, yaw}";
    output Real J[3, 3] "Body angular velocity from {roll, pitch, yaw} rates";
  algorithm
    J := [1, 0, -sin(delta[2]);
          0, cos(delta[1]), sin(delta[1]) * cos(delta[2]);
          0, -sin(delta[1]), cos(delta[1]) * cos(delta[2])];
  end to_Quat_jacobian;

  redeclare function to_Quat_jacobian_inv
    input Real delta[3] "{roll, pitch, yaw}";
    output Real J_inv[3, 3];
  protected
    Real sr = sin(delta[1]);
    Real cr = cos(delta[1]);
    Real tp = tan(delta[2]);
    Real cp = cos(delta[2]);
  algorithm
    J_inv := [1, sr * tp, cr * tp;
              0, cr, -sr;
              0, sr / cp, cr / cp];
  end to_Quat_jacobian_inv;

  redeclare function inDomain
    input Real delta[3];
    output Boolean valid;
  algorithm
    // Principal angles, so local(retract(delta)) = delta. cos(pitch) is periodic, so bound the pitch interval
    // explicitly, and |roll|, |yaw| < pi. LieGroups.SO3.EulerB321.from_Quat switches to its gimbal-lock branch,
    // which sets roll to zero, once |sin(pitch)| > 0.9999, so the pitch bound is asin(0.9999) (cond(J) about 71).
    valid := abs(delta[2]) < asin(0.9999) and abs(delta[1]) < 2.0 * asin(1.0) and abs(delta[3]) < 2.0 * asin(1.0);
  end inDomain;
  annotation(Documentation(info="<html>
<p>Here the coordinates are {roll,pitch,yaw} in radians so their first-order changes
match x, y and z rotation increments at the origin. Reverse the order when comparing
with <a href=\"modelica://Rumoca.LieGroups.SO3.EulerB321\">EulerB321</a>. The domain
check leaves a margin around pitch singularities.</p>
</html>"));
end EulerB321;
