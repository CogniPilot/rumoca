// SPDX-License-Identifier: Apache-2.0
within Rumoca.MultiBodyLie;
package FloatingStepSensitivity "Tangent and adjoint products of the floating position update"
  import Quat = Rumoca.LieGroups.SO3.Quat;

  function atStep "Prepare the differential of Integration.floatingPositionStep"
    input Real orientation[4] "Unit initial body-to-world quaternion";
    input Real angularVelocity[3](each unit="rad/s") "Body angular velocity used in the step";
    input Real step(unit="s");
    output Real blocks[3,3,3] "Initial-to-next rotation, world-to-next rotation, SO(3) right Jacobian";
  protected
    Real turn[3];
    Real increment[4];
    Real nextOrientation[4];
  algorithm
    turn := step * angularVelocity;
    increment := Quat.exp_map(turn);
    nextOrientation := Quat.normalize(Quat.product(orientation,increment));
    blocks[1,:,:] := transpose(Quat.to_DCM(increment));
    blocks[2,:,:] := transpose(Quat.to_DCM(nextOrientation));
    blocks[3,:,:] := Quat.right_jacobian_exact(turn);
    annotation(Documentation(info="<html>
<p>Pose perturbations multiply on the right: <code>Xperturbed = X * exp(delta)</code>.
Both input and output tangents order body translation, body rotation and scalar joints.
Velocity perturbations follow the primal velocity representation: world linear velocity,
body angular velocity and joint rates. They are independent of pose perturbations.
The derivative shares the nominal rotation increment across its two frame maps.</p>
</html>"));
  end atStep;

  function pushForward "Map a pose and velocity perturbation to the next pose tangent"
    input Real blocks[3,3,3] "Prepared derivative blocks from atStep";
    input Real step(unit="s") "Time increment of the same position update";
    input Real positionTangent[:] "{Body translation, body rotation, joint position perturbations}";
    input Real velocityTangent[size(positionTangent,1)] "{World linear, body angular, joint velocity perturbations}";
    output Real nextTangent[size(positionTangent,1)];
  algorithm
    assert(size(positionTangent,1) >= 6, "The floating tangent needs six root coordinates");
    nextTangent[1:3] := blocks[1,:,:] * positionTangent[1:3] + step * (blocks[2,:,:] * velocityTangent[1:3]);
    nextTangent[4:6] := blocks[1,:,:] * positionTangent[4:6] + step * (blocks[3,:,:] * velocityTangent[4:6]);
    for i in 7:size(positionTangent,1) loop
      nextTangent[i] := positionTangent[i] + step * velocityTangent[i];
    end for;
    annotation(Documentation(info="<html>
<p>Supply the initial translation and rotation perturbations in body axes, followed by
the scalar joint perturbations. For the velocity perturbation use world linear
velocity first, then body angular velocity and joint rates. Reuse the step size that
produced the derivative blocks.</p>
<p>For a free body the pose tangent has six entries even though the stored pose has
seven.</p>
</html>"));
  end pushForward;

  function pullBack "Propagate a next-pose covector to the initial pose and velocity"
    input Real blocks[3,3,3] "Prepared derivative blocks from atStep";
    input Real step(unit="s") "Time increment of the same position update";
    input Real nextAdjoint[:] "Covector paired with the next body tangent and scalar joints";
    output Real adjoints[2,size(nextAdjoint,1)] "Rows are the initial pose and velocity covectors";
  algorithm
    assert(size(nextAdjoint,1) >= 6, "The floating adjoint needs six root coordinates");
    adjoints[1,1:3] := transpose(blocks[1,:,:]) * nextAdjoint[1:3];
    adjoints[1,4:6] := transpose(blocks[1,:,:]) * nextAdjoint[4:6];
    adjoints[2,1:3] := step * (transpose(blocks[2,:,:]) * nextAdjoint[1:3]);
    adjoints[2,4:6] := step * (transpose(blocks[3,:,:]) * nextAdjoint[4:6]);
    for i in 7:size(nextAdjoint,1) loop
      adjoints[1,i] := nextAdjoint[i];
      adjoints[2,i] := step * nextAdjoint[i];
    end for;
    annotation(Documentation(info="<html>
<p>If a loss depends on the next pose, supply its derivative in next-pose tangent
coordinates. Row 1 gives the initial pose derivative and row 2 the velocity
derivative.</p>
<p>To check an implementation, take the dot product of <code>nextAdjoint</code> with a
<a href=\"modelica://Rumoca.MultiBodyLie.FloatingStepSensitivity.pushForward\">pushForward</a>
result. It should agree to roundoff with the sum of the two row products against the
original perturbations.</p>
</html>"));
  end pullBack;
  annotation(Documentation(info="<html>
<p>Differentiate one
<a href=\"modelica://Rumoca.MultiBodyLie.Integration.floatingPositionStep\">floatingPositionStep</a>
with respect to the initial pose and the velocity used in that step. Prepare
<a href=\"modelica://Rumoca.MultiBodyLie.FloatingStepSensitivity.atStep\">atStep</a>
once from the unit body-to-world quaternion, body angular velocity in rad/s and step
in seconds.</p>
<p>Use
<a href=\"modelica://Rumoca.MultiBodyLie.FloatingStepSensitivity.pushForward\">pushForward</a>
for the effect of a perturbation, or
<a href=\"modelica://Rumoca.MultiBodyLie.FloatingStepSensitivity.pullBack\">pullBack</a>
for gradients of a scalar loss. Both use three rotation components for a quaternion
perturbation.</p>
</html>"));
end FloatingStepSensitivity;
