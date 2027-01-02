// SPDX-License-Identifier: Apache-2.0
within Rumoca.MultiBodyLie;
package FreeRigidBody "Structure-preserving integration of torque-free rotation"
  import Quat = Rumoca.LieGroups.SO3.Quat;

  function variationalStep "Advance torque-free rotation in centre-of-mass principal axes"
    input Real orientation[4] "Unit principal-body to world quaternion, scalar first";
    input Real momentum[3](each unit="kg.m2/s") "Body angular momentum about the centre of mass";
    input Real principal[3](each unit="kg.m2") "Positive physical principal moments";
    input Real step(unit="s") "Signed time increment";
    input Real tolerance(min=0) = 1e-12 "Relative residual tolerance for the discrete Legendre equation";
    input Integer maxIterations(min=1) = 8;
    output Real nextOrientation[4] "Updated orientation, or the input if the solve failed";
    output Real nextMomentum[3](each unit="kg.m2/s") "Updated body momentum, or the input if the solve failed";
    output Boolean accepted "Whether the local rotation satisfied the discrete equation";
  protected
    Real inertiaScale(unit="kg.m2");
    Real scaledInertia[3];
    Real impulse[3];
    Real cayley[3];
    Real inertiaCayley[3];
    Real residual[3];
    Real residualLimit;
    Real jacobian[3,3];
    Real rightHandSide[3,1];
    Real update[3,1];
    Real increment[4];
    Boolean solved;
  algorithm
    assert(min(principal) > 0 and Math.validPrincipalInertia(1,principal),
      "The variational step requires positive physical principal moments");
    assert(tolerance > 0 and maxIterations > 0, "Expected positive variational solve controls");
    nextOrientation := orientation;
    nextMomentum := momentum;
    accepted := false;
    inertiaScale := max(principal);
    scaledInertia := principal/inertiaScale;
    impulse := (0.5*step)*(momentum/inertiaScale);
    cayley := (0.5*step)*(momentum ./ principal);
    residualLimit := tolerance*max(abs(impulse));
    for iteration in 0:maxIterations loop
      if not (cayley*cayley < 1) then
        return;
      end if;
      inertiaCayley := scaledInertia .* cayley;
      residual := inertiaCayley + cross(cayley,inertiaCayley) - (1+cayley*cayley)*impulse;
      if max(abs(residual)) <= residualLimit then
        increment := cat(1,{1.0},cayley)/sqrt(1+cayley*cayley);
        nextOrientation := Quat.normalize(Quat.product(orientation,increment));
        nextMomentum := transpose(Quat.to_DCM(increment))*momentum;
        accepted := true;
        return;
      end if;
      if iteration < maxIterations then
        jacobian := diagonal(scaledInertia) - Quat.wedge(inertiaCayley)
          + Quat.wedge(cayley)*diagonal(scaledInertia) - 2*outerProduct(impulse,cayley);
        rightHandSide[:,1] := residual;
        (update,solved) := Rumoca.LinearAlgebra.solve(jacobian,rightHandSide,tolerance);
        if not solved then
          return;
        end if;
        cayley := cayley - update[:,1];
      end if;
    end for;
    annotation(Documentation(info="<html>
<p>Moser–Veselov torque-free step. The rotation increment F solves
<code>h * hat(momentum) = F*Jd - Jd*transpose(F)</code>, where
<code>Jd = trace(J)/2 * identity(3) - J</code>. Parameterizing F by the
unit quaternion proportional to <code>{1,cayley}</code> gives the
three-component residual used above. Updating body momentum by
<code>transpose(F)*momentum</code> preserves world angular momentum.
The function selects the local branch with an increment below a right angle.
On failure the caller can retry with a smaller step.</p>
</html>"));
  end variationalStep;
  annotation(Documentation(info="<html>
<p>For torque-free rotation about the centre of mass, use
<a href=\"modelica://Rumoca.MultiBodyLie.FreeRigidBody.variationalStep\">variationalStep</a>.
Give a scalar-first unit quaternion from principal axes to world and angular momentum
in those principal axes (kg m²/s). Specify the positive principal moments in kg m² and
the signed time increment in seconds.</p>
<p>Check <code>accepted</code> before advancing time. An unsuccessful solve returns the
original orientation and momentum. The default iteration limit is eight.</p>
</html>"));
end FreeRigidBody;
