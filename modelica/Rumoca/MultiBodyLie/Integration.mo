// SPDX-License-Identifier: Apache-2.0
within Rumoca.MultiBodyLie;
package Integration "Discrete updates for mechanical systems"
  function dampedEuler
    "Advance Euclidean generalized coordinates with implicit joint damping"
    input Real mass[:, size(mass, 1)] "Generalized mass matrix at the start of the step";
    input Real position[size(mass, 1)] "Generalized positions";
    input Real velocity[size(mass, 1)] "Generalized velocities";
    input Real force[size(mass, 1)] "Net generalized forces, including evaluated damping and constraints";
    input Real damping[size(mass, 1)] "Nonnegative diagonal joint damping coefficients";
    input Real step(unit = "s") "Positive time increment";
    output Real positionNext[size(position, 1)];
    output Real velocityNext[size(velocity, 1)];
  protected
    Real effectiveMass[size(mass, 1), size(mass, 2)];
    Real impulse[size(velocity, 1), 1];
    Real increment[size(velocity, 1), 1];
    Boolean solved;
  algorithm
    assert(step > 0, "dampedEuler requires a positive step");
    effectiveMass := mass;
    for i in 1:size(mass, 1) loop
      assert(damping[i] >= 0, "dampedEuler requires nonnegative joint damping");
      effectiveMass[i, i] := mass[i, i] + step * damping[i];
      impulse[i, 1] := step * force[i];
    end for;
    (increment, solved) := Rumoca.LinearAlgebra.solveSPD(effectiveMass, impulse);
    assert(solved, "dampedEuler requires a positive-definite effective mass matrix");
    velocityNext := velocity + increment[:, 1];
    positionNext := position + step * velocityNext;
    annotation(Documentation(info="<html>
<p>The velocity increment solves <code>(M + h*D)*dv = h*f</code>, where
<code>D</code> is diagonal and <code>f</code> includes damping evaluated at the
old velocity. Positions use the new velocity. The update matches the Euler
integration rule in <a href='https://mujoco.readthedocs.io/en/3.11.0/computation/index.html#numerical-integration'>MuJoCo 3.11</a>
for Euclidean coordinates supplied with the same forces. Quaternion positions
require a rotation update.</p>
</html>"));
  end dampedEuler;
end Integration;
