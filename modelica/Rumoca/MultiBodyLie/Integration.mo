// SPDX-License-Identifier: Apache-2.0
within Rumoca.MultiBodyLie;
package Integration "Discrete updates for mechanical systems"
  import TreeLDL = Rumoca.LinearAlgebra.Sparse.TreeLDL;

  function dampedVelocity
    "Advance generalized velocities with implicit joint damping"
    input Real mass[:, size(mass, 1)] "Generalized mass matrix at the start of the step";
    input Real velocity[size(mass, 1)] "Generalized velocities";
    input Real force[size(mass, 1)] "Net generalized forces, including evaluated damping and constraints";
    input Real damping[size(mass, 1)] "Nonnegative diagonal joint damping coefficients";
    input Real step(unit = "s") "Positive time increment";
    input Boolean solveAccelerationFirst = false;
    output Real velocityNext[size(velocity, 1)];
  protected
    Real effectiveMass[size(mass, 1), size(mass, 2)];
    Real impulse[size(velocity, 1), 1];
    Real increment[size(velocity, 1), 1];
    Boolean solved;
  algorithm
    assert(step > 0, "dampedVelocity requires a positive step");
    effectiveMass := mass;
    for i in 1:size(mass, 1) loop
      assert(damping[i] >= 0, "dampedVelocity requires nonnegative joint damping");
      effectiveMass[i, i] := mass[i, i] + step * damping[i];
      impulse[i, 1] := if solveAccelerationFirst then force[i] else step * force[i];
    end for;
    (increment, solved) := Rumoca.LinearAlgebra.solveSPD(effectiveMass, impulse);
    assert(solved, "dampedVelocity requires a positive-definite effective mass matrix");
    velocityNext := velocity + (if solveAccelerationFirst then step * increment[:, 1] else increment[:, 1]);
  end dampedVelocity;

  function dampedTreeVelocity
    "Advance an ancestry-pattern rigid tree with implicit joint damping"
    input Real mass[:,size(mass,1)] "Generalized mass matrix for dense fallback";
    input Real packedMass[:];
    input Integer rowStart[size(mass,1)+1];
    input Integer column[size(packedMass,1)];
    input Real velocity[size(mass,1)];
    input Real force[size(mass,1)];
    input Real damping[size(mass,1)];
    input Real step(unit="s");
    input Boolean solveAccelerationFirst = false;
    output Real velocityNext[size(velocity,1)];
  protected
    Real increment[size(velocity,1)];
    Boolean solved;
  algorithm
    (increment,solved) := packedVelocityIncrement(packedMass,rowStart,column,
      if solveAccelerationFirst then force else step*force,damping,step);
    velocityNext := if solved then velocity + (if solveAccelerationFirst then step*increment else increment)
      else dampedVelocity(mass,velocity,force,damping,step,solveAccelerationFirst);
  end dampedTreeVelocity;

  function packedDampedVelocity "Advance velocities using only the packed generalized inertia"
    input Real packedMass[:];
    input Real velocity[:];
    input Integer rowStart[size(velocity,1)+1];
    input Integer column[size(packedMass,1)];
    input Real force[size(velocity,1)];
    input Real damping[size(velocity,1)];
    input Real step(unit="s");
    output Real velocityNext[size(velocity,1)];
  protected
    Real increment[size(velocity,1)];
    Boolean solved;
  algorithm
    (increment,solved) := packedVelocityIncrement(packedMass,rowStart,column,step*force,damping,step);
    assert(solved, "packedDampedVelocity requires positive-definite effective inertia");
    velocityNext := velocity+increment;
  end packedDampedVelocity;

  function packedVelocityIncrement "Solve with the diagonal damping added to the packed inertia"
    input Real packedMass[:];
    input Integer rowStart[:];
    input Integer column[size(packedMass,1)];
    input Real rightHandSide[size(rowStart,1)-1];
    input Real damping[size(rightHandSide,1)];
    input Real step(unit="s");
    output Real increment[size(rightHandSide,1)];
    output Boolean solved;
  protected
    Real effectiveMass[size(packedMass,1)];
  algorithm
    effectiveMass := packedEffectiveInertia(packedMass,rowStart,damping,step);
    (increment,solved) := TreeLDL.solve(effectiveMass,rightHandSide,rowStart,column);
  end packedVelocityIncrement;

  function packedEffectiveInertia "Add implicit diagonal damping to an ancestry-pattern inertia"
    input Real packedMass[:];
    input Integer rowStart[:];
    input Real damping[size(rowStart,1)-1];
    input Real step(unit="s");
    output Real effectiveMass[size(packedMass,1)];
  protected
    Integer diagonal;
  algorithm
    assert(step > 0, "Damped integration requires a positive step");
    effectiveMass := packedMass;
    for i in 1:size(damping,1) loop
      assert(damping[i] >= 0, "Damped integration requires nonnegative joint damping");
      diagonal := rowStart[i+1]-1;
      effectiveMass[diagonal] := effectiveMass[diagonal]+step*damping[i];
    end for;
  end packedEffectiveInertia;

  partial function VelocityStep "Advance generalized velocities for a supplied mechanical state"
    input Integer dofs;
    input Integer packedEntries;
    input Real mass[dofs,dofs] "Generalized mass matrix";
    input Real packedMass[packedEntries] "Optional packed inertia of an articulated tree";
    input Integer rowStart[dofs+1];
    input Integer column[packedEntries];
    input Real velocity[dofs];
    input Real acceleration[dofs] "Solved total acceleration at the start of the step";
    input Real force[dofs] "Assembled smooth and constraint effort";
    input Real damping[dofs] "Diagonal velocity dependence of the evaluated forces";
    input Real step(unit="s");
    input Boolean useSparseInertia;
    output Real velocityNext[dofs];
  end VelocityStep;

  function dampedEulerVelocity "Semi-implicit Euler with diagonal implicit damping"
    extends VelocityStep;
  algorithm
    velocityNext := if useSparseInertia then
      dampedTreeVelocity(mass,packedMass,rowStart,column,velocity,mass*acceleration,damping,step)
      else dampedVelocity(mass,velocity,mass*acceleration,damping,step);
  end dampedEulerVelocity;

  function dampedForceEulerVelocity "Diagonal implicit damping with a solve before multiplying by the step"
    extends VelocityStep;
  algorithm
    assert(step > 0, "dampedForceEulerVelocity requires a positive step");
    if max(abs(damping)) == 0 then
      velocityNext := velocity + step * acceleration;
    elseif useSparseInertia then
      velocityNext := dampedTreeVelocity(mass,packedMass,rowStart,column,
        velocity,force,damping,step,solveAccelerationFirst=true);
    else
      velocityNext := dampedVelocity(mass,velocity,force,damping,step,solveAccelerationFirst=true);
    end if;
  end dampedForceEulerVelocity;

  function semiImplicitEulerVelocity "Semi-implicit Euler with forces evaluated at the old velocity"
    extends VelocityStep;
  algorithm
    assert(step > 0, "semiImplicitEulerVelocity requires a positive step");
    velocityNext := velocity + step * acceleration;
  end semiImplicitEulerVelocity;

  function bodyAngularStep
    "Advance a scalar-first orientation using angular velocity in body coordinates"
    input Real orientation[4] "Unit quaternion mapping body coordinates to world coordinates";
    input Real angularVelocity[3](each unit = "rad/s");
    input Real step(unit = "s");
    output Real nextOrientation[4];
  algorithm
    nextOrientation := Rumoca.LieGroups.SO3.Quat.normalize(
      Rumoca.LieGroups.SO3.Quat.product(orientation,
        Rumoca.LieGroups.SO3.Quat.exp_map(step * angularVelocity)));
  end bodyAngularStep;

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
  algorithm
    velocityNext := dampedVelocity(mass, velocity, force, damping, step);
    positionNext := position + step * velocityNext;
    annotation(Documentation(info="<html>
<p>The velocity increment solves <code>(M + h*D)*dv = h*f</code>, where
<code>D</code> is diagonal and <code>f</code> includes damping evaluated at the
old velocity. Positions use the new velocity. The update matches the Euler
integration rule in <a href='https://mujoco.readthedocs.io/en/3.11.0/computation/index.html#numerical-integration'>MuJoCo 3.11</a>
for Euclidean coordinates supplied with the same forces. A caller with quaternion
positions can combine <code>dampedVelocity</code> and <code>bodyAngularStep</code>.</p>
</html>"));
  end dampedEuler;

  function dampedFloatingEuler
    "Advance one free body and its scalar joints with implicit joint damping"
    input Real mass[:, size(mass, 1)];
    input Real position[size(mass, 1) + 1] "World translation, scalar-first quaternion, then joint angles";
    input Real velocity[size(mass, 1)] "World translation rate, body angular velocity, then joint rates";
    input Real force[size(mass, 1)] "Generalized force including damping at the supplied velocity";
    input Real damping[size(mass, 1)];
    input Real step(unit = "s");
    input Boolean useSparseInertia;
    input Real packedMass[:];
    input Integer rowStart[size(mass, 1) + 1];
    input Integer column[size(packedMass, 1)];
    output Real positionNext[size(position, 1)];
    output Real velocityNext[size(velocity, 1)];
  algorithm
    velocityNext := if useSparseInertia then dampedTreeVelocity(
      mass, packedMass, rowStart, column, velocity, force, damping, step)
      else dampedVelocity(mass, velocity, force, damping, step);
    positionNext := floatingPositionStep(position,velocityNext,step);
  end dampedFloatingEuler;

  function floatingPositionStep "Advance world translation, body quaternion, and scalar joints"
    input Real position[:];
    input Real velocity[size(position,1)-1];
    input Real step(unit="s");
    output Real positionNext[size(position,1)];
  algorithm
    positionNext[1:3] := position[1:3] + step * velocity[1:3];
    positionNext[4:7] := bodyAngularStep(position[4:7], velocity[4:6], step);
    positionNext[8:size(position, 1)] := position[8:size(position, 1)]
      + step * velocity[7:size(velocity, 1)];
  end floatingPositionStep;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.MultiBodyLie.Integration.dampedEuler\">dampedEuler</a>
when each position has a corresponding scalar velocity. Its input force already
includes damping and constraint forces. The nonnegative damping coefficients specify
the implicit part of the velocity update.</p>
<p>For a free root stored with a quaternion, use
<a href=\"modelica://Rumoca.MultiBodyLie.Integration.floatingPositionStep\">floatingPositionStep</a>.
The position vector has one more entry than the velocity vector.</p>
</html>"));
end Integration;
